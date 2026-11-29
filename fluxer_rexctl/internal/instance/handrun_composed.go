// SPDX-License-Identifier: AGPL-3.0-or-later

package instance

import (
	"encoding/json"
	"fmt"
	"maps"
	"os"
	"path/filepath"
	"reflect"
	"slices"
	"strings"

	"github.com/compose-spec/compose-go/v2/types"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/settings"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

func (h *HandRunFolder) identifyComposed(copies releaseCopies) error {
	h.Files = slices.Clone(h.listed)
	for _, name := range append(slices.Clone(h.listed), h.Deps...) {
		if name == CustomCompose {
			continue
		}
		data, err := os.ReadFile(filepath.Join(h.Dir, name))
		if err != nil {
			return err
		}
		role := copies.find(data)
		if _, ok := overlayNamed(role); !ok {
			role = filepath.Base(name)
		}
		if o, ok := overlayNamed(role); ok && !slices.Contains(h.Overlays, o) {
			h.Overlays = append(h.Overlays, o)
		}
	}
	switch {
	case slices.Contains(h.referenced, CustomCompose):
		return handRunRefusal(fmt.Sprintf("Your compose files use %s through include or extends, and rexctl takes that file only as the last file in COMPOSE_FILE in .env, with nothing else using it.", CustomCompose), "Take it out of the include or extends line, list it last in COMPOSE_FILE in .env, then run this again.")
	case slices.Contains(h.listed, CustomCompose):
		data, err := os.ReadFile(filepath.Join(h.Dir, CustomCompose))
		if err != nil {
			return err
		}
		if what := unreadableKey(data); what != "" {
			return customUnreadable(what)
		}
		h.Custom = CustomCompose
	case isFile(filepath.Join(h.Dir, CustomCompose)):
		return handRunRefusal(fmt.Sprintf("%s is in %s, but COMPOSE_FILE in .env doesn't list it, and rexctl always uses it.", CustomCompose, h.Dir), "List it in COMPOSE_FILE in .env, or move it out of the folder, then run this again.")
	}
	return nil
}

func (h *HandRunFolder) composedNames(release []string, changed map[string]string) []string {
	have := map[string]bool{}
	for _, f := range append(slices.Clone(h.Files), h.Deps...) {
		have[filepath.Base(f)] = true
	}
	var out []string
	for _, f := range h.Files {
		if f != CustomCompose {
			out = append(out, f)
		}
	}
	for _, name := range release {
		if o, ok := overlayNamed(name); ok && !have[name] && overlayChanged(o, changed) {
			out = append(out, name)
		}
	}
	if slices.Contains(h.Files, CustomCompose) {
		out = append(out, CustomCompose)
	}
	return out
}

func overlayChanged(o stack.Overlay, changed map[string]string) bool {
	s, ok := overlaySettings[o]
	if !ok {
		return false
	}
	for v := range changed {
		if k, ok := settings.NamedByVar(v); ok && k.Name == s[0] {
			return true
		}
	}
	return false
}

func customUnreadable(what string) error {
	return handRunRefusal(fmt.Sprintf("%s uses %s. rexctl checks each line of that file before the move, so everything it changes has to be in the file itself.", CustomCompose, what), "Copy what it points to into the file, then run this again.")
}

func composedSame(user, own *types.Project, dir string) error {
	u, err := user.WithServicesEnvironmentResolved(true)
	if err != nil {
		return err
	}
	o, err := own.WithServicesEnvironmentResolved(true)
	if err != nil {
		return err
	}
	gen := stack.GeneratedPath(dir) + string(filepath.Separator)
	for name, svc := range o.Services {
		svc.Volumes = slices.Clone(svc.Volumes)
		for i := range svc.Volumes {
			if rest, ok := strings.CutPrefix(svc.Volumes[i].Source, gen); ok {
				svc.Volumes[i].Source = filepath.Join(dir, rest)
			}
		}
		o.Services[name] = svc
	}
	var lines, where []string
	mounts := false
	for _, d := range modelDiff(u, o, dir) {
		svc, key, _ := strings.Cut(d, " ")
		if !slices.Contains(where, svc) {
			where = append(where, svc)
		}
		if key == "volumes" {
			mounts = true
			lines = append(lines, mountLines(svc, u.Services[svc], o.Services[svc])...)
			continue
		}
		if key == "" {
			lines = append(lines, presence(svc, u, o))
			continue
		}
		lines = append(lines, settingLine(svc, key, u.Services[svc].Environment, o.Services[svc].Environment))
	}
	for _, kind := range []string{"volume", "network"} {
		for _, name := range resourceDiff(kind, u, o) {
			where = append(where, kind+" "+name)
			lines = append(lines, fmt.Sprintf("The %s %s is not the same as in the release.", kind, name))
		}
	}
	if len(lines) == 0 {
		return nil
	}
	fix := "Change your files to match the list below, or put your own changes in " + CustomCompose + " and list it last in COMPOSE_FILE in .env, then run this again."
	if mounts {
		fix += " The move copies the certificates, Caddy files and CA certificates of Fluxer only from the folders the release mounts, so a path in a file in another folder has to point back there, such as ../certs."
	}
	return &ui.ExitError{
		Code: ui.ExitRefused,
		Msg:  fmt.Sprintf("Your compose files in %s run different containers than the release does with the settings in .env, for %s.", dir, ui.JoinAnd(where)),
		Fix:  fix,
		Tail: lines,
	}
}

func settingLine(svc, key string, user, own types.MappingWithEquals) string {
	_, okA := user[key]
	_, okB := own[key]
	switch {
	case !okA && !okB:
		return fmt.Sprintf("%s: %s is not the same as in the release.", svc, key)
	case !okB:
		return fmt.Sprintf("%s: your files set %s, and the release doesn't.", svc, key)
	case !okA:
		return fmt.Sprintf("%s: the release sets %s, and your files don't.", svc, key)
	}
	return fmt.Sprintf("%s: %s has another value than in the release.", svc, key)
}

func presence(svc string, u, o *types.Project) string {
	if _, ok := u.Services[svc]; ok {
		return fmt.Sprintf("%s: your files run it, and the release doesn't.", svc)
	}
	if _, ok := o.Services[svc]; ok {
		return fmt.Sprintf("%s: the release runs it, and your files don't.", svc)
	}
	return svc + ": not the same as in the release."
}

func mountLines(svc string, user, own types.ServiceConfig) []string {
	at := func(vols []types.ServiceVolumeConfig) map[string]types.ServiceVolumeConfig {
		out := map[string]types.ServiceVolumeConfig{}
		for _, v := range vols {
			out[v.Target] = v
		}
		return out
	}
	u, o := at(user.Volumes), at(own.Volumes)
	var out []string
	for _, target := range slices.Sorted(maps.Keys(merged(u, o))) {
		a, okA := u[target]
		b, okB := o[target]
		switch {
		case !okA:
			out = append(out, fmt.Sprintf("%s: the release mounts %s at %s, and your files mount nothing there.", svc, b.Source, target))
		case !okB:
			out = append(out, fmt.Sprintf("%s: your files mount %s at %s, and the release mounts nothing there.", svc, a.Source, target))
		case a.Source != b.Source:
			out = append(out, fmt.Sprintf("%s: your files mount %s at %s, and the release mounts %s there.", svc, a.Source, target, b.Source))
		case !reflect.DeepEqual(a, b):
			out = append(out, fmt.Sprintf("%s: the mount at %s has other options than in the release.", svc, target))
		}
	}
	if len(out) == 0 {
		out = append(out, svc+": the order of its mounts is not the same as in the release.")
	}
	return out
}

func merged[V any](a, b map[string]V) map[string]V {
	out := maps.Clone(a)
	if out == nil {
		out = map[string]V{}
	}
	maps.Copy(out, b)
	return out
}

func resourceDiff(kind string, u, o *types.Project) []string {
	var a, b map[string]any
	switch kind {
	case "volume":
		a, b = asAny(u.Volumes), asAny(o.Volumes)
	default:
		a, b = asAny(u.Networks), asAny(o.Networks)
	}
	var out []string
	for _, name := range slices.Sorted(maps.Keys(merged(a, b))) {
		if !reflect.DeepEqual(a[name], b[name]) {
			out = append(out, name)
		}
	}
	return out
}

func asAny(v any) map[string]any {
	data, err := json.Marshal(v)
	if err != nil {
		return nil
	}
	var out map[string]any
	if json.Unmarshal(data, &out) != nil {
		return nil
	}
	return out
}
