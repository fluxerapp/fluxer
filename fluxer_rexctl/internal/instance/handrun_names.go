// SPDX-License-Identifier: AGPL-3.0-or-later

package instance

import (
	"bytes"
	"context"
	"fmt"
	"io/fs"
	"maps"
	"os"
	"path/filepath"
	"slices"
	"strings"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

const handRunDiffLines = 20

type releaseCopies map[string][][]byte

func composeFileSet(env map[string]string) bool {
	return os.Getenv("COMPOSE_FILE") != "" || strings.TrimSpace(env["COMPOSE_FILE"]) != ""
}

func normalised(data []byte) []byte {
	lines := strings.Split(strings.ReplaceAll(string(data), "\r\n", "\n"), "\n")
	for i, line := range lines {
		lines[i] = strings.TrimRight(line, " \t\r")
	}
	return []byte(strings.TrimRight(strings.Join(lines, "\n"), "\n") + "\n")
}

func sameText(a, b []byte) bool { return bytes.Equal(normalised(a), normalised(b)) }

func loadReleaseCopies(set *stack.Set, refs map[string]string, project string) (releaseCopies, error) {
	out := releaseCopies{}
	err := fs.WalkDir(set.Files, ".", func(p string, d fs.DirEntry, err error) error {
		if err != nil || !d.Type().IsRegular() {
			return err
		}
		data, err := fs.ReadFile(set.Files, p)
		if err != nil {
			return err
		}
		out[p] = append(out[p], normalised(data))
		return nil
	})
	if err != nil {
		return nil, err
	}
	for _, o := range slices.Sorted(maps.Keys(stack.OverlayFiles)) {
		files, err := stack.Files(set, []stack.Overlay{o}, refs, project)
		if err != nil {
			continue
		}
		for name, data := range files {
			out[name] = append(out[name], normalised(stack.Plain(name, data)))
		}
	}
	return out, nil
}

func (c releaseCopies) find(data []byte) string {
	data = normalised(data)
	names := stack.FileNames()
	for _, name := range slices.Sorted(maps.Keys(c)) {
		if !slices.Contains(names, name) {
			names = append(names, name)
		}
	}
	for _, name := range names {
		for _, have := range c[name] {
			if bytes.Equal(have, data) {
				return name
			}
		}
	}
	return ""
}

func nameWords(name string) string {
	var words []string
	for _, w := range strings.FieldsFunc(strings.ToLower(name), func(r rune) bool { return r == '.' || r == '-' || r == '_' }) {
		switch w {
		case "docker", "compose", "yml", "yaml":
		default:
			words = append(words, w)
		}
	}
	return strings.Join(words, " ")
}

func overlayLike(name string) string {
	words := nameWords(name)
	if words == "" {
		return ""
	}
	for _, f := range stack.OverlayFiles {
		if nameWords(f) == words {
			return f
		}
	}
	return ""
}

func (h *HandRunFolder) identify(set *stack.Set, release string, refs map[string]string) error {
	copies, err := loadReleaseCopies(set, refs, h.Project)
	if err != nil {
		return err
	}
	h.Files, h.Overlays, h.Custom, h.Renamed = nil, nil, "", map[string]string{}
	var extra []string
	for i, name := range h.listed {
		data, err := os.ReadFile(filepath.Join(h.Dir, name))
		if err != nil {
			return err
		}
		same := copies.find(data)
		if i == 0 {
			if err := h.mainFile(name, same, release); err != nil {
				return err
			}
			h.Files = append(h.Files, name)
			continue
		}
		role := name
		if _, ok := overlayNamed(name); !ok && name != CustomCompose {
			role = same
			if _, ok := overlayNamed(role); role != "" && !ok {
				return handRunRefusal(fmt.Sprintf("COMPOSE_FILE in .env lists %s, which is a copy of %s from Fluxer %s and isn't a compose file the older layout uses there.", name, role, release), "Take it out of COMPOSE_FILE in .env, then run this again.")
			}
			if role == "" {
				role = overlayLike(name)
			}
			if slices.Contains(h.listed, role) || slices.Contains(slices.Collect(maps.Values(h.Renamed)), role) {
				role = ""
			}
		}
		if o, ok := overlayNamed(role); ok {
			h.Overlays = append(h.Overlays, o)
			h.Files = append(h.Files, name)
			if role != name {
				h.Renamed[name] = role
			}
			continue
		}
		extra = append(extra, name)
	}
	switch {
	case len(extra) > 1:
		return handRunRefusal(fmt.Sprintf("This folder has %d files of your own changes, %s, and rexctl takes one.", len(extra), ui.JoinAnd(extra)), "Put them together in "+CustomCompose+", then run this again.")
	case len(extra) == 1 && extra[0] != CustomCompose:
		return handRunRefusal(fmt.Sprintf("rexctl takes your own changes only from %s, and this folder has them in %s.", CustomCompose, extra[0]), "Rename it to "+CustomCompose+", list it in COMPOSE_FILE in .env, then run this again.")
	case len(extra) == 1:
		data, err := os.ReadFile(filepath.Join(h.Dir, CustomCompose))
		if err != nil {
			return err
		}
		if what := unreadableKey(data); what != "" {
			return handRunRefusal(fmt.Sprintf("%s uses %s, which rexctl doesn't support.", CustomCompose, what), "Copy what it points to into the file, then run this again.")
		}
		h.Custom = CustomCompose
		h.Files = append(h.Files, CustomCompose)
	}
	if h.Custom == "" && isFile(filepath.Join(h.Dir, CustomCompose)) {
		return handRunRefusal(fmt.Sprintf("%s is in %s, but COMPOSE_FILE in .env doesn't list it, and rexctl always uses it.", CustomCompose, h.Dir), "List it in COMPOSE_FILE in .env, or move it out of the folder, then run this again.")
	}
	return nil
}

func (h *HandRunFolder) mainFile(name, same, release string) error {
	switch {
	case name == stack.ComposeFile:
		return nil
	case same == stack.ComposeFile:
		h.Renamed[name] = stack.ComposeFile
		return nil
	case h.lookup && isFile(filepath.Join(h.Dir, stack.ComposeFile)):
		return handRunRefusal(fmt.Sprintf("%s and %s are both in %s, and docker compose uses %s when both are there.", name, stack.ComposeFile, h.Dir, name), "Move "+name+" out of the folder, then run this again.")
	case same != "":
		return handRunRefusal(fmt.Sprintf("Your main compose file %s is a copy of %s from Fluxer %s, and the older layout starts from %s.", name, same, release, stack.ComposeFile), "Put back "+stack.ComposeFile+" from the release, list it first in COMPOSE_FILE in .env, then run this again.")
	}
	h.Renamed[name] = stack.ComposeFile
	return nil
}

func (h *HandRunFolder) RenamedLines() []string {
	var out []string
	for _, name := range slices.Sorted(maps.Keys(h.Renamed)) {
		out = append(out, fmt.Sprintf("%s is the same as %s from the release, and rexctl uses it as that file.", name, h.Renamed[name]))
	}
	return out
}

func (hr *HandRun) renamed() map[string]string {
	out := map[string]string{}
	if hr == nil {
		return out
	}
	for _, f := range hr.Files {
		if f.As != "" {
			out[f.Name] = f.As
		}
	}
	return out
}

func handRunDiff(release, name, file, dir string, want, have []byte) []string {
	lines := shortDiff(normalised(want), normalised(have), handRunDiffLines, true)
	return append([]string{"--- " + name + " from Fluxer " + release, "+++ " + filepath.Join(dir, file)}, lines...)
}

func (h *HandRunFolder) RunningAPI(ctx context.Context, e *engine.Engine) (digest, build string, ok bool) {
	if e == nil {
		return "", "", false
	}
	containers, err := e.Named(h.Project, h.Dir).PS(ctx)
	if err != nil {
		return "", "", false
	}
	for _, c := range containers {
		if c.Service != "api" {
			continue
		}
		_, digest, _ = strings.Cut(c.Image, "@")
		build = c.Labels["app.fluxer.build-version"]
		if build == "" {
			build = c.Labels["org.opencontainers.image.version"]
		}
		return digest, build, true
	}
	return "", "", false
}
