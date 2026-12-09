// SPDX-License-Identifier: AGPL-3.0-or-later

package cmd

import (
	"bytes"
	"cmp"
	"errors"
	"fmt"
	"io"
	"maps"
	"net"
	"os"
	"path/filepath"
	"slices"
	"strings"

	"github.com/compose-spec/compose-go/v2/template"
	"github.com/compose-spec/compose-go/v2/types"
	"go.yaml.in/yaml/v4"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/deploy"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/settings"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

type customProblem struct {
	line  int
	where string
	fix   string
}

type customReview struct {
	project    string
	dir        string
	chosen     map[string]string
	stock      *types.Project
	live       *types.Project
	stockWith  func(map[string]string) (*types.Project, error)
	storage    bool
	handRun    bool
	problems   []customProblem
	portsLine  int
	stockCaddy []byte
	hosts      []string
	unset      map[*yaml.Node][]string
}

func (r *customReview) add(line int, where, fix string) {
	r.problems = append(r.problems, customProblem{line: line, where: where, fix: fix})
}

func (r *customReview) refusal() error {
	if len(r.problems) == 0 {
		return nil
	}
	slices.SortStableFunc(r.problems, func(a, b customProblem) int { return a.line - b.line })
	tail := make([]string, len(r.problems))
	for i, p := range r.problems {
		tail[i] = fmt.Sprintf("Line %d, %s: %s", p.line, p.where, p.fix)
	}
	return &ui.ExitError{
		Code: ui.ExitRefused,
		Msg:  fmt.Sprintf("%s has %s the new layout can't take over.", instance.CustomCompose, oneOrMany(len(r.problems), "a line", "lines")),
		Fix:  "Change what the list below says " + customEditor(r.handRun, r.dir) + ", then run " + migrateCommand + " again.",
		Tail: tail,
		Err:  errors.New(strings.Join(tail, "\n")),
	}
}

func customEditor(handRun bool, dir string) string {
	if handRun {
		return "in " + filepath.Join(dir, instance.CustomCompose) + ", run docker compose up -d in " + dir
	}
	return "with rexctl config edit --compose"
}

func oneOrMany(n int, one, many string) string {
	if n == 1 {
		return one
	}
	return many
}

func (r *customReview) read(custom []byte) error {
	dec := yaml.NewDecoder(bytes.NewReader(custom))
	for {
		var doc yaml.Node
		err := dec.Decode(&doc)
		if errors.Is(err, io.EOF) {
			return nil
		}
		if err != nil {
			return err
		}
		if len(doc.Content) == 0 {
			continue
		}
		r.expand(&doc)
		root := doc.Content[0]
		if root.Kind == yaml.ScalarNode && root.Tag == "!!null" {
			continue
		}
		if root.Kind != yaml.MappingNode {
			r.add(root.Line, "the file", "rexctl expects services and volumes here. Remove it.")
			continue
		}
		for i := 0; i+1 < len(root.Content); i += 2 {
			k, v := root.Content[i], root.Content[i+1]
			switch {
			case k.Value == "volumes":
				r.volumePins(v)
			case k.Value == "services":
				r.services(v)
			case strings.HasPrefix(k.Value, "x-"):
			default:
				r.add(k.Line, k.Value, "the new layout has no Compose "+k.Value+". Remove it.")
			}
		}
	}
}

func (r *customReview) expand(n *yaml.Node) {
	switch n.Kind {
	case yaml.ScalarNode:
		out, missing, err := r.substitute(n.Value)
		switch {
		case len(missing) > 0:
			if r.unset == nil {
				r.unset = map[*yaml.Node][]string{}
			}
			r.unset[n] = missing
		case err == nil:
			n.Value = out
		}
	case yaml.MappingNode:
		for i := 1; i < len(n.Content); i += 2 {
			r.expand(n.Content[i])
		}
	default:
		for _, c := range n.Content {
			r.expand(c)
		}
	}
}

func (r *customReview) substitute(s string) (string, []string, error) {
	var env types.Mapping
	if r.live != nil {
		env = r.live.Environment
	}
	var missing []string
	out, err := template.SubstituteWithOptions(s, func(k string) (string, bool) {
		v, ok := env[k]
		return v, ok
	}, template.WithoutLogging, template.WithReplacementFunction(func(sub string, m template.Mapping, cfg *template.Config) (string, error) {
		v, ok, err := template.DefaultReplacementAppliedFunc(sub, m, cfg)
		if !ok && err == nil {
			name := strings.Trim(strings.TrimPrefix(sub, "$"), "{}")
			if !slices.Contains(missing, name) {
				missing = append(missing, name)
			}
		}
		return v, err
	}))
	return out, missing, err
}

func (r *customReview) unsetIn(n *yaml.Node) []string {
	out := slices.Clone(r.unset[n])
	for _, c := range n.Content {
		for _, name := range r.unsetIn(c) {
			if !slices.Contains(out, name) {
				out = append(out, name)
			}
		}
	}
	return out
}

func (r *customReview) unsetFix(names []string, literal string) string {
	it := oneOrMany(len(names), "it", "them")
	if r.handRun {
		return "this line uses " + ui.JoinAnd(names) + ", and .env doesn't set " + it + ". Set " + it + " in .env to the value the old containers started with, or write " + literal + " here."
	}
	set := make([]string, len(names))
	for i, n := range names {
		set[i] = n + "=<value>"
	}
	return "this line uses " + ui.JoinAnd(names) + ", and rexctl has no value for " + it + ". Run rexctl config set " + strings.Join(set, " ") + " with the value the old containers started with, or write " + literal + " here."
}

func customOnlyVars(inst *instance.Instance) []string {
	set, err := deploy.ReleaseSet(inst)
	if err != nil {
		return nil
	}
	custom, err := inst.Custom()
	if err != nil || len(custom) == 0 {
		return nil
	}
	fv, err := stack.ParseVars(instance.CustomCompose, custom)
	if err != nil {
		return nil
	}
	return slices.DeleteFunc(fv.All, func(v string) bool { return slices.Contains(set.Vars, v) })
}

func (r *customReview) volumePins(v *yaml.Node) {
	if v.Kind == yaml.ScalarNode && v.Tag == "!!null" {
		return
	}
	if v.Kind != yaml.MappingNode {
		r.add(v.Line, "volumes", "rexctl expects a list of volumes here. Remove it.")
		return
	}
	for i := 0; i+1 < len(v.Content); i += 2 {
		k, def := v.Content[i], v.Content[i+1]
		if names := r.unsetIn(def); len(names) > 0 {
			r.add(k.Line, "volumes."+k.Value, r.unsetFix(names, "the full path"))
			continue
		}
		var decoded any
		if err := def.Decode(&decoded); err == nil && volumePin(k.Value, decoded, r.project) {
			continue
		}
		fix := "the new layout has no volume called " + k.Value + ". Remove it."
		if oldVolume(k.Value) {
			fix = "the move takes this volume over only as " + r.project + "_" + k.Value + " with just external: true and that name, or as a local volume with type: none, o: bind and the full path of a folder as device. Change it to one of those, or remove it."
		}
		r.add(k.Line, "volumes."+k.Value, fix)
	}
}

func (r *customReview) services(v *yaml.Node) {
	if v.Kind != yaml.MappingNode {
		if v.Kind != yaml.ScalarNode || v.Tag != "!!null" {
			r.add(v.Line, "services", "rexctl expects a list of services here. Remove it.")
		}
		return
	}
	for i := 0; i+1 < len(v.Content); i += 2 {
		name, body := v.Content[i].Value, v.Content[i+1]
		if body.Kind == yaml.ScalarNode && body.Tag == "!!null" {
			continue
		}
		if body.Kind != yaml.MappingNode {
			r.add(body.Line, "services."+name, "rexctl expects the settings of "+name+" here. Remove it.")
			continue
		}
		for j := 0; j+1 < len(body.Content); j += 2 {
			k, field := body.Content[j], body.Content[j+1]
			where := "services." + name + "." + k.Value
			switch {
			case k.Value == "volumes":
				r.serviceVolumes(name, where, field)
			case k.Value == "ports" && name == "edge":
				r.portsLine = k.Line
			case k.Value == "extra_hosts":
				r.extraHosts(where, field)
			case k.Value == "environment":
				r.add(k.Line, where, "the new layout runs every part of Fluxer with one set of settings. Set these "+r.setVia()+", then remove them here.")
			case k.Value == "image" || k.Value == "build":
				r.add(k.Line, where, imageFix(name))
			default:
				r.add(k.Line, where, "the new layout has no separate "+name+" container for this. Set what it does "+r.setVia()+" if a setting covers it, then remove it.")
			}
		}
	}
}

func (r *customReview) images(custom []byte) error {
	dec := yaml.NewDecoder(bytes.NewReader(custom))
	for {
		var doc yaml.Node
		err := dec.Decode(&doc)
		if errors.Is(err, io.EOF) {
			return nil
		}
		if err != nil {
			return err
		}
		if len(doc.Content) == 0 || doc.Content[0].Kind != yaml.MappingNode {
			continue
		}
		root := doc.Content[0]
		for i := 0; i+1 < len(root.Content); i += 2 {
			if root.Content[i].Value != "services" || root.Content[i+1].Kind != yaml.MappingNode {
				continue
			}
			svcs := root.Content[i+1]
			for j := 0; j+1 < len(svcs.Content); j += 2 {
				name, body := svcs.Content[j].Value, svcs.Content[j+1]
				if body.Kind != yaml.MappingNode {
					continue
				}
				for k := 0; k+1 < len(body.Content); k += 2 {
					if key := body.Content[k]; key.Value == "image" || key.Value == "build" {
						r.add(key.Line, "services."+name+"."+key.Value, imageFix(name))
					}
				}
			}
		}
	}
}

func imageFix(svc string) string {
	if thirdParty(svc) {
		return "the new layout has its own " + svc + " in the one image. Remove this line."
	}
	return "the new layout runs every part of Fluxer from one image. Remove this line and move with the stock image. Afterwards, build your change into the image and set " + settings.ImageRepository + ", as in docs.fluxer.com/operator/build-from-source/#run-your-own-build."
}

func thirdParty(svc string) bool {
	_, ok := settings.ImageVars[strings.TrimSuffix(svc, "-init")]
	return ok
}

func (r *customReview) serviceVolumes(svc, where string, v *yaml.Node) {
	if v.Tag == "!reset" {
		r.add(v.Line, where, "!reset drops the folders Fluxer keeps its data in. Remove it.")
		return
	}
	if v.Kind != yaml.SequenceNode {
		r.add(v.Line, where, "rexctl expects a list of mounts here. Remove it.")
		return
	}
	objects := false
	for _, item := range v.Content {
		if names := r.unsetIn(item); len(names) > 0 {
			r.add(item.Line, where, r.unsetFix(names, "the full path"))
			continue
		}
		src, dst, ro, ok := volumeEntry(item)
		if !ok {
			r.add(item.Line, where, "rexctl can't read this mount. Write it as ./folder:/path in the container.")
			continue
		}
		objects = objects || dst == stack.ObjectsRoot
		if fix := r.mountProblem(svc, src, dst, ro); fix != "" {
			r.add(item.Line, where+" "+src+":"+dst, fix)
		}
	}
	if r.storage && v.Tag == "!override" && !objects && slices.Contains(storageUsers, svc) {
		r.add(v.Line, where, "the move off SeaweedFS adds a volume for the uploaded files here, and !override would drop it. Remove !override, so the mounts listed here add to Fluxer's own.")
	}
}

func volumeEntry(n *yaml.Node) (src, dst string, ro, ok bool) {
	switch n.Kind {
	case yaml.ScalarNode:
		parts := strings.Split(n.Value, ":")
		if len(parts) < 2 || len(parts) > 3 || parts[0] == "" || parts[1] == "" {
			return "", "", false, false
		}
		if len(parts) == 3 {
			ro = slices.Contains(strings.Split(parts[2], ","), "ro")
		}
		return parts[0], parts[1], ro, true
	case yaml.MappingNode:
		var m struct {
			Type     string `yaml:"type"`
			Source   string `yaml:"source"`
			Target   string `yaml:"target"`
			ReadOnly bool   `yaml:"read_only"`
		}
		if err := n.Decode(&m); err != nil || m.Source == "" || m.Target == "" {
			return "", "", false, false
		}
		if m.Type == "bind" && !bindSource(m.Source) {
			m.Source = "./" + m.Source
		}
		return m.Source, m.Target, m.ReadOnly, true
	}
	return "", "", false, false
}

func bindSource(src string) bool {
	return src == "." || src == "~" || strings.HasPrefix(src, "/") || strings.HasPrefix(src, "./") || strings.HasPrefix(src, "../") || strings.HasPrefix(src, "~/")
}

func (r *customReview) hostPath(src string) string {
	if filepath.IsAbs(src) || strings.HasPrefix(src, "~") {
		return cleanPath(src)
	}
	return cleanPath(filepath.Join(r.dir, src))
}

func (r *customReview) mountProblem(svc, src, dst string, ro bool) string {
	bind := bindSource(src)
	place, data := placeAt(svc, dst)
	switch {
	case data && bind, data && src == place.short:
		return ""
	case svc == "media-proxy" && dst == "/tmp":
		return ""
	case r.stockMount(svc, src, dst, bind):
		return ""
	case svc == "edge" && dst == caddyfileTarget && bind:
		if r.stockCaddyfile(src) || !r.fileAt(src) || r.dropIns() {
			return ""
		}
		return "the new layout writes its own Caddyfile and leaves this line out. Keep the line, and put only the directives you added to " + src + " in a .caddy file in " + instance.CaddyDropInDir + "."
	case (svc == "api" || svc == "worker") && bind && ro && geoIPUnder(r.geoIPPath(), dst):
		return ""
	case (svc == "api" || svc == "worker") && bind && ro:
		if r.handRun {
			return "nothing in Fluxer reads from " + dst + ". If the folder holds the GeoIP database, set " + envName(settings.GeoIPDatabase) + "=" + dst + "/<file>.mmdb in .env first. Otherwise remove the line."
		}
		return "nothing in Fluxer reads from " + dst + ". If the folder holds the GeoIP database, run rexctl config set " + settings.GeoIPDatabase + "=" + dst + "/<file>.mmdb first. Otherwise remove the line."
	case data:
		return "the move reads the data of " + svc + " only from a folder on this machine or from the " + place.short + " volume. Mount a folder here, or remove the line."
	}
	return "the new layout has nothing at " + dst + " to mount this on. Remove the line."
}

func (r *customReview) stockMount(svc, src, dst string, bind bool) bool {
	s, ok := modelService(r.stock, svc)
	if !ok {
		return false
	}
	for _, v := range s.Volumes {
		if v.Target != dst {
			continue
		}
		if bind {
			return v.Type == types.VolumeTypeBind && cleanPath(v.Source) == r.hostPath(src)
		}
		return v.Type == types.VolumeTypeVolume && v.Source == src
	}
	return false
}

const caddyfileTarget = "/etc/caddy/Caddyfile"

func (r *customReview) stockCaddyfile(src string) bool {
	own, err := os.ReadFile(r.hostPath(src))
	if err != nil || r.stockCaddy == nil {
		return false
	}
	own = stack.Plain(stack.Caddyfile, bytes.ReplaceAll(own, []byte("\r\n"), []byte("\n")))
	return bytes.Equal(own, r.stockCaddy)
}

func (r *customReview) fileAt(src string) bool {
	info, err := os.Stat(r.hostPath(src))
	return err == nil && info.Mode().IsRegular()
}

func (r *customReview) dropIns() bool {
	found, _ := filepath.Glob(filepath.Join(r.dir, instance.CaddyDropInDir, "*.caddy"))
	return len(found) > 0
}

func (r *customReview) geoIPPath() string {
	return serviceEnv(r.live, "api", settings.GeoIPVar)
}

func serviceEnv(m *types.Project, svc, name string) string {
	s, ok := modelService(m, svc)
	if !ok {
		return ""
	}
	if v := s.Environment[name]; v != nil {
		return strings.TrimSpace(*v)
	}
	return ""
}

type portKey struct {
	ip, published string
	target        uint32
	proto         string
}

func edgeListens(mode string) []portKey {
	switch mode {
	case settings.EdgeProxy:
		return []portKey{{target: 8080, proto: "tcp"}}
	case settings.EdgeTunnel:
		return []portKey{{target: 80, proto: "tcp"}}
	}
	return []portKey{{target: 80, proto: "tcp"}, {target: 443, proto: "tcp"}, {target: 443, proto: "udp"}}
}

func listenedPorts(m *types.Project, mode string) []portKey {
	svc, ok := modelService(m, "edge")
	if !ok {
		return nil
	}
	listens := edgeListens(mode)
	var out []portKey
	for _, p := range svc.Ports {
		k := portKey{ip: p.HostIP, published: p.Published, target: p.Target, proto: cmp.Or(strings.ToLower(p.Protocol), "tcp")}
		if k.ip == "0.0.0.0" {
			k.ip = ""
		}
		if slices.ContainsFunc(listens, func(l portKey) bool { return l.target == k.target && l.proto == k.proto }) && !slices.Contains(out, k) {
			out = append(out, k)
		}
	}
	slices.SortFunc(out, func(a, b portKey) int {
		return cmp.Or(cmp.Compare(a.target, b.target), strings.Compare(a.proto, b.proto), strings.Compare(a.ip, b.ip), strings.Compare(a.published, b.published))
	})
	return out
}

func (r *customReview) ports() {
	if r.portsLine == 0 {
		return
	}
	mode := cmp.Or(strings.TrimSpace(r.chosen[settings.EdgeMode]), settings.EdgeBundled)
	live := listenedPorts(r.live, mode)
	if slices.Equal(live, listenedPorts(r.stock, mode)) {
		return
	}
	const where = "services.edge.ports"
	cannot := "the new layout can't listen like this. Remove the line, and set edge.bind, edge.listen_address, edge.http_port or edge.https_port with rexctl config set instead."
	if r.handRun {
		cannot = "the new layout can't listen like this. Remove the line, and set " + envName(settings.EdgeBind) + ", " + envName(settings.EdgeListen) + ", " + envName(settings.EdgeHTTPPort) + " or " + envName(settings.EdgeHTTPSPort) + " in .env."
	}
	changes, ok := portSettings(mode, live)
	if !ok {
		r.add(r.portsLine, where, cannot)
		return
	}
	for k, v := range changes {
		if key, found := settingKey(k); found && key.Validate != nil && key.Validate(v) != nil {
			r.add(r.portsLine, where, cannot)
			return
		}
	}
	m, err := r.stockWith(changes)
	if err != nil || !slices.Equal(live, listenedPorts(m, mode)) {
		r.add(r.portsLine, where, cannot)
		return
	}
	var set []string
	for _, k := range slices.Sorted(maps.Keys(changes)) {
		if cmp.Or(strings.TrimSpace(r.chosen[k]), portDefaults[k]) != changes[k] {
			set = append(set, k+"="+changes[k])
		}
	}
	if len(set) == 0 {
		return
	}
	if r.handRun {
		for i, kv := range set {
			k, v, _ := strings.Cut(kv, "=")
			set[i] = envName(k) + "=" + v
		}
		r.add(r.portsLine, where, "set "+ui.JoinAnd(set)+" in .env first. The new layout then listens on the same "+oneOrMany(len(live), "port", "ports")+".")
		return
	}
	r.add(r.portsLine, where, "run rexctl config set "+strings.Join(set, " ")+" first, so the new layout listens on the same "+oneOrMany(len(live), "port", "ports")+".")
}

var portDefaults = map[string]string{settings.EdgeHTTPPort: "80", settings.EdgeHTTPSPort: "443"}

func (r *customReview) setVia() string {
	if r.handRun {
		return "in .env"
	}
	return "with rexctl config set"
}

func envName(name string) string {
	if k, ok := settingKey(name); ok && len(k.Vars) > 0 {
		return k.Vars[0]
	}
	return name
}

func settingKey(name string) (settings.Key, bool) {
	for _, k := range settings.Named() {
		if k.Name == name {
			return k, true
		}
	}
	return settings.Key{}, false
}

func portSettings(mode string, live []portKey) (map[string]string, bool) {
	if mode != settings.EdgeBundled {
		if len(live) != 1 {
			return nil, false
		}
		return map[string]string{settings.EdgeBind: net.JoinHostPort(cmp.Or(live[0].ip, "0.0.0.0"), live[0].published)}, true
	}
	out := map[string]string{}
	ip := ""
	for i, p := range live {
		if i > 0 && p.ip != ip {
			return nil, false
		}
		ip = p.ip
		switch {
		case p.target == 80:
			out[settings.EdgeHTTPPort] = p.published
		case p.proto == "tcp":
			out[settings.EdgeHTTPSPort] = p.published
		}
	}
	if out[settings.EdgeHTTPPort] == "" || out[settings.EdgeHTTPSPort] == "" {
		return nil, false
	}
	if ip != "" {
		out[settings.EdgeListen] = ip
	}
	return out, true
}
