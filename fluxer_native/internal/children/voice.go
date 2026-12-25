// SPDX-License-Identifier: AGPL-3.0-or-later

package children

import (
	"errors"
	"fmt"
	"io/fs"
	"maps"
	"net"
	"net/netip"
	"os"
	"path/filepath"
	"regexp"
	"slices"
	"strconv"
	"strings"
	"syscall"
	"time"

	"github.com/fluxerapp/fluxer/fluxer_native/internal/config"
	"github.com/fluxerapp/fluxer/fluxer_native/internal/edge"
	"github.com/fluxerapp/fluxer/fluxer_native/internal/spec"
)

const (
	VoiceChildPrefix       = "livekit-"
	FluxerVoiceChildPrefix = "fluxer-voice-"
	voiceServersDir        = "voice"
	voiceEnvFile           = "livekit.env"
	fluxerVoiceEnvFile     = "fluxer-voice.env"
	fluxerVoiceBinary      = "fluxer-voice"
	fluxerVoiceEnvPrefix   = "FLUXER_VOICE_SERVER_"
	fluxerVoiceFileSuffix  = "_FILE"
	FluxerVoiceStopGrace   = 16 * time.Minute
	FluxerVoiceStopRepeat  = 30 * time.Second
	fluxerVoiceLivePath    = "/_live"
)

var fluxerVoiceSecretKeys = []string{"API_SECRET", "API_SECRET_PREVIOUS", "METRICS_TOKEN"}

var voiceIDPattern = regexp.MustCompile(`^[a-z0-9][a-z0-9-]{0,62}$`)

var voiceEnvKeys = []string{"FLUXER_VOICE_ID", "FLUXER_VOICE_HTTP_PORT", "GOMEMLIMIT", "LIVEKIT_KEYS", "LIVEKIT_CONFIG"}

func VoiceDir(c Config) string {
	return filepath.Join(filepath.Dir(c.CaddyDir), voiceServersDir)
}

func VoiceServers(c Config) ([]spec.Child, []error) {
	dir := VoiceDir(c)
	entries, err := os.ReadDir(dir)
	if errors.Is(err, fs.ErrNotExist) {
		return nil, nil
	}
	if err != nil {
		return nil, []error{fmt.Errorf("voice servers: %w", err)}
	}
	var ids []string
	for _, e := range entries {
		if e.IsDir() && voiceIDPattern.MatchString(e.Name()) {
			ids = append(ids, e.Name())
		}
	}
	slices.Sort(ids)
	var out []spec.Child
	var errs []error
	for _, id := range ids {
		ch, ok, err := c.voiceChild(filepath.Join(dir, id), id)
		if err != nil {
			errs = append(errs, err)
			continue
		}
		if ok {
			out = append(out, ch)
		}
	}
	return out, errs
}

func VoiceServer(c Config, name string) (spec.Child, bool, error) {
	id, ok := VoiceRouteID(name)
	if !ok || !voiceIDPattern.MatchString(id) {
		return spec.Child{}, false, nil
	}
	ch, ok, err := c.voiceChild(filepath.Join(VoiceDir(c), id), id)
	if err != nil || !ok || ch.Name != name {
		return spec.Child{}, false, err
	}
	return ch, true, nil
}

func (c Config) voiceChild(dir, id string) (spec.Child, bool, error) {
	livekit, fluxerVoice := filepath.Join(dir, voiceEnvFile), filepath.Join(dir, fluxerVoiceEnvFile)
	_, lerr := os.Stat(livekit)
	_, ferr := os.Stat(fluxerVoice)
	switch {
	case lerr == nil && ferr == nil:
		return spec.Child{}, false, fmt.Errorf("voice server %s: %s contains both %s and %s, keep the one for the server's engine", id, dir, voiceEnvFile, fluxerVoiceEnvFile)
	case ferr == nil:
		return c.fluxerVoiceServer(fluxerVoice, id)
	}
	return c.voiceServer(livekit, id)
}

func VoiceRouteID(child string) (string, bool) {
	if id, ok := strings.CutPrefix(child, FluxerVoiceChildPrefix); ok {
		return id, true
	}
	return strings.CutPrefix(child, VoiceChildPrefix)
}

func hasFluxerVoice(voices []spec.Child) bool {
	return slices.ContainsFunc(voices, func(v spec.Child) bool { return strings.HasPrefix(v.Name, FluxerVoiceChildPrefix) })
}

func (c Config) fluxerVoiceServer(path, id string) (spec.Child, bool, error) {
	file, err := config.ReadEnvFile(path)
	if errors.Is(err, fs.ErrNotExist) {
		return spec.Child{}, false, nil
	}
	if err != nil {
		return spec.Child{}, false, fmt.Errorf("voice server %s: %w", id, err)
	}
	fail := func(format string, args ...any) (spec.Child, bool, error) {
		return spec.Child{}, false, fmt.Errorf("voice server %s: "+format, append([]any{id}, args...)...)
	}
	for _, k := range slices.Sorted(maps.Keys(file)) {
		if !strings.HasPrefix(k, fluxerVoiceEnvPrefix) {
			return fail("%s sets %s, and a fluxer-voice env file contains only %s settings", path, k, fluxerVoiceEnvPrefix+"*")
		}
	}
	for _, k := range fluxerVoiceSecretKeys {
		if _, ok := file[fluxerVoiceEnvPrefix+k]; ok {
			return fail("%s sets %s inline, put it in a file and set %s", path, fluxerVoiceEnvPrefix+k, fluxerVoiceEnvPrefix+k+fluxerVoiceFileSuffix)
		}
	}
	if file[fluxerVoiceEnvPrefix+"SERVER_ID"] != id {
		return fail("%s is for voice server %q", path, file[fluxerVoiceEnvPrefix+"SERVER_ID"])
	}
	if file[fluxerVoiceEnvPrefix+"API_SECRET"+fluxerVoiceFileSuffix] == "" || file[fluxerVoiceEnvPrefix+"METRICS_TOKEN"+fluxerVoiceFileSuffix] == "" {
		return fail("%s has no API secret or metrics token file", path)
	}
	allowPublic, _ := strconv.ParseBool(strings.TrimSpace(file[fluxerVoiceEnvPrefix+"HTTP_ALLOW_PUBLIC"]))
	httpAddr, err := fluxerVoiceBind(file, "HTTP_BIND", allowPublic)
	if err != nil {
		return fail("%v", err)
	}
	if _, err := fluxerVoiceBind(file, "ADMIN_BIND", false); err != nil {
		return fail("%v", err)
	}
	if err := fluxerVoiceQUICBind(file); err != nil {
		return fail("%s %v", path, err)
	}
	if _, err := os.Stat(c.bin(fluxerVoiceBinary)); err != nil {
		return fail("this release has no %s binary, upgrade Fluxer on this machine", fluxerVoiceBinary)
	}
	name := FluxerVoiceChildPrefix + id
	env := spec.Env{
		"PATH":   filepath.Join(c.Root, "bin") + ":" + systemPath,
		"HOME":   c.Layout.Dir(name),
		"TMPDIR": c.Layout.Tmp(name),
	}
	dir := filepath.Dir(path)
	for k, v := range file {
		if strings.HasSuffix(k, fluxerVoiceFileSuffix) && v != "" && !filepath.IsAbs(v) {
			v = filepath.Join(dir, v)
		}
		if v != "" {
			env[k] = v
		}
	}
	return spec.Child{
		Name:        name,
		Argv:        []string{c.bin(fluxerVoiceBinary)},
		Env:         env,
		Cwd:         c.Layout.Dir(name),
		Probes:      []spec.Probe{{Kind: spec.ProbeHTTP, Addr: httpAddr, Path: "/", Status: 200}},
		Live:        []spec.Probe{{Kind: spec.ProbeHTTP, Addr: httpAddr, Path: fluxerVoiceLivePath, Status: 200}},
		StopSignal:  syscall.SIGTERM,
		StopTimeout: FluxerVoiceStopGrace,
		StopRepeat:  FluxerVoiceStopRepeat,
	}, true, nil
}

func fluxerVoiceBind(file map[string]string, key string, allowPublic bool) (string, error) {
	name := fluxerVoiceEnvPrefix + key
	raw := strings.TrimSpace(file[name])
	if raw == "" {
		return "", fmt.Errorf("%s is not set, rexctl writes a loopback address and port", name)
	}
	ap, err := netip.ParseAddrPort(raw)
	if err != nil || ap.Port() == 0 {
		return "", fmt.Errorf("%s %q isn't an address and port", name, raw)
	}
	if !ap.Addr().IsLoopback() && !allowPublic {
		return "", fmt.Errorf("%s %q must be a loopback address", name, raw)
	}
	if ap.Addr().IsUnspecified() {
		return net.JoinHostPort(spec.Loopback, strconv.Itoa(int(ap.Port()))), nil
	}
	return ap.String(), nil
}

var interfaceAddrs = net.InterfaceAddrs

func fluxerVoiceQUICBind(file map[string]string) error {
	name := fluxerVoiceEnvPrefix + "QUIC_BIND"
	raw := strings.TrimSpace(file[name])
	if raw == "" {
		return nil
	}
	ap, err := netip.ParseAddrPort(raw)
	if err != nil || ap.Port() == 0 {
		return fmt.Errorf("sets %s %q, which isn't an address and port", name, raw)
	}
	want := ap.Addr().Unmap().WithZone("")
	if want.IsUnspecified() {
		return nil
	}
	addrs, err := interfaceAddrs()
	if err != nil {
		return fmt.Errorf("sets %s %q, and fluxerd can't list this machine's addresses: %w", name, raw, err)
	}
	for _, a := range addrs {
		if p, err := netip.ParsePrefix(a.String()); err == nil && p.Addr().Unmap().WithZone("") == want {
			return nil
		}
	}
	return fmt.Errorf("sets %s %q, and no interface here has %s, so bind media on %s or an address this machine has", name, raw, want, net.JoinHostPort("0.0.0.0", strconv.Itoa(int(ap.Port()))))
}

func (c Config) voiceServer(path, id string) (spec.Child, bool, error) {
	file, err := config.ReadEnvFile(path)
	if errors.Is(err, fs.ErrNotExist) {
		return spec.Child{}, false, nil
	}
	if err != nil {
		return spec.Child{}, false, fmt.Errorf("voice server %s: %w", id, err)
	}
	if file["FLUXER_VOICE_ID"] != id {
		return spec.Child{}, false, fmt.Errorf("voice server %s: %s is for voice server %q", id, path, file["FLUXER_VOICE_ID"])
	}
	port, err := strconv.Atoi(file["FLUXER_VOICE_HTTP_PORT"])
	if err != nil || port <= 0 || port > 65535 {
		return spec.Child{}, false, fmt.Errorf("voice server %s: FLUXER_VOICE_HTTP_PORT %q isn't a port", id, file["FLUXER_VOICE_HTTP_PORT"])
	}
	if file["LIVEKIT_KEYS"] == "" || file["LIVEKIT_CONFIG"] == "" {
		return spec.Child{}, false, fmt.Errorf("voice server %s: %s has no LiveKit keys or config", id, path)
	}
	probe := spec.HTTPProbe(port, "/", 200)
	if bind := strings.Trim(strings.TrimSpace(file["FLUXER_VOICE_HTTP_BIND"]), "[]"); bind != "" {
		ip := net.ParseIP(bind)
		if ip == nil {
			return spec.Child{}, false, fmt.Errorf("voice server %s: FLUXER_VOICE_HTTP_BIND %q isn't an IP address", id, bind)
		}
		if !ip.IsUnspecified() {
			probe.Addr = net.JoinHostPort(bind, strconv.Itoa(port))
		}
	}
	name := VoiceChildPrefix + id
	env := spec.Env{
		"PATH":   filepath.Join(c.Root, "bin") + ":" + systemPath,
		"HOME":   c.Layout.Dir(name),
		"TMPDIR": c.Layout.Tmp(name),
	}
	for _, k := range voiceEnvKeys {
		if v := file[k]; v != "" {
			env[k] = v
		}
	}
	return spec.Child{
		Name:        name,
		Argv:        []string{c.bin("livekit-server")},
		Env:         env,
		Cwd:         c.Layout.Dir(name),
		Probes:      []spec.Probe{probe},
		StopSignal:  syscall.SIGTERM,
		StopTimeout: 10 * time.Second,
	}, true, nil
}

func (c Config) VoiceOnly() bool {
	on, _ := strconv.ParseBool(strings.TrimSpace(c.Vars[spec.VoiceOnlyEnv]))
	return on
}

func CheckVoiceOnly(vars map[string]string) error {
	v := strings.TrimSpace(vars[spec.VoiceOnlyEnv])
	if v == "" {
		return nil
	}
	if _, err := strconv.ParseBool(v); err != nil {
		return fmt.Errorf("%s must be true or false, not %q", spec.VoiceOnlyEnv, v)
	}
	return nil
}

func voiceOnlySpecs(c Config) ([]spec.Child, error) {
	voices, _ := VoiceServers(c)
	errs := []error{CheckVoiceOnly(c.Vars), c.Supervise(voices)}
	_, err := Edge(c)
	errs = append(errs, err)
	return voices, errors.Join(errs...)
}

func VoiceEdgeOff(vars map[string]string) bool {
	on, _ := strconv.ParseBool(strings.TrimSpace(vars[spec.VoiceOnlyEnv]))
	return on && strings.TrimSpace(vars["FLUXER_EDGE_MODE"]) == "none"
}

func (c Config) voiceEdge(e edge.Config) (edge.Config, error) {
	e.VoiceOnly = true
	voices, _ := VoiceServers(c)
	e.FluxerVoice = hasFluxerVoice(voices)
	for _, v := range voices {
		id, _ := VoiceRouteID(v.Name)
		e.Voices = append(e.Voices, edge.VoiceRoute{ID: id, Addr: v.Probes[0].Addr})
	}
	switch mode := strings.TrimSpace(c.Vars["FLUXER_EDGE_MODE"]); mode {
	case "", "bundled":
		c.bundledTLS(&e)
	case "proxy":
		return e, c.proxyEdge(&e)
	case "none":
		e.Off = true
	default:
		return e, fmt.Errorf("FLUXER_EDGE_MODE must be bundled, proxy or none on a voice server, not %q", mode)
	}
	return e, nil
}
