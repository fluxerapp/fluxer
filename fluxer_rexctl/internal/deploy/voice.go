// SPDX-License-Identifier: AGPL-3.0-or-later

package deploy

import (
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"slices"
	"strconv"
	"strings"
	"sync"
	"time"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/adminapi"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/host"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/settings"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/voice"
)

func VoiceBundled(inst *instance.Instance) bool {
	return inst.State != nil && !inst.State.IsVoice() && stack.VoiceBundled(inst.State.Settings[settings.VoiceBundled])
}

func DefaultVoiceRegion(inst *instance.Instance) string {
	var region struct {
		ID string `json:"id"`
	}
	raw := strings.TrimSpace(inst.Setting("FLUXER_LIVEKIT_DEFAULT_REGION"))
	if raw != "" && json.Unmarshal([]byte(raw), &region) == nil && strings.TrimSpace(region.ID) != "" {
		return strings.TrimSpace(region.ID)
	}
	return "default"
}

func BundledVoiceServerID(inst *instance.Instance) string {
	if !VoiceBundled(inst) {
		return ""
	}
	return DefaultVoiceRegion(inst) + "-server-1"
}

func BundledVoiceServer(inst *instance.Instance) *instance.VoiceServer {
	id := BundledVoiceServerID(inst)
	if id == "" {
		return nil
	}
	port := func(key string, fallback int) int {
		if n, err := strconv.Atoi(strings.TrimSpace(inst.State.Settings[key])); err == nil && n > 0 {
			return n
		}
		return fallback
	}
	return &instance.VoiceServer{
		ID:       id,
		Region:   DefaultVoiceRegion(inst),
		Endpoint: voice.WSOrigin(inst.Origin()) + "/livekit",
		Key:      inst.Setting("LIVEKIT_API_KEY"),
		Secret:   inst.Setting("LIVEKIT_API_SECRET"),
		TCPPort:  port(settings.VoiceTCPPort, voice.FirstTCPPort),
		UDPPort:  port(settings.VoiceUDPPort, voice.FirstUDPPort),
		NodeIP:   strings.TrimSpace(inst.State.Settings[settings.VoicePublicIP]),
		Edge:     voice.EdgeInstance,
		Webhook:  "Fluxer's API",
	}
}

const (
	VoiceStartTimeout = 3 * time.Minute
	LiveKitStop       = 30 * time.Second
	FluxerVoiceStop   = host.VoiceEvacuation + 30*time.Second
	DrainNowTimeout   = 30 * time.Second
)

func InstanceFluxerVoiceStop(inst *instance.Instance) time.Duration {
	if inst == nil || !inst.State.HasFluxerVoice() {
		return 0
	}
	return FluxerVoiceStop
}

func VoiceStopTimeout(srv *instance.VoiceServer) time.Duration {
	if srv.FluxerVoice() {
		return FluxerVoiceStop
	}
	return LiveKitStop
}

func StopVoiceServer(ctx context.Context, e *engine.Engine, inst *instance.Instance, srv *instance.VoiceServer) error {
	return VoiceProject(e, inst, srv).StopWithin(context.WithoutCancel(ctx), VoiceStopTimeout(srv))
}

func DownVoiceServer(ctx context.Context, e *engine.Engine, srv *instance.VoiceServer, volumes bool) error {
	return e.Named(srv.Project, "").DownWithin(context.WithoutCancel(ctx), volumes, VoiceStopTimeout(srv))
}

func DrainVoiceNow(ctx context.Context, e *engine.Engine, srv *instance.VoiceServer) error {
	if !srv.FluxerVoice() {
		return nil
	}
	ctx, cancel := context.WithTimeout(context.WithoutCancel(ctx), DrainNowTimeout)
	defer cancel()
	argv, env := voice.ComposeDrainNow()
	err := e.Named(srv.Project, "").Exec(ctx, srv.Service(), engine.ExecOptions{Env: env}, argv...)
	if errors.Is(err, engine.ErrNotRunning) {
		return nil
	}
	return err
}

func VoiceEnv(inst *instance.Instance, srv *instance.VoiceServer) voice.Env {
	env := voice.Env{
		ID:          srv.ID,
		Key:         srv.Key,
		Secret:      srv.Secret,
		WebhookURL:  srv.Webhook,
		Network:     srv.Network,
		TCPPort:     srv.TCPPort,
		UDPPort:     srv.UDPPort,
		HTTPPort:    srv.HTTPPort,
		HTTPBind:    srv.HTTPBind,
		NodeIP:      srv.NodeIP,
		NodeIPv6:    srv.NodeIPv6,
		BindIP:      srv.BindIP,
		Image:       srv.Image,
		Memory:      srv.Memory,
		TurnServers: srv.Turn,
		Engine:      srv.Engine,
		Region:      srv.Region,
		Endpoint:    srv.Endpoint,
		MediaHost:   srv.MediaHost,
		EventsURL:   srv.Events,
		NodeURL:     srv.NodeURL,
		AdminPort:   srv.AdminPort,
		Compose:     inst.State.Runtime == instance.RuntimeCompose,
	}
	if srv.FluxerVoice() {
		env.MetricsToken = srv.Metrics
		env.DirectTurnURLs = srv.DirectTurnURLs
		env.DirectStunURLs = srv.DirectStunURLs
		env.DirectTurnSecret = srv.DirectTurnSecret
		if srv.NodeURL == "" && !inst.State.IsVoice() {
			env.DirectTurnURLs, env.DirectStunURLs, env.DirectTurnSecret = instanceDirectTurn(inst)
		}
		return env
	}
	if !inst.State.IsVoice() {
		env.StunPrimary = inst.Setting("FLUXER_LIVEKIT_STUN_PRIMARY")
		env.StunSecondary = inst.Setting("FLUXER_LIVEKIT_STUN_SECONDARY")
		env.LogLevel = inst.Setting("FLUXER_LIVEKIT_LOG_LEVEL")
		env.TurnServers, _ = settings.NormalTurnServers(inst.Setting(settings.TurnServersVar))
	}
	return env
}

func instanceDirectTurn(inst *instance.Instance) (turnURLs, stunURLs, secret string) {
	turnURLs = csvSetting(inst.Setting("FLUXER_VOICE_DIRECT_TURN_URLS"))
	secret = strings.TrimSpace(inst.Setting("FLUXER_VOICE_DIRECT_TURN_SECRET"))
	if turnURLs == "" || secret == "" {
		return "", "", ""
	}
	return turnURLs, csvSetting(inst.Setting("FLUXER_VOICE_DIRECT_TURN_STUN_URLS")), secret
}

func csvSetting(value string) string {
	var out []string
	for _, part := range strings.Split(value, ",") {
		if part = strings.TrimSpace(part); part != "" {
			out = append(out, part)
		}
	}
	return strings.Join(out, ",")
}

func VoiceSpec(inst *instance.Instance, srv *instance.VoiceServer) engine.Spec {
	if srv.FluxerVoice() {
		return engine.Spec{
			Name:  srv.Project,
			Dir:   voice.ServerDir(inst.Dir, srv.ID),
			Files: []string{voice.FluxerVoiceComposeFile},
			Env:   VoiceEnv(inst, srv).FluxerVoiceComposeValues(srv.Image),
		}
	}
	files := []string{voice.ComposeFile}
	if srv.HTTPPort > 0 {
		files = append(files, voice.HTTPComposeFile)
	}
	return engine.Spec{
		Name:  srv.Project,
		Dir:   voice.ServerDir(inst.Dir, srv.ID),
		Files: files,
		Env:   VoiceEnv(inst, srv).Values(),
	}
}

func VoiceProbeTarget(inst *instance.Instance, srv *instance.VoiceServer) (string, string) {
	switch {
	case srv.Edge == voice.EdgeNone:
		return voice.LocalBase(srv.HTTPBind, srv.HTTPPort), ""
	case inst.State.IsVoice():
		return voice.HTTPBase(srv.Endpoint), "127.0.0.1:443"
	}
	return voice.InstanceEdge(srv.Endpoint, inst.State.Settings[settings.EdgeMode], inst.Setting("FLUXER_HTTPS_PORT"), edgeBind(inst), inst.Setting(settings.EdgeListenVar))
}

func edgeBind(inst *instance.Instance) string {
	bind := strings.TrimSpace(inst.State.Settings[settings.EdgeBind])
	if bind == "" {
		bind = strings.TrimSpace(inst.Setting("FLUXER_EDGE_BIND"))
	}
	if bind == "" && inst.State.RunsFluxerd() {
		return settings.DefaultBind
	}
	if v, err := settings.NormaliseBind(bind); err == nil {
		return v
	}
	return bind
}

func IPv6EngineText(e *engine.Engine) string {
	switch {
	case e.Kind != engine.Docker:
		return fmt.Sprintf("voice servers on IPv6 need Docker %s or later, and this machine runs %s", engine.MinDockerIPv6, e.Kind)
	case e.Rootless:
		return "voice servers on IPv6 need rootful Docker, and this machine runs Docker rootless"
	}
	return fmt.Sprintf("voice servers on IPv6 need Docker %s or later, and this machine runs Docker %s", engine.MinDockerIPv6, e.Version)
}

func VoiceProject(e *engine.Engine, inst *instance.Instance, srv *instance.VoiceServer) *engine.Project {
	return e.Named(srv.Project, voice.ServerDir(inst.Dir, srv.ID))
}

func StaleVoiceEndpoints(inst *instance.Instance) []string {
	base := voice.WSOrigin(inst.Origin())
	var out []string
	for _, srv := range inst.State.Voice {
		if base != "" && srv.Edge == voice.EdgeInstance && srv.Endpoint != base+voice.Path(srv.ID) {
			out = append(out, srv.ID)
		}
	}
	return out
}

func MoveVoiceEndpoints(ctx context.Context, api *adminapi.Client, inst *instance.Instance) ([]string, error) {
	stale := StaleVoiceEndpoints(inst)
	base := voice.WSOrigin(inst.Origin())
	var moved []string
	var errs []error
	for i := range inst.State.Voice {
		srv := &inst.State.Voice[i]
		if !slices.Contains(stale, srv.ID) {
			continue
		}
		endpoint := base + voice.Path(srv.ID)
		body := adminapi.UpdateVoiceServerRequestBody{Endpoint: &endpoint}
		if srv.FluxerVoice() {
			origin := voice.MediaOrigin(endpoint, srv.MediaHost, srv.UDPPort)
			body.MediaOrigin = &origin
		}
		if _, err := api.UpdateVoiceServer(ctx, srv.Region, srv.ID, body); err != nil {
			errs = append(errs, fmt.Errorf("%s: %w", srv.ID, err))
			continue
		}
		srv.Endpoint = endpoint
		moved = append(moved, srv.ID)
	}
	if len(moved) > 0 {
		if err := save(inst); err != nil {
			errs = append(errs, err)
		}
	}
	return moved, errors.Join(errs...)
}

type AttachedVoice struct {
	Owner  *instance.Instance
	Server instance.VoiceServer
}

var (
	downInstance = func(ctx context.Context, e *engine.Engine, inst *instance.Instance) error {
		return e.Named(inst.Project(), inst.Dir).Down(context.WithoutCancel(ctx), false)
	}
	stopVoice = func(ctx context.Context, e *engine.Engine, v AttachedVoice, onEvent func(engine.Event)) error {
		if err := DrainVoiceNow(ctx, e, &v.Server); err != nil && onEvent != nil {
			onEvent(engine.Event{ID: v.Server.ID, Text: fmt.Sprintf("couldn't end its calls at once (%v). It drains as it stops.", err)})
		}
		return DownVoiceServer(ctx, e, &v.Server, false)
	}
	startVoice = func(ctx context.Context, e *engine.Engine, v AttachedVoice) error {
		p, err := e.Load(ctx, VoiceSpec(v.Owner, &v.Server))
		if err != nil {
			return err
		}
		return p.Up(ctx, engine.UpOptions{RemoveOrphans: true, Wait: true, WaitTimeout: VoiceStartTimeout})
	}
)

func VoiceOnNetwork(inst *instance.Instance) []AttachedVoice {
	network := inst.Network()
	var out []AttachedVoice
	add := func(owner *instance.Instance) {
		for _, srv := range owner.State.Voice {
			if srv.Network == network {
				out = append(out, AttachedVoice{Owner: owner, Server: srv})
			}
		}
	}
	add(inst)
	for _, dir := range instance.ReadRecord(instance.OwnScope()).Instances {
		if dir == inst.Dir {
			continue
		}
		if other, err := instance.Find(dir); err == nil && other.State.IsVoice() {
			add(other)
		}
	}
	return out
}

func detachVoice(ctx context.Context, e *engine.Engine, inst *instance.Instance, onEvent func(engine.Event)) ([]AttachedVoice, error) {
	servers := VoiceOnNetwork(inst)
	bg := context.WithoutCancel(ctx)
	if !inst.State.HasFluxerVoice() {
		for i, v := range servers {
			if err := stopVoice(bg, e, v, onEvent); err != nil {
				attachVoice(ctx, e, servers[:i])
				return nil, fmt.Errorf("deploy: stopping voice server %s: %w", v.Server.ID, err)
			}
		}
		return servers, nil
	}
	errs := make([]error, len(servers))
	var wg sync.WaitGroup
	for i := range servers {
		wg.Go(func() { errs[i] = stopVoice(bg, e, servers[i], onEvent) })
	}
	wg.Wait()
	var stopped []AttachedVoice
	var failed []error
	for i, err := range errs {
		if err != nil {
			failed = append(failed, fmt.Errorf("deploy: stopping voice server %s: %w", servers[i].Server.ID, err))
			continue
		}
		stopped = append(stopped, servers[i])
	}
	if len(failed) > 0 {
		attachVoice(ctx, e, stopped)
		return nil, errors.Join(failed...)
	}
	return servers, nil
}

func attachVoice(ctx context.Context, e *engine.Engine, servers []AttachedVoice) []string {
	bg := context.WithoutCancel(ctx)
	var failed []string
	for _, v := range servers {
		if err := startVoice(bg, e, v); err != nil {
			failed = append(failed, v.Server.ID)
		}
	}
	return failed
}
