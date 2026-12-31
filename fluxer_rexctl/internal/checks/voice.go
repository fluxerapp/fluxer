// SPDX-License-Identifier: AGPL-3.0-or-later

package checks

import (
	"bytes"
	"cmp"
	"context"
	"fmt"
	"maps"
	"net/http"
	"net/url"
	"slices"
	"strconv"
	"strings"
	"time"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/deploy"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/host"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/settings"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/voice"
)

func init() {
	Register(Check{ID: "voice-servers", Phases: Installed | Voice, Run: runVoiceServers})
	Register(Check{ID: "voice-endpoints", Phases: Installed, Run: runVoiceEndpoints, Fix: fixVoiceEndpoints})
	Register(Check{ID: "voice-ports", Phases: Installed | Voice, Run: runVoicePorts})
	Register(Check{ID: "voice-node-ip", Phases: Installed | Voice, Run: runVoiceNodeIP})
	Register(Check{ID: "voice-tls", Phases: Voice, Run: runVoiceTLS})
	Register(Check{ID: "voice-registration", Phases: Voice, Run: runVoiceRegistration})
	Register(Check{ID: "voice-webhook", Phases: Installed | Voice, Run: runVoiceWebhook})
	Register(Check{ID: "voice-reach", Phases: Installed | Voice, Run: runVoiceReach})
	Register(Check{ID: "voice-keys", Phases: Installed, Run: runVoiceKeys})
	Register(Check{ID: "voice-health", Phases: Installed, Run: runVoiceHealth})
}

var voiceHTTP = &http.Client{Timeout: 15 * time.Second}

func (e *Env) voiceServers() []instance.VoiceServer {
	if e.Instance == nil || e.Instance.State == nil {
		return nil
	}
	return e.Instance.State.Voice
}

func (e *Env) voiceLogs(ctx context.Context, s instance.VoiceServer, tail int) string {
	if e.Native {
		return e.nativeLogs(ctx, s.Child(), tail)
	}
	var buf bytes.Buffer
	if err := deploy.VoiceProject(e.Engine, e.Instance, &s).Logs(ctx, engine.LogsOptions{Tail: tail, Stdout: &buf}, s.Service()); err != nil {
		return ""
	}
	return buf.String()
}

func (e *Env) nativeLogs(ctx context.Context, child string, tail int) string {
	var buf bytes.Buffer
	if err := e.stack().Logs(ctx, engine.LogsOptions{Tail: tail, Stdout: &buf}, child); err != nil {
		return ""
	}
	return buf.String()
}

func (e *Env) runsVoice() bool { return e.Engine != nil || e.Native && e.Instance != nil }

func (e *Env) voiceServerUp(ctx context.Context, s instance.VoiceServer) bool {
	if e.Native {
		cs, err := e.containers(ctx)
		return err == nil && slices.ContainsFunc(cs, func(c engine.Container) bool {
			return c.Service == s.Child() && c.State == "running" && (c.Health == "" || c.Health == "healthy")
		})
	}
	cs, err := deploy.VoiceProject(e.Engine, e.Instance, &s).PS(ctx)
	return err == nil && len(cs) > 0 && cs[0].State == "running" && (cs[0].Health == "" || cs[0].Health == "healthy")
}

func runVoiceServers(ctx context.Context, e *Env) Result {
	servers := e.voiceServers()
	if len(servers) == 0 || !e.runsVoice() {
		return skip("")
	}
	var bad []string
	for _, s := range servers {
		if !e.voiceServerUp(ctx, s) {
			bad = append(bad, s.ID+" isn't running")
			continue
		}
		base, dial := deploy.VoiceProbeTarget(e.Instance, &s)
		if err := voice.ProbeThroughEdge(ctx, base, dial, true); err != nil {
			bad = append(bad, s.ID+" doesn't respond through the edge")
		}
	}
	if len(bad) > 0 {
		r := fail(strings.Join(bad, ", ")+".", "Run rexctl voice status to see why, and rexctl voice remove <id> for a server you no longer need.")
		r.Details = bad
		return r
	}
	if len(servers) == 1 {
		return pass("The voice server runs and responds.")
	}
	return pass(fmt.Sprintf("All %d voice servers run and respond.", len(servers)))
}

func runVoiceEndpoints(_ context.Context, e *Env) Result {
	if e.Instance == nil || e.Instance.State == nil || e.Instance.State.IsVoice() {
		return skip("")
	}
	if !slices.ContainsFunc(e.Instance.State.Voice, func(s instance.VoiceServer) bool { return s.Edge == voice.EdgeInstance }) {
		return skip("")
	}
	stale := deploy.StaleVoiceEndpoints(e.Instance)
	if len(stale) == 0 {
		return pass("Every voice server uses your instance's address.")
	}
	origin := voice.WSOrigin(e.Instance.Origin())
	var details []string
	for _, id := range stale {
		if s := e.Instance.State.VoiceServer(id); s != nil {
			details = append(details, fmt.Sprintf("%s uses %s", id, s.Endpoint))
		}
	}
	r := fail(fmt.Sprintf("%s still %s the old address of your instance.", ui.JoinAnd(stale), pick(len(stale), "uses", "use")), fmt.Sprintf("Run rexctl doctor --fix to move %s to %s.", pick(len(stale), "it", "them"), origin))
	r.Details = details
	r.Fixable = true
	return r
}

func fixVoiceEndpoints(ctx context.Context, e *Env) error {
	if e.Admin == nil {
		return errNoFix
	}
	origin := voice.WSOrigin(e.Instance.Origin())
	var steps []host.Step
	var restart []string
	for _, id := range deploy.StaleVoiceEndpoints(e.Instance) {
		steps = append(steps, host.Step{Do: fmt.Sprintf("Tells your instance that %s now uses %s.", id, origin+voice.Path(id))})
		if s := e.Instance.State.VoiceServer(id); s != nil && s.FluxerVoice() {
			restart = append(restart, id)
		}
	}
	if len(steps) == 0 {
		return nil
	}
	var moved []string
	steps[len(steps)-1].Run = func(ctx context.Context) error {
		var err error
		moved, err = deploy.MoveVoiceEndpoints(ctx, e.Admin, e.Instance)
		return err
	}
	if len(restart) > 0 && e.RefreshVoice != nil {
		steps = append(steps, host.Step{
			Do: fmt.Sprintf("Restarts %s so calls connect to %s at the new address.", ui.JoinAnd(restart), pick(len(restart), "it", "them")),
			Run: func(ctx context.Context) error {
				e.RefreshVoice(ctx, moved)
				return nil
			},
		})
	}
	return e.run(ctx, steps...)
}

func runVoicePorts(ctx context.Context, e *Env) Result {
	servers := e.voiceServers()
	if len(servers) == 0 || !e.runsVoice() {
		return skip("")
	}
	if e.Native {
		return runNativeVoicePorts(ctx, servers)
	}
	owners, err := e.Engine.PublishedHostPorts(ctx)
	if err != nil {
		return skip("")
	}
	var problems []string
	var ports []host.Port
	for _, s := range servers {
		for _, p := range mediaPorts(s) {
			ports = append(ports, p)
			mine, other := false, ""
			for _, o := range owners {
				if o.Number == p.Number && o.Proto == p.Proto {
					if o.Project == s.Project {
						mine = true
					} else {
						other = o.Project
					}
				}
			}
			switch {
			case other != "":
				problems = append(problems, fmt.Sprintf("%s of %s is also published by %s", p, s.ID, other))
			case !mine:
				problems = append(problems, fmt.Sprintf("%s of %s isn't published", p, s.ID))
			}
		}
	}
	if fw, err := host.DetectFirewall(ctx); err == nil && fw != host.FirewallNone {
		if closed, err := host.ClosedPorts(ctx, fw, ports); err == nil {
			for _, p := range closed {
				problems = append(problems, fmt.Sprintf("%s is closed in %s", p, fw))
			}
		}
	}
	if len(problems) > 0 {
		r := fail(strings.Join(problems, ", ")+".", "Open the ports in the firewall on this machine and at your provider, and run rexctl voice status.")
		r.Details = problems
		return r
	}
	return pass("Every voice port is published. Check that your provider's firewall lets them in too.")
}

func runNativeVoicePorts(ctx context.Context, servers []instance.VoiceServer) Result {
	var problems []string
	var ports []host.Port
	for _, s := range servers {
		for _, p := range mediaPorts(s) {
			ports = append(ports, p)
			if used, _, err := host.PortInUse(p.Proto, p.Number); err == nil && !used {
				problems = append(problems, fmt.Sprintf("%s of %s isn't open", p, s.ID))
			}
		}
	}
	if fw, err := host.DetectFirewall(ctx); err == nil && fw != host.FirewallNone {
		if closed, err := host.ClosedPorts(ctx, fw, ports); err == nil {
			for _, p := range closed {
				problems = append(problems, fmt.Sprintf("%s is closed in %s", p, fw))
			}
		}
	}
	if len(problems) > 0 {
		r := fail(strings.Join(problems, ", ")+".", "Open the ports in the firewall on this machine and at your provider, and run rexctl voice status.")
		r.Details = problems
		return r
	}
	return pass("Every voice port is open on this machine. Check that your provider's firewall lets them in too.")
}

func runVoiceNodeIP(ctx context.Context, e *Env) Result {
	servers := e.voiceServers()
	if len(servers) == 0 || !e.runsVoice() {
		return skip("")
	}
	public4, err4 := host.PublicIPv4(ctx)
	seen6, _ := host.PublicIPv6(ctx)
	public6 := voice.MachineIPv6(seen6)
	chosen := strings.TrimSpace(e.Instance.State.Settings[settings.VoicePublicIP])
	var problems []string
	for _, s := range servers {
		if s.NodeIPv6 != "" && public6 != "" && s.NodeIPv6 != public6 {
			problems = append(problems, fmt.Sprintf("%s gives clients %s and this machine's public IPv6 address is %s", s.ID, s.NodeIPv6, public6))
		}
		if s.NodeIP != "" {
			if err4 == nil && s.NodeIP != public4 && s.BindIP == "" && s.NodeIP != chosen {
				problems = append(problems, fmt.Sprintf("%s gives clients %s and this machine's public IPv4 address is %s", s.ID, s.NodeIP, public4))
			}
			continue
		}
		if s.NodeIPv6 != "" {
			continue
		}
		if strings.Contains(strings.ToLower(e.voiceLogs(ctx, s, 300)), "could not resolve external ip") {
			problems = append(problems, s.ID+" can't find its public address")
		}
	}
	if len(problems) > 0 {
		fix := "Run rexctl config set voice.public_ip with the right address. A server added with --ip keeps its address. Remove it and add it again with the right --ip."
		if e.Instance.State.IsVoice() {
			fix = "Run rexctl voice remove <id>, then rexctl voice join with a new token and --ip set to the right address."
		}
		return warn(strings.Join(problems, ", ")+".", fix)
	}
	return pass("Voice servers give clients the right address.")
}

func runVoiceTLS(ctx context.Context, e *Env) Result {
	var problems []string
	checked := 0
	for _, s := range e.voiceServers() {
		if s.Edge != voice.EdgeOwn {
			continue
		}
		checked++
		exp, err := voice.CertificateExpiry(ctx, s.Endpoint, "127.0.0.1:443")
		switch {
		case err != nil:
			problems = append(problems, fmt.Sprintf("%s has no valid certificate (%v)", s.Endpoint, err))
		case time.Until(exp) < 48*time.Hour:
			problems = append(problems, fmt.Sprintf("the certificate of %s expires %s", s.Endpoint, exp.Local().Format("2 January at 15:04 MST")))
		}
	}
	if checked == 0 {
		return skip("")
	}
	if len(problems) > 0 {
		logs := "docker logs fluxer-voice-edge-edge-1"
		if e.Instance.State.IsNative() || e.Instance.State.IsContainer() {
			logs = "rexctl logs"
		}
		return fail(strings.Join(problems, ", ")+".", "Check that ports 80 and 443 are open to the internet. "+logs+" shows the ACME error.")
	}
	return pass("Voice certificates are valid for more than 2 days.")
}

func runVoiceRegistration(ctx context.Context, e *Env) Result {
	servers := e.voiceServers()
	if len(servers) == 0 {
		return skip("")
	}
	client := &voice.Client{HTTP: voiceHTTP}
	var problems []string
	fix := "Run rexctl voice status, and rexctl voice remove <id> for a server the instance no longer knows."
	for _, s := range servers {
		node, err := client.GetNode(ctx, s.NodeURL, s.Key, s.Secret)
		switch voice.CodeOf(err) {
		case "":
		case voice.CodeNodeUnknown:
			problems = append(problems, fmt.Sprintf("%s was deleted on %s", s.ID, s.Instance))
			fix = "Run rexctl voice remove " + s.ID + ", then join again with a new token from rexctl voice token."
			continue
		case voice.CodeTokenExpired:
			return fail(voice.ClockProblem(err, s.Instance, time.Now())+".", voice.ClockFix)
		case voice.CodeSignatureInvalid:
			problems = append(problems, fmt.Sprintf("%s has another secret on %s", s.ID, s.Instance))
			fix = "Put the server's secret back in the admin panel. It's " + s.SecretSource(e.Instance.Dir) + ". Or run rexctl voice remove " + s.ID + " and join again with a new token."
			continue
		}
		if err != nil {
			problems = append(problems, fmt.Sprintf("%s can't connect to %s (%v)", s.ID, s.Instance, err))
			continue
		}
		if node.Endpoint != s.Endpoint || node.RegionID != s.Region {
			problems = append(problems, fmt.Sprintf("%s is registered with %s in %s, and this machine serves %s in %s", s.ID, node.Endpoint, node.RegionID, s.Endpoint, s.Region))
		}
	}
	if len(problems) > 0 {
		return fail(strings.Join(problems, ", ")+".", fix)
	}
	return pass("Every voice server is registered with its instance.")
}

func runVoiceWebhook(ctx context.Context, e *Env) Result {
	servers := e.voiceServers()
	if len(servers) == 0 || !e.runsVoice() {
		return skip("")
	}
	client := &voice.Client{HTTP: voiceHTTP}
	var problems []string
	rejected, fluxerVoiceFailed := false, false
	for _, s := range servers {
		if s.FluxerVoice() {
			if problem := e.fluxerVoiceEventProblem(ctx, s); problem != "" {
				problems = append(problems, problem)
				fluxerVoiceFailed = true
			}
			continue
		}
		logs := strings.ToLower(e.voiceLogs(ctx, s, 2000))
		if i := strings.LastIndex(logs, "failed to send webhook"); i >= 0 && i > strings.LastIndex(logs, "sent webhook") {
			problems = append(problems, fmt.Sprintf("%s can't send webhooks to %s", s.ID, s.Webhook))
			continue
		}
		problem, fault := webhookProblem(ctx, client, s, e.webhookTarget(s))
		switch fault {
		case webhookClock:
			return fail(problem+".", voice.ClockFix)
		case webhookSecret:
			rejected = true
		}
		if problem != "" {
			problems = append(problems, problem)
		}
	}
	if len(problems) > 0 {
		fix := "Check that the webhook URL responds, and that no firewall or bot protection in front of the instance blocks it."
		if fluxerVoiceFailed {
			fix += " A Fluxer voice server counts from its last start, so restart it once the cause is fixed."
		}
		if rejected {
			fix = "Put the server's own secret back in the admin panel. It's FLUXER_VOICE_API_SECRET in voice/<id>/.env in " + e.Instance.Dir + "."
		}
		return fail(strings.Join(problems, ", ")+".", fix)
	}
	return pass("Your instance accepts webhooks from every voice server.")
}

var fluxerVoiceEvents = func(ctx context.Context, e *Env, s instance.VoiceServer) (voice.EventFailures, error) {
	base, dial := deploy.VoiceProbeTarget(e.Instance, &s)
	return voice.FluxerVoiceEvents(ctx, base, dial, s.Metrics, true)
}

var voiceServerRunning = func(ctx context.Context, e *Env, s instance.VoiceServer) bool { return e.voiceServerUp(ctx, s) }

func (e *Env) fluxerVoiceEventProblem(ctx context.Context, s instance.VoiceServer) string {
	if s.Metrics == "" || !voiceServerRunning(ctx, e, s) {
		return ""
	}
	failures, err := fluxerVoiceEvents(ctx, e, s)
	switch {
	case err != nil:
		return fmt.Sprintf("rexctl can't read the event counters of %s (%v)", s.ID, err)
	case !failures.Any():
		return ""
	}
	var parts []string
	if failures.Rejected > 0 {
		parts = append(parts, fmt.Sprintf("%d rejected", failures.Rejected))
	}
	if failures.NeverDelivered() {
		parts = append(parts, fmt.Sprintf("%d failed", failures.Failed))
	}
	if failures.Dropped > 0 {
		parts = append(parts, fmt.Sprintf("%d dropped", failures.Dropped))
	}
	return fmt.Sprintf("%s can't post events to %s (%s)", s.ID, cmp.Or(s.Events, "your instance"), ui.JoinAnd(parts))
}

type reachStep struct {
	name string
	what string
}

const reachProbeMode = "reach"

var reachSteps = []reachStep{
	{"DNS", "the endpoint's hostname doesn't resolve"},
	{"media DNS", "the media hostname doesn't resolve"},
	{"media host", "the media host is proxied"},
	{"TCP or TLS", "the signalling connection failed"},
	{"WS", "the signalling WebSocket failed"},
	{"QUIC", "the QUIC handshake failed"},
}

var runReachProbe = func(ctx context.Context, e *Env, s instance.VoiceServer, args []string) (string, error) {
	ctx, cancel := context.WithTimeout(ctx, time.Minute)
	defer cancel()
	var out bytes.Buffer
	opts := engine.ExecOptions{Stdout: &out, Stderr: &out}
	argv := append([]string{voice.FluxerVoiceBinary, "probe"}, args...)
	if e.Native {
		set, err := deploy.ReleaseSet(e.Instance)
		if err != nil {
			return "", err
		}
		err = e.stack().Exec(ctx, set, s.Child(), opts, argv...)
		return out.String(), err
	}
	argv[0] = voice.FluxerVoiceImageBinary
	err := deploy.VoiceProject(e.Engine, e.Instance, &s).Exec(ctx, s.Service(), opts, argv...)
	return out.String(), err
}

func reachArgs(s instance.VoiceServer) ([]string, string, int) {
	u, err := url.Parse(s.Endpoint)
	if err != nil || u.Hostname() == "" {
		return nil, "", 0
	}
	port := 443
	if p, err := strconv.Atoi(u.Port()); err == nil {
		port = p
	}
	args := []string{"--" + reachProbeMode, u.Hostname(), "--port", strconv.Itoa(port), "--quic-port", strconv.Itoa(s.UDPPort)}
	if path := strings.TrimRight(u.Path, "/"); path != "" {
		args = append(args, "--path", path)
	}
	if u.Scheme == "ws" {
		args = append(args, "--plain")
	}
	if s.MediaHost != "" {
		args = append(args, "--quic-host", s.MediaHost)
	}
	for _, a := range []string{s.NodeIP, s.NodeIPv6} {
		if a != "" {
			args = append(args, "--node-address", a)
		}
	}
	return args, u.Hostname(), port
}

func reachProblem(s instance.VoiceServer, host string, tcpPort int, out string) string {
	media := voice.MediaHost(s.Endpoint, s.MediaHost)
	for line := range strings.Lines(out) {
		rest, ok := strings.CutPrefix(strings.TrimSpace(line), reachProbeMode+" failed at ")
		if !ok {
			continue
		}
		for _, step := range reachSteps {
			detail, ok := strings.CutPrefix(rest, step.name+": ")
			if !ok {
				continue
			}
			where := fmt.Sprintf("%s:%d/tcp", host, tcpPort)
			switch step.name {
			case "QUIC":
				where = fmt.Sprintf("%s:%d/udp", media, s.UDPPort)
			case "media host", "media DNS":
				where = media
			case "DNS":
				where = host
			}
			return fmt.Sprintf("%s isn't reachable at %s, %s at the %s step (%s)", s.ID, where, step.what, step.name, detail)
		}
	}
	return ""
}

func runVoiceReach(ctx context.Context, e *Env) Result {
	var servers []instance.VoiceServer
	if !e.runsVoice() {
		return skip("")
	}
	for _, s := range e.voiceServers() {
		if s.FluxerVoice() && voiceServerRunning(ctx, e, s) {
			servers = append(servers, s)
		}
	}
	if len(servers) == 0 {
		return skip("")
	}
	var problems []string
	ports := map[string]bool{}
	proxied := false
	for _, s := range servers {
		args, host, tcpPort := reachArgs(s)
		if args == nil {
			continue
		}
		out, err := runReachProbe(ctx, e, s, args)
		if err == nil && strings.Contains(out, reachProbeMode+" ok") {
			continue
		}
		problem := reachProblem(s, host, tcpPort, out)
		switch {
		case problem == "" && err != nil:
			problems = append(problems, fmt.Sprintf("rexctl can't run the connection probe for %s (%v)", s.ID, err))
			continue
		case problem == "":
			problems = append(problems, fmt.Sprintf("%s gave an answer rexctl can't read: %s", s.ID, strings.TrimSpace(out)))
			continue
		}
		problems = append(problems, problem)
		switch {
		case strings.Contains(problem, "at the media host step"):
			proxied = true
		case strings.Contains(problem, "at the QUIC step"):
			ports[fmt.Sprintf("%d/udp", s.UDPPort)] = true
		case strings.Contains(problem, "at the TCP or TLS step"):
			ports[fmt.Sprintf("%d/tcp", tcpPort)] = true
		}
	}
	if len(problems) == 0 {
		return pass("Every Fluxer voice server answers on its public address, signalling and QUIC. This ran from this machine, so check from outside too.")
	}
	var fixes []string
	if len(ports) > 0 {
		fixes = append(fixes, fmt.Sprintf("Open %s in the firewall on this machine and at your provider.", ui.JoinAnd(slices.Sorted(maps.Keys(ports)))))
	}
	if proxied {
		fixes = append(fixes, "Set the media host to DNS only and point it at this machine, or at a tunnel that forwards its UDP port, and run rexctl config set voice.public_ip with the tunnel's address. Call media can't go through a web proxy or a tunnel that passes only web traffic.")
	}
	fixes = append(fixes, "Run rexctl voice logs <id> to read the server's log output.")
	r := fail(strings.Join(problems, ", ")+".", strings.Join(fixes, " "))
	r.Details = problems
	return r
}

func (e *Env) webhookTarget(s instance.VoiceServer) string {
	u, err := url.Parse(s.Webhook)
	if err != nil || u.Hostname() != "api" || e.Instance == nil {
		return s.Webhook
	}
	return strings.TrimRight(e.Instance.Origin(), "/") + "/api" + u.Path
}

type webhookFault int

const (
	webhookOK webhookFault = iota
	webhookDown
	webhookSecret
	webhookClock
)

func webhookProblem(ctx context.Context, client *voice.Client, s instance.VoiceServer, target string) (string, webhookFault) {
	now := time.Now()
	status, date, err := client.TestWebhook(ctx, target, s.Key, s.Secret, now)
	host := target
	if u, perr := url.Parse(target); perr == nil {
		host = u.Host
	}
	rejected := status == http.StatusBadRequest || status == http.StatusUnauthorized
	switch {
	case err != nil:
		return fmt.Sprintf("%s can't connect to %s (%v)", s.ID, target, err), webhookDown
	case rejected && voice.ClockOff(date, host, now) != "":
		return voice.ClockOff(date, host, now), webhookClock
	case rejected:
		return fmt.Sprintf("%s rejects webhooks signed with the secret of %s", target, s.ID), webhookSecret
	case status < 200 || status > 299:
		return fmt.Sprintf("%s gets webhooks from %s and returns HTTP %d", target, s.ID, status), webhookDown
	}
	return "", webhookOK
}

func runVoiceKeys(ctx context.Context, e *Env) Result {
	if e.Admin == nil || e.Instance == nil || e.Instance.State.IsVoice() {
		return skip("")
	}
	regions, err := e.Admin.VoiceRegions(ctx)
	if err != nil {
		return skip("")
	}
	var shared []string
	for _, r := range regions {
		for _, s := range r.Servers {
			if s.DuplicateApiKey {
				shared = append(shared, s.ServerId)
			}
		}
	}
	if len(shared) > 0 {
		slices.Sort(shared)
		return warn(fmt.Sprintf("Voice servers %s share an API key.", ui.JoinAnd(shared)),
			"Give each server its own key. Remove the newer server and add it again with rexctl voice add or rexctl voice join.")
	}
	return pass("Every voice server has its own API key.")
}

func runVoiceHealth(ctx context.Context, e *Env) Result {
	if e.Admin == nil || e.Instance == nil || e.Instance.State.IsVoice() {
		return skip("")
	}
	regions, err := e.Admin.VoiceRegions(ctx)
	if err != nil {
		return skip("")
	}
	var down, stuck []string
	for _, r := range regions {
		for _, s := range r.Servers {
			if !s.IsActive {
				continue
			}
			if s.Health.Status == "down" {
				down = append(down, s.ServerId+" at "+s.Endpoint)
			}
			if s.Draining && s.UpdatedAt != nil {
				if t, err := time.Parse(time.RFC3339, *s.UpdatedAt); err == nil && time.Since(t) > time.Hour {
					stuck = append(stuck, s.ServerId)
				}
			}
		}
	}
	switch {
	case len(down) > 0:
		return fail(fmt.Sprintf("%s %s down.", ui.JoinAnd(down), pick(len(down), "is", "are")), "Run rexctl voice status on the machine that runs each one.")
	case len(stuck) > 0:
		return warn(fmt.Sprintf("%s %s been draining for more than an hour.", ui.JoinAnd(stuck), pick(len(stuck), "has", "have")), "Clear Draining in the admin panel, or remove the servers.")
	}
	return pass("Every active voice server is up.")
}

func pick(n int, one, many string) string {
	if n == 1 {
		return one
	}
	return many
}

func mediaPorts(s instance.VoiceServer) []host.Port {
	var out []host.Port
	for _, p := range s.MediaPorts() {
		out = append(out, host.Port{Number: p.Number, Proto: p.Proto})
	}
	return out
}
