// SPDX-License-Identifier: AGPL-3.0-or-later

package voice

import (
	"context"
	"crypto/hmac"
	"crypto/rand"
	"crypto/sha256"
	_ "embed"
	"encoding/base64"
	"encoding/json"
	"fmt"
	"io"
	"maps"
	"net"
	"net/http"
	"net/url"
	"slices"
	"strconv"
	"strings"
	"time"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/envfile"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/host"
)

const (
	EngineLiveKit          = "livekit"
	EngineFluxerVoice      = "fluxer-voice"
	BackendFluxerVoice     = "fluxer_voice"
	FluxerVoiceEnvFile     = "fluxer-voice.env"
	FluxerVoiceComposeFile = "fluxer-voice.compose.yml"
	FluxerVoiceSecretFile  = "api-secret"
	FluxerVoiceMetricsFile = "metrics-token"
	FluxerVoiceDirectFile  = "direct-turn-secret"
	FluxerVoiceBinary      = "fluxer-voice"
	FluxerVoiceImageBinary = "/opt/fluxer/current/bin/fluxer-voice"
	FluxerVoiceEventsPath  = "/webhooks/fluxer-voice"
	FluxerVoiceNodePath    = "/voice/node"
	FluxerVoiceFirstUDP    = 7900
	FluxerVoiceDrain       = "15m"
	FluxerVoiceMigrateMode = "manual"
	FluxerVoiceComposeHTTP = 7890
	fluxerVoiceAdmin       = 7891
	fluxerVoicePrefix      = "FLUXER_VOICE_SERVER_"
	privateProxies         = "10.0.0.0/8,172.16.0.0/12,192.168.0.0/16,100.64.0.0/10,fc00::/7,127.0.0.1/32,::1/128"
	controlAudience        = "fluxer-voice-control"
	controlPathPrefix      = "/_fluxer/v1/"
	controlTokenLife       = time.Minute
	RoomsUnlistedHeader    = "Fluxer-Voice-Rooms-Unlisted"
	RoomReplyTimeout       = time.Second
)

//go:embed fluxer-voice.compose.yml
var fluxerVoiceCompose []byte

var Engines = []string{EngineLiveKit, EngineFluxerVoice}

func ValidEngine(engine string) bool { return slices.Contains(Engines, engine) }

func EngineState(engine string) string {
	if engine == EngineFluxerVoice {
		return EngineFluxerVoice
	}
	return ""
}

func EngineName(engine string) string {
	if engine == EngineFluxerVoice {
		return "Fluxer voice"
	}
	return "LiveKit"
}

func FluxerVoiceCompose() []byte { return slices.Clone(fluxerVoiceCompose) }

func PickUDPPort(taken map[host.Port]bool, free func(number int, proto string) bool) int {
	for udp := FluxerVoiceFirstUDP; udp <= 65535; udp++ {
		if !taken[host.Port{Number: udp, Proto: "udp"}] && (free == nil || free(udp, "udp")) {
			return udp
		}
	}
	return 0
}

func MediaOrigin(endpoint, mediaHost string, udpPort int) string {
	host := MediaHost(endpoint, mediaHost)
	if host == "" || udpPort <= 0 {
		return ""
	}
	if strings.Contains(host, ":") {
		host = "[" + host + "]"
	}
	if udpPort == 443 {
		return "https://" + host
	}
	return "https://" + host + ":" + strconv.Itoa(udpPort)
}

func FluxerVoiceURLs(apiBase string) (events, node string) {
	base := strings.TrimRight(apiBase, "/")
	return base + FluxerVoiceEventsPath, base + FluxerVoiceNodePath
}

func MediaHost(endpoint, mediaHost string) string {
	if mediaHost != "" {
		return mediaHost
	}
	u, err := url.Parse(endpoint)
	if err != nil {
		return ""
	}
	return u.Hostname()
}

func (e Env) quicBind() string {
	udp := strconv.Itoa(e.UDPPort)
	switch {
	case e.BindIP != "" && !e.Compose:
		return net.JoinHostPort(e.BindIP, udp)
	case e.NodeIPv6 != "":
		return net.JoinHostPort("::", udp)
	}
	return net.JoinHostPort("0.0.0.0", udp)
}

func (e Env) FluxerVoiceValues() map[string]string {
	out := map[string]string{
		"SERVER_ID":          e.ID,
		"REGION_ID":          e.Region,
		"API_KEY":            e.Key,
		"API_SECRET_FILE":    FluxerVoiceSecretFile,
		"METRICS_TOKEN_FILE": FluxerVoiceMetricsFile,
		"EVENTS_URL":         e.EventsURL,
		"NODE_URL":           e.NodeURL,
		"CLIENT_IP_SOURCE":   "xff",
		"QUIC_BIND":          e.quicBind(),
		"QUIC_PUBLIC_HOST":   MediaHost(e.Endpoint, e.MediaHost),
		"QUIC_PUBLIC_PORT":   strconv.Itoa(e.UDPPort),
		"DRAIN_TIMEOUT":      FluxerVoiceDrain,
		"MIGRATE_MODE":       FluxerVoiceMigrateMode,
		"HTTP_BIND":          net.JoinHostPort(NativeLoopback, strconv.Itoa(e.HTTPPort)),
		"ADMIN_BIND":         net.JoinHostPort(NativeLoopback, strconv.Itoa(e.AdminPort)),
		"PRODUCTION":         strconv.FormatBool(e.EventsURL != "" && e.NodeURL != ""),
	}
	if e.DirectTurnURLs != "" || e.DirectStunURLs != "" {
		out["DIRECT_ENABLED"] = "true"
		out["DIRECT_TURN_URLS"] = e.DirectTurnURLs
		out["DIRECT_STUN_URLS"] = e.DirectStunURLs
	}
	if e.DirectTurnURLs != "" && e.DirectTurnSecret != "" {
		out["DIRECT_TURN_SECRET_FILE"] = FluxerVoiceDirectFile
	}
	switch {
	case e.Compose:
		out["HTTP_BIND"] = net.JoinHostPort("0.0.0.0", strconv.Itoa(FluxerVoiceComposeHTTP))
		out["HTTP_ALLOW_PUBLIC"] = "true"
		out["ADMIN_BIND"] = composeAdminBind()
		out["TRUSTED_PROXIES"] = privateProxies
	case e.HTTPBind != "" && !loopbackBind(e.HTTPBind):
		out["HTTP_BIND"] = net.JoinHostPort(strings.Trim(e.HTTPBind, "[]"), strconv.Itoa(e.HTTPPort))
		out["HTTP_ALLOW_PUBLIC"] = "true"
		out["TRUSTED_PROXIES"] = privateProxies
	case e.HTTPBind != "":
		out["HTTP_BIND"] = net.JoinHostPort(strings.Trim(e.HTTPBind, "[]"), strconv.Itoa(e.HTTPPort))
	}
	prefixed := make(map[string]string, len(out))
	for k, v := range out {
		if v != "" {
			prefixed[fluxerVoicePrefix+k] = v
		}
	}
	return prefixed
}

func composeAdminBind() string {
	return net.JoinHostPort(NativeLoopback, strconv.Itoa(fluxerVoiceAdmin))
}

func ComposeDrainNow() (argv, env []string) {
	return []string{FluxerVoiceImageBinary, "drain", "--now"}, []string{fluxerVoicePrefix + "ADMIN_BIND=" + composeAdminBind()}
}

func NativeDrainNow() []string {
	return []string{FluxerVoiceBinary, "drain", "--now"}
}

func loopbackBind(bind string) bool {
	ip := net.ParseIP(strings.Trim(bind, "[]"))
	return ip != nil && ip.IsLoopback()
}

func (e Env) FluxerVoiceFile() []byte {
	values := e.FluxerVoiceValues()
	var b strings.Builder
	for _, k := range slices.Sorted(maps.Keys(values)) {
		fmt.Fprintf(&b, "%s=%s\n", k, envfile.Quote(values[k]))
	}
	return []byte(b.String())
}

var fluxerVoiceManaged = []string{
	"SERVER_ID", "REGION_ID", "API_KEY", "API_SECRET", "API_SECRET_FILE", "API_SECRET_PREVIOUS", "METRICS_TOKEN", "METRICS_TOKEN_FILE",
	"EVENTS_URL", "NODE_URL", "CLIENT_IP_SOURCE", "TRUSTED_PROXIES", "QUIC_BIND", "QUIC_PUBLIC_HOST", "QUIC_PUBLIC_PORT",
	"DRAIN_TIMEOUT", "MIGRATE_MODE", "HTTP_BIND", "HTTP_ALLOW_PUBLIC", "ADMIN_BIND", "PRODUCTION",
	"DIRECT_ENABLED", "DIRECT_TURN_URLS", "DIRECT_STUN_URLS", "DIRECT_TURN_SECRET", "DIRECT_TURN_SECRET_FILE",
}

func MergeFluxerVoiceFile(have, want []byte) []byte {
	old, err := envfile.Parse("", have)
	if err != nil || len(have) == 0 {
		return want
	}
	var b strings.Builder
	b.Write(want)
	kept := map[string]string{}
	for _, k := range old.Keys() {
		name, ok := strings.CutPrefix(k, fluxerVoicePrefix)
		if ok && !slices.Contains(fluxerVoiceManaged, name) {
			kept[k] = old.Value(k)
		}
	}
	for _, k := range slices.Sorted(maps.Keys(kept)) {
		fmt.Fprintf(&b, "%s=%s\n", k, envfile.Quote(kept[k]))
	}
	return []byte(b.String())
}

func (e Env) FluxerVoiceSecrets() map[string][]byte {
	files := map[string][]byte{
		FluxerVoiceSecretFile:  []byte(e.Secret + "\n"),
		FluxerVoiceMetricsFile: []byte(e.MetricsToken + "\n"),
	}
	if e.DirectTurnURLs != "" && e.DirectTurnSecret != "" {
		files[FluxerVoiceDirectFile] = []byte(e.DirectTurnSecret + "\n")
	}
	return files
}

func (e Env) FluxerVoiceComposeValues(image string) map[string]string {
	return map[string]string{
		"FLUXER_IMAGE":          image,
		"FLUXER_VOICE_ID":       e.ID,
		"FLUXER_VOICE_NETWORK":  e.Network,
		"FLUXER_VOICE_UDP_PORT": strconv.Itoa(e.UDPPort),
		"FLUXER_VOICE_BIND_IP":  e.BindIP,
	}
}

type Ping struct {
	ServerID    string `json:"server_id"`
	MediaOrigin string `json:"media_origin"`
	Version     string `json:"version"`
}

func controlToken(key, secret, path string, body []byte, now time.Time) string {
	sum := sha256.Sum256(body)
	enc := base64.RawURLEncoding
	header, _ := json.Marshal(map[string]string{"alg": "HS256", "kid": key, "typ": "JWT"})
	payload, _ := json.Marshal(map[string]any{
		"aud":    controlAudience,
		"exp":    now.Add(controlTokenLife).Unix(),
		"iat":    now.Unix(),
		"iss":    key,
		"jti":    rand.Text(),
		"method": http.MethodPost,
		"path":   path,
		"sha256": base64.StdEncoding.EncodeToString(sum[:]),
	})
	input := enc.EncodeToString(header) + "." + enc.EncodeToString(payload)
	mac := hmac.New(sha256.New, []byte(secret))
	mac.Write([]byte(input))
	return input + "." + enc.EncodeToString(mac.Sum(nil))
}

func fluxerVoiceCall(ctx context.Context, base, dialAddr, key, secret string, insecure bool, method string, out any) (http.Header, error) {
	hc, tr, err := probeClient(base, dialAddr, insecure)
	if err != nil {
		return nil, err
	}
	defer tr.CloseIdleConnections()
	path := controlPathPrefix + method
	body := []byte("{}")
	req, err := http.NewRequestWithContext(ctx, http.MethodPost, strings.TrimRight(base, "/")+path, strings.NewReader(string(body)))
	if err != nil {
		return nil, err
	}
	req.Header.Set("Content-Type", "application/json")
	req.Header.Set("Authorization", "Bearer "+controlToken(key, secret, path, body, time.Now()))
	resp, err := hc.Do(req)
	if err != nil {
		return nil, err
	}
	defer resp.Body.Close()
	switch {
	case resp.StatusCode == http.StatusUnauthorized || resp.StatusCode == http.StatusForbidden:
		return nil, ErrKeyRejected
	case resp.StatusCode != http.StatusOK:
		return nil, fmt.Errorf("voice: %s returned %d", method, resp.StatusCode)
	}
	if err := json.NewDecoder(io.LimitReader(resp.Body, 4<<20)).Decode(out); err != nil {
		return nil, fmt.Errorf("voice: %s sent a reply rexctl can't read: %w", method, err)
	}
	return resp.Header, nil
}

func FluxerVoicePing(ctx context.Context, base, dialAddr, key, secret string, insecure bool) (*Ping, error) {
	var ping Ping
	if _, err := fluxerVoiceCall(ctx, base, dialAddr, key, secret, insecure, "ping", &ping); err != nil {
		return nil, err
	}
	return &ping, nil
}

func FluxerVoiceRooms(ctx context.Context, base, dialAddr, key, secret string, insecure bool) (RoomLoad, error) {
	var rooms []struct {
		Participants int `json:"num_participants"`
	}
	header, err := fluxerVoiceCall(ctx, base, dialAddr, key, secret, insecure, "list_rooms", &rooms)
	if err != nil {
		return RoomLoad{}, err
	}
	load := RoomLoad{Rooms: len(rooms), UnlistedUnknown: true}
	for _, r := range rooms {
		load.Participants += r.Participants
	}
	values := header.Values(RoomsUnlistedHeader)
	if len(values) == 0 {
		return load, nil
	}
	unlisted, err := strconv.Atoi(strings.TrimSpace(values[0]))
	if len(values) != 1 || err != nil || unlisted < 0 {
		return RoomLoad{}, fmt.Errorf("voice: list_rooms sent a %s header rexctl can't read: %q", RoomsUnlistedHeader, strings.Join(values, ", "))
	}
	load.Unlisted, load.UnlistedUnknown = unlisted, false
	return load, nil
}

type DrainWatch struct {
	idleSince time.Time
}

func (w *DrainWatch) Drained(load RoomLoad, err error, now time.Time) bool {
	if err != nil || load.Participants > 0 || load.Unlisted > 0 {
		w.idleSince = time.Time{}
		return false
	}
	if !load.UnlistedUnknown {
		return true
	}
	if w.idleSince.IsZero() {
		w.idleSince = now
		return false
	}
	return now.Sub(w.idleSince) >= RoomReplyTimeout
}

type EventFailures struct {
	Accepted uint64
	Rejected uint64
	Failed   uint64
	Dropped  uint64
}

func (f EventFailures) NeverDelivered() bool { return f.Failed > 0 && f.Accepted == 0 }

func (f EventFailures) Any() bool { return f.Rejected+f.Dropped > 0 || f.NeverDelivered() }

func FluxerVoiceEvents(ctx context.Context, base, dialAddr, metricsToken string, insecure bool) (EventFailures, error) {
	hc, tr, err := probeClient(base, dialAddr, insecure)
	if err != nil {
		return EventFailures{}, err
	}
	defer tr.CloseIdleConnections()
	req, err := http.NewRequestWithContext(ctx, http.MethodGet, strings.TrimRight(base, "/")+"/metrics", nil)
	if err != nil {
		return EventFailures{}, err
	}
	req.Header.Set("Authorization", "Bearer "+metricsToken)
	resp, err := hc.Do(req)
	if err != nil {
		return EventFailures{}, err
	}
	defer resp.Body.Close()
	switch {
	case resp.StatusCode == http.StatusUnauthorized || resp.StatusCode == http.StatusForbidden:
		return EventFailures{}, ErrKeyRejected
	case resp.StatusCode != http.StatusOK:
		return EventFailures{}, fmt.Errorf("voice: metrics returned %d", resp.StatusCode)
	}
	body, err := io.ReadAll(io.LimitReader(resp.Body, 8<<20))
	if err != nil {
		return EventFailures{}, err
	}
	return ParseEventFailures(string(body)), nil
}

func ParseEventFailures(exposition string) EventFailures {
	var out EventFailures
	for line := range strings.Lines(exposition) {
		line = strings.TrimSpace(line)
		if line == "" || strings.HasPrefix(line, "#") {
			continue
		}
		head, value, ok := strings.Cut(line, " ")
		if !ok {
			continue
		}
		n, err := strconv.ParseFloat(strings.TrimSpace(value), 64)
		if err != nil || n <= 0 {
			continue
		}
		name, labels, _ := strings.Cut(head, "{")
		switch {
		case name == "fluxer_voice_events_dropped_total":
			out.Dropped += uint64(n)
		case name != "fluxer_voice_events_sent_total":
		case strings.Contains(labels, `outcome="accepted"`):
			out.Accepted += uint64(n)
		case strings.Contains(labels, `outcome="rejected"`):
			out.Rejected += uint64(n)
		case strings.Contains(labels, `outcome="failed"`):
			out.Failed += uint64(n)
		}
	}
	return out
}

func Load(ctx context.Context, engine, base, dialAddr, key, secret string, insecure bool) (RoomLoad, error) {
	if engine == EngineFluxerVoice {
		return FluxerVoiceRooms(ctx, base, dialAddr, key, secret, insecure)
	}
	return ListRooms(ctx, base, dialAddr, key, secret, insecure)
}
