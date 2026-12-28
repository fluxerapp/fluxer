// SPDX-License-Identifier: AGPL-3.0-or-later

package instance

import (
	"encoding/json"
	"errors"
	"fmt"
	"maps"
	"os"
	"path/filepath"
	"reflect"
	"runtime"
	"slices"
	"strings"
	"syscall"
	"time"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/envfile"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/settings"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/voice"
)

const StateSchema = generatedSchema + 5

var ErrNewerState = errors.New("instance: state was written by a newer rexctl")

type State struct {
	Schema          int               `json:"schema"`
	Kind            string            `json:"kind,omitempty"`
	Project         string            `json:"project"`
	Engine          EngineRef         `json:"engine"`
	Runtime         string            `json:"runtime"`
	Layout          string            `json:"layout,omitempty"`
	Loopback        string            `json:"loopback,omitempty"`
	Release         string            `json:"release"`
	PreviousRelease string            `json:"previous_release"`
	PreviousBackup  string            `json:"previous_backup,omitempty"`
	FailedRelease   string            `json:"failed_release"`
	RolledBackFrom  string            `json:"rolled_back_from,omitempty"`
	Upgrade         *Upgrade          `json:"upgrade"`
	Pending         *Pending          `json:"pending"`
	Images          Images            `json:"images"`
	Settings        map[string]string `json:"settings"`
	Secrets         map[string]string `json:"secrets"`
	AdminImport     *AdminImport      `json:"admin_import"`
	SetupDone       bool              `json:"setup_done"`
	Installing      bool              `json:"installing,omitempty"`
	Restoring       string            `json:"restoring,omitempty"`
	Stopped         bool              `json:"stopped"`
	Rendered        map[string]string `json:"rendered"`
	EnvKeys         []string          `json:"env_keys,omitempty"`
	Mounted         map[string]string `json:"mounted"`
	LeftInRoot      map[string]string `json:"left_in_root,omitempty"`
	MovedSites      []string          `json:"moved_sites,omitempty"`
	Ejected         *Ejected          `json:"ejected"`
	MovedTo         string            `json:"moved_to,omitempty"`
	BackupDir       string            `json:"backup_dir,omitempty"`
	KeepBackups     int               `json:"keep_backups,omitempty"`
	BackupSkip      []string          `json:"backup_skip,omitempty"`
	NotifyURL       string            `json:"notify_url,omitempty"`
	MoveNotice      string            `json:"move_notice,omitempty"`
	MovedFrom       *MovedFrom        `json:"moved_from,omitempty"`
	UndoneVolume    string            `json:"undone_volume,omitempty"`
	MigrateBackup   string            `json:"migrate_backup,omitempty"`
	Restored        *Restored         `json:"restored,omitempty"`
	BootService     string            `json:"boot_service,omitempty"`
	TimersNeeded    map[string]Timers `json:"timers_needed,omitempty"`
	ExtraHosts      []string          `json:"extra_hosts,omitempty"`
	Voice           []VoiceServer     `json:"voice,omitempty"`
	VoiceEdge       *VoiceEdge        `json:"voice_edge,omitempty"`
	Firewall        []OpenedPort      `json:"firewall,omitempty"`
	ProxiedBy       string            `json:"proxied_by,omitempty"`
	ForcedFolder    string            `json:"forced_folder,omitempty"`
	Interrupted     *Interrupted      `json:"interrupted,omitempty"`
	HandRun         *HandRun          `json:"hand_run,omitempty"`
	InstalledAt     time.Time         `json:"installed_at"`
	UpdatedAt       time.Time         `json:"updated_at"`

	Unknown    []string `json:"-"`
	Repaired   []string `json:"-"`
	rootLayout bool
}

const KindVoice = "voice"

type MovedFrom struct {
	Dir         string       `json:"dir"`
	At          time.Time    `json:"at"`
	AutoUpgrade bool         `json:"auto_upgrade,omitempty"`
	Firewall    []OpenedPort `json:"firewall,omitempty"`
	Backup      string       `json:"backup,omitempty"`
	Then        string       `json:"then,omitempty"`
}

const ThenCompose = "compose"

type Timers struct {
	Names  []string          `json:"names"`
	Runs   map[string]string `json:"runs,omitempty"`
	Config string            `json:"config"`
}

const (
	TimersUpgrade = "upgrade"
	TimersBackup  = "backup"
)

type HandRun struct {
	At        time.Time     `json:"at"`
	Files     []HandRunFile `json:"files"`
	EnvSHA256 string        `json:"env_sha256"`
	Shared    *SharedRoot   `json:"shared,omitempty"`
}

type HandRunFile struct {
	Name   string `json:"name"`
	SHA256 string `json:"sha256"`
	As     string `json:"as,omitempty"`
}

func (m *MovedFrom) HandsOver() bool { return m != nil && m.Then == ThenCompose }

func (s *State) Detached() bool { return s != nil && s.Ejected != nil && s.IsContainer() }

type Restored struct {
	From   string `json:"from"`
	Safety string `json:"safety,omitempty"`
}

const (
	BootServiceOn    = "on"
	BootServiceOff   = "off"
	RuntimeCompose   = "compose"
	RuntimeNative    = "native"
	RuntimeContainer = "container"
	LayoutFHS        = "fhs"
)

func (s *State) IsNative() bool { return s != nil && s.Runtime == RuntimeNative }

func (s *State) IsContainer() bool { return s != nil && s.Runtime == RuntimeContainer }

func (s *State) RunsFluxerd() bool { return s.IsNative() || s.IsContainer() }

type VoiceServer struct {
	ID        string    `json:"id"`
	Engine    string    `json:"engine,omitempty"`
	Region    string    `json:"region"`
	Endpoint  string    `json:"endpoint"`
	Hostname  string    `json:"hostname,omitempty"`
	MediaHost string    `json:"media_host,omitempty"`
	Key       string    `json:"key"`
	Secret    string    `json:"secret"`
	TCPPort   int       `json:"tcp_port"`
	UDPPort   int       `json:"udp_port"`
	HTTPPort  int       `json:"http_port,omitempty"`
	HTTPBind  string    `json:"http_bind,omitempty"`
	AdminPort int       `json:"admin_port,omitempty"`
	Metrics   string    `json:"metrics_token,omitempty"`
	Events    string    `json:"events_url,omitempty"`
	NodeIP    string    `json:"node_ip,omitempty"`
	NodeIPv6  string    `json:"node_ipv6,omitempty"`
	IPPinned  bool      `json:"pinned_node_ip,omitempty"`
	BindIP    string    `json:"bind_ip,omitempty"`
	Image     string    `json:"image"`
	Pinned    bool      `json:"pinned_image,omitempty"`
	Memory    string    `json:"memory"`
	SoftLimit int       `json:"soft_limit,omitempty"`
	Opened    []string  `json:"opened,omitempty"`
	Project   string    `json:"project"`
	Network   string    `json:"network"`
	Webhook   string    `json:"webhook"`
	Instance  string    `json:"instance,omitempty"`
	NodeURL   string    `json:"node_url,omitempty"`
	Edge      string    `json:"edge,omitempty"`
	Joined    bool      `json:"joined,omitempty"`
	Drained   bool      `json:"drained,omitempty"`
	Turn      string    `json:"turn_servers,omitempty"`
	CreatedAt time.Time `json:"created_at"`

	DirectTurnURLs   string `json:"direct_turn_urls,omitempty"`
	DirectStunURLs   string `json:"direct_stun_urls,omitempty"`
	DirectTurnSecret string `json:"direct_turn_secret,omitempty"`
}

type VoiceEdge struct {
	Email    string   `json:"email,omitempty"`
	Opened   []string `json:"opened,omitempty"`
	Instance string   `json:"instance,omitempty"`
	IPv6     bool     `json:"ipv6,omitempty"`
}

type OpenedPort struct {
	Firewall string `json:"firewall"`
	Number   int    `json:"number"`
	Proto    string `json:"proto"`
	Source   string `json:"source,omitempty"`
}

type Interrupted struct {
	Op          string    `json:"op"`
	At          time.Time `json:"at"`
	LeftStopped bool      `json:"left_stopped,omitempty"`
}

func (s *State) IsVoice() bool { return s != nil && s.Kind == KindVoice }

func (s *State) HasFluxerVoice() bool {
	return s != nil && slices.ContainsFunc(s.Voice, func(v VoiceServer) bool { return v.FluxerVoice() })
}

type VoicePort struct {
	Number int
	Proto  string
	Server string
}

func (v VoiceServer) FluxerVoice() bool { return v.Engine == voice.EngineFluxerVoice }

func (v VoiceServer) Child() string {
	if v.FluxerVoice() {
		return voice.FluxerVoiceChild(v.ID)
	}
	return voice.NativeChild(v.ID)
}

func (v VoiceServer) Service() string {
	if v.FluxerVoice() {
		return voice.EngineFluxerVoice
	}
	return "livekit"
}

func (v VoiceServer) SecretSource(dir string) string {
	if v.FluxerVoice() {
		return filepath.Join(voice.ServerDir(dir, v.ID), voice.FluxerVoiceSecretFile)
	}
	return "FLUXER_VOICE_API_SECRET in " + filepath.Join(voice.ServerDir(dir, v.ID), voice.EnvFile)
}

func (v VoiceServer) MediaPorts() []VoicePort {
	if v.FluxerVoice() {
		return []VoicePort{{v.UDPPort, "udp", v.ID}}
	}
	return []VoicePort{{v.TCPPort, "tcp", v.ID}, {v.UDPPort, "udp", v.ID}}
}

func (v VoiceServer) Ports() []VoicePort {
	out := v.MediaPorts()
	if v.HTTPPort > 0 {
		out = append(out, VoicePort{v.HTTPPort, "tcp", v.ID})
	}
	if v.AdminPort > 0 {
		out = append(out, VoicePort{v.AdminPort, "tcp", v.ID})
	}
	return out
}

func LocalVoicePorts(servers []VoiceServer) []int {
	var taken []int
	for _, s := range servers {
		for _, p := range []int{s.HTTPPort, s.AdminPort} {
			if p > 0 {
				taken = append(taken, p)
			}
		}
	}
	return taken
}

func RecordedVoicePorts() []VoicePort {
	var out []VoicePort
	for _, dir := range ReadRecord(OwnScope()).Instances {
		inst, err := Find(dir)
		if err != nil || inst.State == nil {
			continue
		}
		for _, v := range inst.State.Voice {
			out = append(out, v.Ports()...)
		}
	}
	return out
}

func (s *State) VoiceServer(id string) *VoiceServer {
	for i := range s.Voice {
		if s.Voice[i].ID == id {
			return &s.Voice[i]
		}
	}
	return nil
}

func (s *State) RemoveVoiceServer(id string) {
	s.Voice = slices.DeleteFunc(s.Voice, func(v VoiceServer) bool { return v.ID == id })
}

type EngineRef struct {
	Kind string `json:"kind"`
	Host string `json:"host"`
	ID   string `json:"id"`
}

func (r EngineRef) Rootless() bool { return strings.Contains(r.Host, "/run/user/") }

type Upgrade struct {
	From       string    `json:"from"`
	To         string    `json:"to"`
	Phase      string    `json:"phase"`
	Backup     string    `json:"backup,omitempty"`
	BackFailed bool      `json:"back_failed,omitempty"`
	NoWayBack  bool      `json:"no_way_back,omitempty"`
	Sites      []string  `json:"sites,omitempty"`
	StartedAt  time.Time `json:"started_at"`
}

type Pending struct {
	Settings  map[string]string `json:"settings"`
	Images    *Images           `json:"images"`
	Keys      []string          `json:"keys"`
	StartedAt time.Time         `json:"started_at"`
}

type Images struct {
	Release string            `json:"release"`
	Refs    map[string]string `json:"refs"`
}

type AdminImport struct {
	Values map[string]string `json:"values"`
	SentAt string            `json:"sent_at"`
}

type Ejected struct {
	At     time.Time `json:"at"`
	Rexctl string    `json:"rexctl"`
}

type SettingError struct {
	Path    string
	Key     string
	Problem string
	Remedy  string
}

func (e *SettingError) Error() string {
	return fmt.Sprintf("instance: %s: setting %s: %s", e.Path, e.Key, e.Problem)
}

func (e *SettingError) Fix() string {
	if e.Remedy != "" {
		return e.Remedy
	}
	return "Run rexctl config set " + e.Key + " <value>, or rexctl config unset " + e.Key + " to go back to the default."
}

func loadState(path string, repairing []string) (*State, error) {
	data, err := os.ReadFile(path)
	if err != nil {
		return nil, err
	}
	dir := filepath.Dir(filepath.Dir(path))
	return parseStateRepairing(data, dir, repairing)
}

func ParseState(data []byte, dir string) (*State, error) {
	return parseStateRepairing(data, dir, nil)
}

func parseStateRepairing(data []byte, dir string, repairing []string) (*State, error) {
	var head struct {
		Schema  int    `json:"schema"`
		Project string `json:"project"`
	}
	if err := json.Unmarshal(data, &head); err != nil {
		return nil, fmt.Errorf("instance: reading state in %s: %w", dir, err)
	}
	if head.Schema > StateSchema {
		return nil, ErrNewerState
	}
	if head.Project == "" {
		return nil, fmt.Errorf("instance: the state in %s has no project", dir)
	}
	if !projectName.MatchString(head.Project) {
		return nil, fmt.Errorf("instance: the state in %s has the project name %q: %w", dir, head.Project, errBadProject)
	}
	s, err := parseState(data, dir, repairing)
	if err != nil {
		return nil, err
	}
	for _, v := range s.Voice {
		if !voice.SafeDirName(v.ID) {
			return nil, fmt.Errorf("instance: the state in %s has a voice server with the ID %q, which isn't a folder name", dir, v.ID)
		}
	}
	s.rootLayout = head.Schema < generatedSchema
	s.normalize()
	return s, nil
}

var stateFields = func() map[string]bool {
	out := map[string]bool{}
	t := reflect.TypeFor[State]()
	for i := range t.NumField() {
		name, _, _ := strings.Cut(t.Field(i).Tag.Get("json"), ",")
		if name != "" && name != "-" {
			out[name] = true
		}
	}
	return out
}()

func parseState(data []byte, dir string, repairing []string) (*State, error) {
	var raw map[string]json.RawMessage
	if err := json.Unmarshal(data, &raw); err != nil {
		return nil, fmt.Errorf("instance: reading state in %s: %w", dir, err)
	}
	var unknown []string
	for k := range raw {
		if !stateFields[k] {
			unknown = append(unknown, k)
		}
	}
	values, more, repaired, err := checkSettings(raw["settings"], dir, repairing)
	if err != nil {
		return nil, err
	}
	unknown = append(unknown, more...)
	delete(raw, "settings")
	rest, err := json.Marshal(raw)
	if err != nil {
		return nil, err
	}
	var s State
	if err := json.Unmarshal(rest, &s); err != nil {
		return nil, fmt.Errorf("instance: reading state in %s: %w", dir, err)
	}
	s.Settings = values
	s.Repaired = repaired
	slices.Sort(unknown)
	s.Unknown = unknown
	return &s, nil
}

func checkSettings(data json.RawMessage, dir string, repairing []string) (map[string]string, []string, []string, error) {
	out := map[string]string{}
	if len(data) == 0 || string(data) == "null" {
		return out, nil, nil, nil
	}
	var raw map[string]json.RawMessage
	if err := json.Unmarshal(data, &raw); err != nil {
		return nil, nil, nil, fmt.Errorf("instance: reading settings in %s: %w", dir, err)
	}
	keys := map[string]settings.Key{}
	for _, k := range settings.Named() {
		keys[k.Name] = k
	}
	path := filepath.Join(dir, StateDirName, StateFileName)
	var unknown []string
	for name, value := range raw {
		_, isNamed := keys[name]
		var v string
		if err := json.Unmarshal(value, &v); err != nil {
			if isNamed {
				return nil, nil, nil, &SettingError{Path: path, Key: name, Problem: "the value is not text"}
			}
			unknown = append(unknown, name)
			continue
		}
		if !isNamed && !isRaw(name) {
			unknown = append(unknown, name)
		}
		out[name] = v
	}
	repaired, err := settings.SplitListenAddress(out, repairing)
	var conflict *settings.ListenConflict
	if errors.As(err, &conflict) {
		return nil, nil, nil, &SettingError{Path: path, Key: settings.EdgeListen, Problem: conflict.Error(), Remedy: conflict.Fix()}
	}
	for _, name := range slices.Sorted(maps.Keys(out)) {
		k, isNamed := keys[name]
		if !isNamed || k.Validate == nil || slices.Contains(repairing, name) {
			continue
		}
		if err := k.Validate(out[name]); err != nil {
			return nil, nil, nil, &SettingError{Path: path, Key: name, Problem: err.Error()}
		}
	}
	return out, unknown, repaired, nil
}

func isRaw(name string) bool {
	return name != "" && strings.ToUpper(name) == name && !strings.ContainsAny(name, ".- ")
}

func (s *State) InstallUnfinished() bool { return s.Installing }

func (s *State) normalize() {
	s.Schema = StateSchema
	if s.rootLayout {
		s.Schema = generatedSchema - 1
	}
	if s.Runtime == "" {
		s.Runtime = RuntimeCompose
	}
	if s.Settings == nil {
		s.Settings = map[string]string{}
	}
	if s.Secrets == nil {
		s.Secrets = map[string]string{}
	}
	if s.Images.Refs == nil {
		s.Images.Refs = map[string]string{}
	}
	if s.Rendered == nil {
		s.Rendered = map[string]string{}
	}
	if s.Mounted == nil {
		s.Mounted = map[string]string{}
	}
}

func (s *State) Save(path string) error {
	c := *s
	c.normalize()
	data, err := json.MarshalIndent(&c, "", "  ")
	if err != nil {
		return err
	}
	if err := writePrivate(path, append(data, '\n')); err != nil {
		return err
	}
	s.Schema = c.Schema
	return nil
}

func writePrivate(path string, data []byte) error {
	deadline := time.Now().Add(2 * time.Second)
	for {
		err := envfile.WriteFileAtomic(path, data, true)
		if err == nil || !sharingViolation(err) || time.Now().After(deadline) {
			return err
		}
		time.Sleep(50 * time.Millisecond)
	}
}

func sharingViolation(err error) bool {
	if runtime.GOOS != "windows" {
		return false
	}
	var errno syscall.Errno
	if !errors.As(err, &errno) {
		return false
	}
	const accessDenied, sharingViolation, lockViolation = 5, 32, 33
	return errno == accessDenied || errno == sharingViolation || errno == lockViolation
}
