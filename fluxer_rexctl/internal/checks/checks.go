// SPDX-License-Identifier: AGPL-3.0-or-later

package checks

import (
	"context"
	"maps"
	"slices"
	"sort"
	"strings"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/adminapi"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/host"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/native"
)

type Status string

const (
	Pass Status = "pass"
	Warn Status = "warn"
	Fail Status = "fail"
	Skip Status = "skip"
)

type Phase int

const (
	Preinstall Phase = 1 << iota
	Installed
	Voice
)

type Result struct {
	ID      string   `json:"id"`
	Status  Status   `json:"status"`
	Message string   `json:"message"`
	Fix     string   `json:"fix,omitempty"`
	Fixable bool     `json:"fixable"`
	Fixed   bool     `json:"fixed"`
	Plan    *Plan    `json:"plan,omitempty"`
	Manual  string   `json:"-"`
	Details []string `json:"-"`
}

type Env struct {
	Dir       string
	Domain    string
	Instance  *instance.Instance
	Engine    *engine.Engine
	Project   *engine.Project
	Host      *host.Info
	Behind    bool
	Migrating bool
	Native    bool
	Name      string
	Container bool
	Stack     *native.Stack
	Bind      string
	Admin     *adminapi.Client
	Settings  map[string]string
	Prefer    engine.Kind
	Downloads []string

	ForceDataFolder bool
	NetworkEngine   *engine.Engine

	Start         func(ctx context.Context) error
	Restart       func(ctx context.Context, parts []string) error
	Parts         func(services []string) []string
	ApplySettings func(ctx context.Context, changes map[string]*string) error
	Resolve       func(ctx context.Context) error
	OldAuthority  func(ctx context.Context) (was, now string, err error)
	RefreshVoice  func(ctx context.Context, moved []string)

	phase         Phase
	prepared      bool
	engineErr     error
	loadErr       error
	env           map[string]string
	staged        map[string]*string
	stagedSecrets map[string]string
	stagedAdmin   map[string]string
	importEnv     bool
	stagedBy      []string
	keptEdits     [][2]string
	dryRun        bool
	steps         []host.Step
	stageSteps    map[string]int
	publicIP      string
	publicErr     error
	publicDone    bool
	planned       *engine.Roots
	ps            []engine.Container
	psErr         error
	psDone        bool
	pub           map[host.Port]string
	pubErr        error
	pubDone       bool
	ownAddr       string
	ownAddrDone   bool
}

type Check struct {
	ID      string
	Phases  Phase
	Run     func(ctx context.Context, env *Env) Result
	Fix     func(ctx context.Context, env *Env) error
	SafeFix bool
}

var order = []string{
	"engine",
	"service-account",
	"fluxer-config",
	"fluxer-namespaces",
	"fluxer-stopped",
	"postgres-version",
	"podman-subids",
	"podman-setup",
	"podman-api",
	"windows-linux-containers",
	"memory",
	"disk",
	"data-folder",
	"container-network",
	"clock",
	"ports",
	"low-ports",
	"dns",
	"admin-dns",
	"media-dns",
	"env-file",
	"stack-files",
	"stack-edits",
	"image",
	"pending-change",
	"upgrade-unfinished",
	"restore-unfinished",
	"move-download",
	"boot-unit",
	"host-timers",
	"timer-folder",
	"origin",
	"vapid",
	"attachment-signatures",
	"services",
	"stale-containers",
	"edge-caddyfile",
	"health",
	"certificate",
	"local-certificate",
	"old-authority",
	"discovery",
	"app-proxy-discovery",
	"media-proxy-spool",
	"postgres-password",
	"postgres-scram",
	"livekit-ip",
	"voice-servers",
	"voice-endpoints",
	"voice-ports",
	"voice-node-ip",
	"voice-tls",
	"voice-registration",
	"voice-webhook",
	"voice-reach",
	"voice-keys",
	"voice-health",
	"voice-fluxer-only",
	"client-ip",
	"sso-provider",
	"connection-providers",
	"push-relay",
	"uploads-read-only",
	"backup-age",
}

var registry = map[string]Check{}

func Register(c Check) {
	if _, dup := registry[c.ID]; dup {
		panic("checks: duplicate id " + c.ID)
	}
	registry[c.ID] = c
}

func rank(id string) int {
	for i, o := range order {
		if o == id {
			return i
		}
	}
	return len(order)
}

func all() []Check {
	out := make([]Check, 0, len(registry))
	for _, c := range registry {
		out = append(out, c)
	}
	sort.Slice(out, func(i, j int) bool {
		ri, rj := rank(out[i].ID), rank(out[j].ID)
		if ri != rj {
			return ri < rj
		}
		return out[i].ID < out[j].ID
	})
	return out
}

func byRuntime[T any](compose, native func(context.Context, *Env) T) func(context.Context, *Env) T {
	return func(ctx context.Context, e *Env) T {
		if e.Native {
			return native(ctx, e)
		}
		return compose(ctx, e)
	}
}

func skipRun(context.Context, *Env) Result { return skip("") }

func composeOnly(run func(context.Context, *Env) Result) func(context.Context, *Env) Result {
	return byRuntime(run, skipRun)
}

func nativeOnly(run func(context.Context, *Env) Result) func(context.Context, *Env) Result {
	return byRuntime(skipRun, run)
}

func Get(id string) (Check, bool) {
	c, ok := registry[id]
	return c, ok
}

func Run(ctx context.Context, env *Env, phase Phase) []Result {
	env.phase = phase
	env.prepare(ctx)
	env.reset()
	out := []Result{}
	for _, c := range all() {
		if c.Phases&phase == 0 || env.Container && slices.Contains(hostOnly, c.ID) && !(c.ID == "ports" && !env.containerUp(ctx)) {
			continue
		}
		out = append(out, runOne(ctx, env, c))
	}
	return out
}

func (e *Env) containerUp(ctx context.Context) bool {
	if e.Stack == nil {
		return true
	}
	switch e.Stack.ActiveState(ctx) {
	case "inactive", "failed":
		return false
	}
	return true
}

var hostOnly = []string{"engine", "stack-files", "fluxer-config", "postgres-version", "fluxer-namespaces", "fluxer-stopped", "service-account", "boot-unit", "objects-filesystem", "media-proxy-spool", "ports"}

func runOne(ctx context.Context, env *Env, c Check) Result {
	if env.phase == 0 {
		env.phase = c.Phases
	}
	env.prepare(ctx)
	r := c.Run(ctx, env)
	r.ID = c.ID
	if env.phase&(Installed|Voice) == 0 {
		r.Fix = strings.Replace(r.Fix, "then run rexctl doctor.", "then run rexctl install.", 1)
	}
	r.Fixable = r.Fixable && c.Fix != nil && (r.Status == Warn || r.Status == Fail)
	return r
}

func Recheck(ctx context.Context, env *Env, c Check) Result {
	env.reset()
	return runOne(ctx, env, c)
}

func RunIn(ctx context.Context, env *Env, phase Phase, c Check) Result {
	env.phase = phase
	return runOne(ctx, env, c)
}

func ApplyFix(ctx context.Context, env *Env, id string) (Result, error) {
	c, ok := registry[id]
	if !ok || c.Fix == nil {
		return Result{}, errNoFix
	}
	before := env.stagedCount()
	if err := c.Fix(ctx, env); err != nil {
		return Result{}, err
	}
	if env.stagedCount() != before {
		env.stagedBy = append(env.stagedBy, id)
	}
	env.reset()
	r := runOne(ctx, env, c)
	r.Fixable = true
	r.Fixed = r.Status == Pass || r.Status == Skip
	return r, nil
}

type Plan struct {
	Asks     bool        `json:"asks"`
	Settings bool        `json:"settings"`
	Steps    []host.Step `json:"steps"`
	Error    string      `json:"error,omitempty"`
}

func PlanFix(ctx context.Context, env *Env, id string) (Plan, error) {
	c, ok := registry[id]
	if !ok || c.Fix == nil {
		return Plan{}, errNoFix
	}
	staged, secrets, admin := maps.Clone(env.staged), maps.Clone(env.stagedSecrets), maps.Clone(env.stagedAdmin)
	importEnv, kept := env.importEnv, slices.Clone(env.keptEdits)
	defer func() {
		env.staged, env.stagedSecrets, env.stagedAdmin = staged, secrets, admin
		env.importEnv, env.keptEdits = importEnv, kept
		env.dryRun = false
		env.env = nil
		env.steps, env.stageSteps = nil, nil
	}()
	env.dryRun = true
	err := c.Fix(ctx, env)
	steps := env.steps
	if steps == nil {
		steps = []host.Step{}
	}
	return Plan{Asks: !c.SafeFix, Settings: len(env.stageSteps) > 0, Steps: steps}, err
}

func Failed(results []Result) bool {
	for _, r := range results {
		if r.Status == Fail {
			return true
		}
	}
	return false
}

func AllGood(results []Result) bool {
	for _, r := range results {
		if r.Status == Fail || r.Status == Warn {
			return false
		}
	}
	return true
}
