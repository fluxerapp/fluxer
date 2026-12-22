// SPDX-License-Identifier: AGPL-3.0-or-later

package checks

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"runtime"
	"slices"
	"strings"
	"time"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/host"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/native"
)

func init() {
	Register(Check{ID: "timer-folder", Phases: Installed, Run: runTimerFolder, Fix: fixTimerFolder, SafeFix: true})
}

const AutoUpgradeLog = "auto-upgrade.log"

func BootUnitName(inst *instance.Instance) string {
	if inst.State.IsNative() {
		return native.New(inst).Unit()
	}
	return inst.Project() + ".service"
}

func AutoUpgradeFor(inst *instance.Instance, e *engine.Engine) (host.AutoUpgrade, error) {
	bin, err := host.RunningBinary()
	if err != nil {
		return host.AutoUpgrade{}, err
	}
	dir, err := filepath.Abs(inst.Dir)
	if err != nil {
		return host.AutoUpgrade{}, err
	}
	a := host.AutoUpgrade{
		Scheduler: host.UpgradeScheduler(),
		Project:   inst.Project(),
		Unit:      BootUnitName(inst),
		Domain:    inst.Domain(),
		Dir:       dir,
		Binary:    bin,
		Rootless:  runtime.GOOS == "linux" && os.Geteuid() != 0,
		Log:       filepath.Join(dir, instance.StateDirName, AutoUpgradeLog),
	}
	if e != nil {
		a.Podman, a.Rootless = e.Kind == engine.Podman, e.Rootless
	}
	return a, nil
}

func ScheduleIn(dir, project string, rootless, podman bool) (host.ScheduledBackup, error) {
	bin, err := host.RunningBinary()
	if err != nil {
		return host.ScheduledBackup{}, err
	}
	abs, err := filepath.Abs(dir)
	if err != nil {
		return host.ScheduledBackup{}, err
	}
	return host.ScheduledBackup{
		Scheduler: host.UpgradeScheduler(),
		Project:   project,
		Dir:       abs,
		Binary:    bin,
		For:       project,
		Podman:    podman,
		Rootless:  rootless,
	}, nil
}

func ScheduledBackupFor(inst *instance.Instance, nativeHost bool) (host.ScheduledBackup, error) {
	rootless, podman := false, false
	if !nativeHost {
		eng := inst.State.Engine
		podman = eng.Kind == string(engine.Podman)
		rootless = runtime.GOOS == "linux" && os.Geteuid() != 0
		if eng.Host != "" {
			rootless = strings.Contains(eng.Host, "/run/user/")
		}
	}
	return ScheduleIn(inst.Dir, inst.Project(), rootless, podman)
}

func LeftFolder(dir string) bool {
	inst, err := instance.Find(dir)
	if err != nil {
		return errors.Is(err, instance.ErrNotFound)
	}
	return inst.State == nil || inst.State.MovedTo != ""
}

type wrongTimer struct {
	what string
	dir  string
	step host.Step
}

func unitsFixable(rootless bool) bool {
	return rootless || !host.SystemUnitsReadOnly()
}

func (e *Env) timerEngine() (*engine.Engine, bool) {
	if e.Native && !e.Container {
		return nil, true
	}
	if e.Native {
		return e.NetworkEngine, e.NetworkEngine != nil
	}
	return e.Engine, e.Engine != nil
}

func (e *Env) timers(ctx context.Context) (wrong []wrongTimer, right []string) {
	st := e.state()
	if st == nil || st.Ejected != nil || st.MovedTo != "" || host.UpgradeScheduler() == "" {
		return nil, nil
	}
	eng, ok := e.timerEngine()
	if !ok {
		return nil, nil
	}
	if a, err := AutoUpgradeFor(e.Instance, eng); err == nil {
		w, r := upgradeTimers(ctx, a)
		wrong = append(wrong, w...)
		right = append(right, r...)
	}
	if b, err := ScheduledBackupFor(e.Instance, e.Native && !e.Container); err == nil {
		w, r := backupTimers(ctx, b)
		wrong = append(wrong, w...)
		right = append(right, r...)
	}
	return wrong, right
}

func upgradeTimers(ctx context.Context, a host.AutoUpgrade) (wrong []wrongTimer, right []string) {
	const what = "automatic upgrades"
	now := time.Now()
	own, _ := host.CheckAutoUpgrade(ctx, a, now)
	ownRight := own.On && own.OtherDir == ""
	for _, cand := range a.Scopes() {
		s, err := host.CheckAutoUpgrade(ctx, cand, now)
		switch {
		case err != nil || !s.On:
			continue
		case s.OtherDir == "":
			right = append(right, what)
			continue
		case !LeftFolder(s.OtherDir) || !unitsFixable(cand.Rootless) || !unitsFixable(a.Rootless):
			continue
		}
		was := cand
		was.Dir = s.OtherDir
		want := a
		want.Day, want.At = was.Requested(s.Day, s.At)
		want.FullBackup = s.FullBackup
		same := cand.SameFiles(a)
		wrong = append(wrong, wrongTimer{what: what, dir: s.OtherDir, step: host.Step{
			Do:      "Points the timer for automatic upgrades at " + a.Dir + ".",
			Command: "rexctl auto-upgrade on",
			Run: func(ctx context.Context) error {
				if !same && ownRight {
					_, err := host.RemoveAutoUpgrade(ctx, cand)
					return err
				}
				if err := host.InstallAutoUpgrade(ctx, want); err != nil || same {
					return err
				}
				_, err := host.RemoveAutoUpgrade(ctx, cand)
				return err
			},
		}})
	}
	return wrong, right
}

func backupTimers(ctx context.Context, b host.ScheduledBackup) (wrong []wrongTimer, right []string) {
	const what = "scheduled backups"
	ownRight := b.Current() != host.ScheduleOff && b.OtherDir() == ""
	for _, cand := range b.Scopes() {
		every := cand.Current()
		other := cand.OtherDir()
		switch {
		case every == host.ScheduleOff:
			continue
		case other == "":
			right = append(right, what)
			continue
		case !LeftFolder(other) || !unitsFixable(cand.Rootless) || !unitsFixable(b.Rootless):
			continue
		}
		same := cand.SameFiles(b)
		wrong = append(wrong, wrongTimer{what: what, dir: other, step: host.Step{
			Do:      "Points the timer for scheduled backups at " + b.Dir + ".",
			Command: "rexctl backup schedule " + every,
			Run: func(ctx context.Context) error {
				if !same && ownRight {
					_, err := cand.Remove(ctx)
					return err
				}
				if err := b.Set(ctx, every); err != nil || same {
					return err
				}
				_, err := cand.Remove(ctx)
				return err
			},
		}})
	}
	return wrong, right
}

func runTimerFolder(ctx context.Context, e *Env) Result {
	wrong, right := e.timers(ctx)
	if len(wrong) == 0 {
		if len(right) == 0 {
			return skip("")
		}
		right = slices.Compact(right)
		if len(right) == 1 {
			return pass("The timer for " + right[0] + " runs rexctl for this folder.")
		}
		return pass("The timers for " + strings.Join(right, " and ") + " run rexctl for this folder.")
	}
	var what, dirs []string
	for _, w := range wrong {
		if !slices.Contains(what, w.what) {
			what = append(what, w.what)
		}
		if !slices.Contains(dirs, w.dir) {
			dirs = append(dirs, w.dir)
		}
	}
	if len(wrong) == 1 {
		return fixable(warn("The timer for "+what[0]+" runs rexctl for "+dirs[0]+", where Fluxer no longer runs.", "Run rexctl doctor --fix to make it run for this folder."))
	}
	return fixable(warn("The timers for "+strings.Join(what, " and ")+" run rexctl for "+strings.Join(dirs, " and ")+", where Fluxer no longer runs.", "Run rexctl doctor --fix to make them run for this folder."))
}

func fixTimerFolder(ctx context.Context, e *Env) error {
	wrong, _ := e.timers(ctx)
	steps := make([]host.Step, 0, len(wrong))
	for _, w := range wrong {
		steps = append(steps, w.step)
	}
	return e.run(ctx, steps...)
}
