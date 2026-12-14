// SPDX-License-Identifier: AGPL-3.0-or-later

package cmd

import (
	"context"
	"errors"
	"fmt"
	"os"
	"os/user"
	"runtime"
	"slices"
	"strconv"
	"strings"

	"github.com/spf13/cobra"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/backup"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/checks"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/deploy"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/host"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	rt "github.com/fluxerapp/fluxer/fluxer_rexctl/internal/runtime"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

func newBackupScheduleCmd(app *App) *cobra.Command {
	var skip []string
	c := &cobra.Command{
		Use:   "schedule [daily|weekly|off]",
		Short: "Show or change when rexctl backs up your instance by itself",
		Long:  "Show or change when rexctl backs up your instance by itself. With daily it backs up every night at about 03:00, with weekly every Sunday at about 03:00, and off stops it. Each run works like rexctl backup. Pass --skip to leave parts out of every scheduled backup, such as uploads. rexctl keeps as many as rexctl backup keep says.",
		Example: "rexctl backup schedule\n" +
			"rexctl backup schedule daily\n" +
			"rexctl backup schedule daily --skip uploads\n" +
			"rexctl backup schedule off",
		Args: maxArgs(1),
		RunE: func(c *cobra.Command, args []string) error {
			if len(args) == 0 {
				return runBackupScheduleShow(c.Context(), app)
			}
			return runBackupSchedule(c.Context(), app, args[0], skip)
		},
	}
	c.Flags().StringArrayVar(&skip, "skip", nil, "leave a part out of every scheduled backup: database, uploads, search, valkey, nats or certificates. Repeat it or pass a list with commas")
	app.jsonFlag(c)
	return c
}

func backupScheduleFor(r rt.Runtime, inst *instance.Instance) (host.ScheduledBackup, error) {
	return checks.ScheduledBackupFor(inst, r.Kind() == rt.Native)
}

func hostSchedule(r rt.Runtime, inst *instance.Instance) string {
	s, err := backupScheduleFor(r, inst)
	if err != nil {
		return host.ScheduleOff
	}
	return s.Current()
}

func backupScheduleOf(r rt.Runtime, inst *instance.Instance) string {
	every := hostSchedule(r, inst)
	if r.Kind() == rt.Compose {
		return every
	}
	inside := fluxerdSchedule(inst)
	switch {
	case inside == host.ScheduleOff:
		return every
	case every == host.ScheduleOff:
		return inside + inFluxerd
	}
	return every + ", and " + inside + inFluxerd
}

func twoSchedules(r rt.Runtime, inst *instance.Instance, changes map[string]*string) error {
	v, ok := changes[fluxerdScheduleVar]
	if !ok || v == nil || r.Kind() == rt.Compose {
		return nil
	}
	switch strings.ToLower(strings.TrimSpace(*v)) {
	case host.ScheduleDaily, host.ScheduleWeekly:
	default:
		return nil
	}
	every := hostSchedule(r, inst)
	if every == host.ScheduleOff {
		return nil
	}
	return ui.Refused("rexctl already backs up this instance "+every+", so Fluxer's own schedule would back it up twice.", "Run rexctl backup schedule off first, or leave "+fluxerdScheduleVar+" off.")
}

const (
	fluxerdScheduleVar = "FLUXER_BACKUP_SCHEDULE"
	fluxerdKeepVar     = "FLUXER_BACKUP_KEEP"
	fluxerdHourVar     = "FLUXER_BACKUP_HOUR"
	fluxerdSkipVar     = "FLUXER_BACKUP_SKIP"
	inFluxerd          = ", inside Fluxer"
)

func fluxerdSchedule(inst *instance.Instance) string {
	switch v := strings.ToLower(strings.TrimSpace(inst.State.Settings[fluxerdScheduleVar])); v {
	case host.ScheduleDaily, host.ScheduleWeekly:
		return v
	}
	return host.ScheduleOff
}

func fluxerdSkip(inst *instance.Instance) []string {
	parts, _ := backup.ParseParts([]string{inst.State.Settings[fluxerdSkipVar]}, backup.FluxerdParts)
	return parts
}

func setFluxerdSchedule(ctx context.Context, app *App, inst *instance.Instance, r rt.Runtime, every string, skip []string) error {
	if every == host.ScheduleOff && inst.State.Settings[fluxerdScheduleVar] == "" {
		return nil
	}
	changes, err := fluxerdScheduleChanges(inst, every, skip)
	if err != nil {
		return err
	}
	_, err = applyDeployment(ctx, app, inst, r, changes, "Changing when Fluxer backs itself up")
	return err
}

func fluxerdScheduleChanges(inst *instance.Instance, every string, skip []string) (map[string]*string, error) {
	changes := map[string]*string{fluxerdScheduleVar: &every}
	if keep := inst.KeepBackups(); keep != instance.KeepAllBackups && every != host.ScheduleOff {
		n := fmt.Sprint(keep)
		changes[fluxerdKeepVar] = &n
	}
	if len(skip) == 0 {
		clearFluxerdSkip(inst, changes)
		return changes, nil
	}
	set, err := deploy.ReleaseSet(inst)
	if err != nil {
		return nil, err
	}
	if !slices.Contains(set.Vars, fluxerdSkipVar) {
		return nil, ui.Refused("Leaving parts out of Fluxer's own backups needs a newer Fluxer.", "Run rexctl upgrade first.")
	}
	list := strings.Join(skip, ",")
	changes[fluxerdSkipVar] = &list
	return changes, nil
}

func clearFluxerdSkip(inst *instance.Instance, changes map[string]*string) {
	if _, ok := inst.State.Settings[fluxerdSkipVar]; ok {
		changes[fluxerdSkipVar] = nil
	}
}

func runBackupScheduleShow(ctx context.Context, app *App) error {
	inst, err := app.Instance()
	if err != nil {
		return err
	}
	r, err := app.Runtime(ctx, inst)
	if err != nil {
		return err
	}
	every := backupScheduleOf(r, inst)
	skip := []string{}
	switch {
	case hostSchedule(r, inst) != host.ScheduleOff:
		skip = append(skip, inst.State.BackupSkip...)
	case r.Kind() != rt.Compose:
		skip = append(skip, fluxerdSkip(inst)...)
	}
	if app.Flags.JSON {
		return app.UI.JSON(map[string]any{"schedule": every, "skip": skip})
	}
	app.UI.Result(every)
	if every != host.ScheduleOff && len(skip) > 0 {
		app.UI.Info("Scheduled backups leave out %s.", ui.JoinAnd(backup.PartLabels(skip)))
	}
	return nil
}

var errTimersByHand = errors.New("backup schedule: the timers have to be added by hand")

func noBackupScheduler() error {
	return ui.Refused("rexctl can back up Fluxer by itself only on Linux with systemd or cron.", "Run rexctl backup from your own scheduler.")
}

func runBackupSchedule(ctx context.Context, app *App, arg string, skip []string) error {
	every := strings.ToLower(strings.TrimSpace(arg))
	if every != host.ScheduleDaily && every != host.ScheduleWeekly && every != host.ScheduleOff {
		return ui.Usage("Pass daily, weekly or off.")
	}
	if every == host.ScheduleOff && len(skip) > 0 {
		return ui.Usage("Pass --skip with daily or weekly.")
	}
	inst, err := app.Instance()
	if err != nil {
		return err
	}
	if runtime.GOOS != "linux" && rt.KindOf(inst) != rt.Container {
		return noBackupScheduler()
	}
	return app.Locked(ctx, inst, func() error {
		inside, err := setBackupSchedule(ctx, app, inst, every, skip)
		if errors.Is(err, errTimersByHand) {
			return nil
		}
		if err != nil {
			return err
		}
		if inside {
			if every == host.ScheduleOff {
				app.UI.OK("Fluxer no longer backs itself up.")
				return nil
			}
			app.UI.OK("Fluxer backs itself up %s.", fluxerdWords(inst, every))
			leftOut(app, fluxerdSkip(inst))
			app.UI.Info("Those backups stay in %s. rexctl backup list copies them to %s, and rexctl backup copy-to sends the newest one to another machine.", rt.DataPlace(inst), inst.BackupDir())
			return nil
		}
		if every == host.ScheduleOff {
			app.UI.OK("rexctl no longer backs up your instance by itself.")
			return nil
		}
		app.UI.OK("rexctl backs up your instance %s.", scheduleWords(every))
		leftOut(app, inst.State.BackupSkip)
		app.UI.Info("Backups go to %s, and %s Run rexctl backup keep to change that.", inst.BackupDir(), keptBackups(inst))
		return nil
	})
}

func leftOut(app *App, skip []string) {
	if len(skip) > 0 {
		app.UI.Info("Each of these backups leaves out %s. A restore of one keeps what the instance has for them.", ui.JoinAnd(backup.PartLabels(skip)))
	}
}

func fluxerdWords(inst *instance.Instance, every string) string {
	hour := 3
	if n, err := strconv.Atoi(strings.TrimSpace(inst.State.Settings[fluxerdHourVar])); err == nil && n >= 0 && n < 24 {
		hour = n
	}
	at := fmt.Sprintf("%02d:00 UTC", hour)
	if every == host.ScheduleDaily {
		return "every night at about " + at
	}
	return "once a week at about " + at
}

func scheduleWords(every string) string {
	if every == host.ScheduleDaily {
		return "every night at about 03:00"
	}
	return "every Sunday at about 03:00"
}

func setBackupSchedule(ctx context.Context, app *App, inst *instance.Instance, every string, skip []string) (bool, error) {
	r, err := app.Runtime(ctx, inst)
	if err != nil {
		return false, err
	}
	parts, err := skipParts(r, skip)
	if err != nil {
		return false, err
	}
	if r.Kind() == rt.Native && os.Geteuid() != 0 {
		return false, ui.Refused("A systemd install is managed as root.", "Run "+sudoRun(inst.Dir, scheduleArgs(every, parts)...)+".")
	}
	if r.Kind() == rt.Container && runtime.GOOS != "linux" {
		return true, setFluxerdSchedule(ctx, app, inst, r, every, parts)
	}
	s, err := backupScheduleFor(r, inst)
	if err != nil {
		return false, ui.Wrap(err, "rexctl can't find its own path to run from the schedule.", "Run rexctl from where it's installed, then try again.")
	}
	err = s.Set(ctx, every)
	switch {
	case errors.Is(err, host.ErrNoScheduler) && r.Kind() == rt.Container:
		return true, setFluxerdSchedule(ctx, app, inst, r, every, parts)
	case errors.Is(err, host.ErrNoScheduler):
		return false, noBackupScheduler()
	case errors.Is(err, host.ErrNotLingering):
		u, _ := user.Current()
		name := "your account"
		if u != nil {
			name = u.Username
		}
		app.UI.Warn("Scheduled backups run only while you're signed in to this machine.", "Ask an administrator to run sudo loginctl enable-linger "+name+" so they run after you sign out too.")
	case errors.Is(err, host.ErrReadOnlyUnits) && every != host.ScheduleOff:
		if err := saveBackupSkip(inst, parts); err != nil {
			return false, err
		}
		units, err := s.UnitFiles(every)
		if err == nil {
			err = timersByHand(app, inst, instance.TimersBackup, "scheduled backups", units)
		}
		if err != nil {
			return false, err
		}
		return false, errTimersByHand
	case err != nil:
		return false, schedulerError(err, "Couldn't change when rexctl backs up your instance.", strings.Join(append([]string{"rexctl"}, scheduleArgs(every, parts)...), " "), inst.Dir)
	}
	if err := saveBackupSkip(inst, parts); err != nil {
		return false, err
	}
	if _, ok := inst.State.TimersNeeded[instance.TimersBackup]; ok {
		delete(inst.State.TimersNeeded, instance.TimersBackup)
		if err := saveInstance(inst); err != nil {
			return false, err
		}
	}
	if every != host.ScheduleOff && fluxerdSchedule(inst) != host.ScheduleOff && r.Kind() != rt.Compose {
		off := host.ScheduleOff
		changes := map[string]*string{fluxerdScheduleVar: &off}
		clearFluxerdSkip(inst, changes)
		if _, err := applyDeployment(ctx, app, inst, r, changes, "Turning off Fluxer's own backup schedule"); err != nil {
			return false, err
		}
	}
	return false, nil
}

func saveBackupSkip(inst *instance.Instance, parts []string) error {
	if slices.Equal(inst.State.BackupSkip, parts) {
		return nil
	}
	inst.State.BackupSkip = parts
	return saveInstance(inst)
}

func scheduleArgs(every string, skip []string) []string {
	args := []string{"backup", "schedule", every}
	if len(skip) > 0 {
		args = append(args, "--skip", strings.Join(skip, ","))
	}
	return args
}

func keptBackups(inst *instance.Instance) string {
	if keep := inst.KeepBackups(); keep != instance.KeepAllBackups {
		return fmt.Sprintf("rexctl keeps the newest %d.", keep)
	}
	return "rexctl keeps every backup."
}

func removeBackupSchedule(ctx context.Context, inst *instance.Instance) error {
	r, err := rt.Open(ctx, inst, nil)
	if err != nil {
		return err
	}
	s, err := backupScheduleFor(r, inst)
	if err != nil {
		return err
	}
	return s.Set(ctx, host.ScheduleOff)
}

func runScheduledBackup(ctx context.Context, app *App, stamp string) error {
	dir, err := app.Dir()
	if err != nil {
		return err
	}
	inst, err := instance.Find(dir)
	switch {
	case err == nil && scheduleCovers(inst, stamp):
		return runBackup(ctx, app, "schedule", inst.State.BackupSkip)
	case err != nil && !errors.Is(err, instance.ErrNotFound):
		return err
	}
	if stamp == "" {
		return err
	}
	removed := false
	s, serr := checks.ScheduleIn(dir, stamp, runtime.GOOS == "linux" && os.Geteuid() != 0, false)
	if serr == nil {
		removed, serr = s.Remove(ctx)
	}
	if serr != nil || !removed {
		app.UI.Info("The instance this schedule backed up is no longer in %s, so this run did nothing.", dir)
		return nil
	}
	app.UI.Info("The instance this schedule backed up is no longer in %s, so rexctl turned the schedule off.", dir)
	return nil
}

func scheduleCovers(inst *instance.Instance, stamp string) bool {
	return stamp == "" || stamp == inst.Project()
}
