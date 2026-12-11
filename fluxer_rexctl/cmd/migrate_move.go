// SPDX-License-Identifier: AGPL-3.0-or-later

package cmd

import (
	"context"
	"errors"
	"fmt"
	"io"
	"maps"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"time"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/backup"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/checks"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/deploy"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/host"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/migrate"
	rt "github.com/fluxerapp/fluxer/fluxer_rexctl/internal/runtime"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/secrets"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/settings"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

const undoMove = "move"

var errContainerHost = errors.New("migrate: one container takes no further changes in this move")

func moveTargetDir(inst *instance.Instance, to string) string {
	if to == runtimeSystemd {
		return defaultNativeDir(inst)
	}
	base := inst.Dir + "-container"
	if filepath.Clean(inst.Dir) == "/opt/fluxer" {
		return "/opt/fluxer-container"
	}
	return base
}

func newMoveTarget(app *App, inst *instance.Instance, f *migrateFlags) migrate.MoveTarget {
	to, dir := f.To, f.NewDir
	if dir == "" {
		dir = moveTargetDir(inst, to)
	}
	if to == runtimeSystemd {
		return newNativeTarget(app, inst, dir, f.DryRun)
	}
	kind := engine.Kind(to)
	if to == runtimeCompose {
		kind = composeEngine(inst)
	}
	t := newContainerTarget(app, inst, dir, kind, f.DryRun)
	t.compose = to == runtimeCompose
	t.data, t.force = f.DataFolder, f.Force
	return t
}

const runtimeCompose = "compose"

func composeEngine(inst *instance.Instance) engine.Kind {
	if inst.State.Engine.Kind == string(engine.Podman) {
		return engine.Podman
	}
	return engine.Docker
}

func minimalModes(inst *instance.Instance) []migrate.Option {
	before, _ := moveModesOf(inst)
	return before
}

func moveModesOf(inst *instance.Instance) (before, during []migrate.Option) {
	done := migrate.Done(migrate.Compose, migrateValues(inst))
	_, uploads := backup.ExternalData(inst)
	lacks := releaseLacks(inst)
	for _, o := range []migrate.Option{migrate.OptKV, migrate.OptStorage} {
		switch {
		case o == migrate.OptStorage && uploads, slices.Contains(done, o):
		case slices.Contains(lacks, o), inst.Shared() != nil:
			during = append(during, o)
		default:
			before = append(before, o)
		}
	}
	return before, during
}

func releaseLacks(inst *instance.Instance) []migrate.Option {
	set, err := deploy.ReleaseSet(inst)
	if err != nil || !legacyCompose(inst) {
		return nil
	}
	var out []migrate.Option
	for _, m := range migrate.Modes {
		if !settings.ReleaseReads(set, m.Key) {
			out = append(out, m.Option)
		}
	}
	return out
}

func oldReleaseRefusal(inst *instance.Instance) error {
	return ui.Refused(fmt.Sprintf("Fluxer %s is too old to make this change itself.", inst.State.Release),
		fmt.Sprintf("The move to the new layout makes it for you. Run %s --to %s --dry-run to see the move.", migrateCommand, moveChoices(inst)[0].to))
}

func movePlan(inst *instance.Instance, to, dir string, modes []migrate.Option, oneWay bool) []ui.PlanItem {
	items := movePlanTo(inst, to, dir, modes, oneWay)
	if to != runtimeCompose {
		return items
	}
	tool := instance.ComposeTool(string(composeEngine(inst)))
	return append(items,
		ui.PlanItem{Verb: ui.PlanCreate, Text: fmt.Sprintf("Write compose.yaml and fluxer.env to %s and start Fluxer from them with %s", dir, tool)},
		ui.PlanItem{Verb: ui.PlanRun, Text: "Check that it works again"},
	)
}

func movePlanTo(inst *instance.Instance, to, dir string, modes []migrate.Option, oneWay bool) []ui.PlanItem {
	where := "Fluxer in one container"
	if to == runtimeSystemd {
		where = "the systemd service"
	}
	items := []ui.PlanItem{{Verb: ui.PlanCreate, Text: "Download Fluxer " + stack.EmbeddedRelease()}}
	for _, o := range modes {
		item := ui.PlanItem{Verb: ui.PlanChange, Text: o.Title(), Detail: "on the running instance first, and it stays if you undo the move"}
		if oneWay {
			item.Detail = "on the running instance first"
		}
		if o == migrate.OptStorage {
			item.Detail = "needs free space for a second copy of the uploads"
		}
		items = append(items, item)
	}
	items = append(items,
		backupWithoutUploads(inst),
		ui.PlanItem{Verb: ui.PlanChange, Text: "Stop Fluxer's containers", Detail: "they and their volumes stay"},
	)
	_, during := moveModesOf(inst)
	for _, o := range during {
		detail := fmt.Sprintf("while Fluxer is stopped, because Fluxer %s can't make this change itself", inst.State.Release)
		if s := inst.Shared(); s != nil {
			detail = "while Fluxer is stopped, so the old containers stay as the compose files in " + s.Dir + " describe them"
		}
		if o == migrate.OptStorage {
			detail = "while Fluxer is stopped, and it needs free space for a second copy of the uploads"
		}
		items = append(items, ui.PlanItem{Verb: ui.PlanChange, Text: o.Title(), Detail: detail})
	}
	items = append(items,
		ui.PlanItem{Verb: ui.PlanCreate, Text: stoppedBackupText(inst), Detail: inst.BackupDir()},
		ui.PlanItem{Verb: ui.PlanCreate, Text: "Create " + dir + " with " + where},
	)
	if files := ownFiles(inst.Dir); len(files) > 0 {
		items = append(items, ui.PlanItem{Verb: ui.PlanCreate, Text: "Copy your own files to " + dir, Detail: ui.JoinAnd(files) + ", and the old folder keeps them"})
	}
	if strings.TrimSpace(inst.State.Settings[settings.RustProcess]) != settings.RustSingle {
		items = append(items, ui.PlanItem{Verb: ui.PlanChange, Text: migrate.OptRust.Title(), Detail: "the new instance runs the Rust services in one process"})
	}
	edge := ui.PlanItem{Verb: ui.PlanKeep, Text: "Copy the edge's certificates to " + dir}
	if localCA(inst) {
		edge.Text = "Copy the edge's certificates and local authority to " + dir
		edge.Detail = "devices that trust its root certificate keep trusting Fluxer"
	}
	items = append(items, edge)
	check := ui.PlanItem{Verb: ui.PlanRun, Text: "Check that it works", Detail: "if it doesn't, rexctl removes the new instance and starts the old containers"}
	if oneWay {
		check.Detail = "Fluxer " + stack.EmbeddedRelease() + " updates your own PostgreSQL database when it starts, so the move can't be undone after that"
	}
	return append(items, ui.PlanItem{Verb: ui.PlanRun, Text: "Restore the backup and start Fluxer at " + inst.Origin()}, check)
}

func pickMoveTarget(app *App, inst *instance.Instance) (string, error) {
	choices := moveChoices(inst)
	if len(choices) == 1 || !app.UI.Interactive() {
		if !app.UI.Interactive() {
			return "", ui.Usage("Pass --to docker, podman, compose or systemd to say where Fluxer should run.")
		}
		return choices[0].to, nil
	}
	items := make([]ui.PickItem, len(choices))
	for i, c := range choices {
		items[i] = ui.PickItem{Value: c.to, Label: c.label}
	}
	return app.UI.Pick("Where should Fluxer run?", items, choices[0].to)
}

func runMove(ctx context.Context, app *App, inst *instance.Instance, f *migrateFlags) error {
	to := f.To
	switch to {
	case runtimeSystemd, string(engine.Docker), string(engine.Podman), runtimeCompose:
	default:
		return ui.Usage("Pass --to as docker, podman, compose or systemd.")
	}
	if !legacyCompose(inst) {
		return ui.Refused("This instance already runs in the new layout, which rexctl migrate --to moves to.", "Run rexctl status to check it.")
	}
	if err := handRunChangedRefusal(inst); err != nil {
		return err
	}
	st, err := migrate.LoadState(inst.Dir)
	if err != nil {
		return err
	}
	recovered, err := recoverDockerMove(ctx, app, inst, f.DryRun)
	if err != nil {
		return err
	}
	if recovered {
		if fresh, err := instance.Find(inst.Dir); err == nil {
			inst = fresh
		}
	}
	if resumed, err := resumeHandOver(ctx, app, inst, f.DryRun); err != nil || resumed || recovered {
		return err
	}
	if err := managed(inst); err != nil {
		return err
	}
	if err := migrateDrift(app, inst); err != nil {
		return err
	}
	if to == runtimeSystemd {
		if err := dockerMoveAllowed(app, inst, f.NewDir, f.DryRun); err != nil {
			return err
		}
	}
	withSecrets, added, err := moveSecrets(inst)
	if err != nil {
		return err
	}
	target := newMoveTarget(app, inst, f)
	modes := minimalModes(inst)
	items := movePlan(inst, to, target.Dir(), modes, target.OneWay())
	if len(added) > 0 {
		items = slices.Insert(items, 1, secretsPlanItem(added))
	}
	if f.DryRun && st.Docker != nil {
		app.UI.Plan("Then it would do this", items...)
		app.UI.Info("rexctl checks the move once the half-made instance is removed.")
		app.UI.Info("Dry run. Nothing changed.")
		return nil
	}
	if err := movePreflight(ctx, inst, target); err != nil {
		return err
	}
	dataLines(items, target)
	if f.DryRun {
		app.UI.Plan("rexctl would do this", items...)
		app.UI.Info("Dry run. Nothing changed.")
		return nil
	}
	if !f.confirmed {
		app.UI.Plan("rexctl will do this", items...)
		ok, err := confirmMove(app, inst, to, target.Dir())
		if err != nil {
			return err
		}
		if !ok {
			app.UI.Info("Nothing changed. Fluxer %s keeps running.", inst.State.Release)
			return nil
		}
	}
	if to == runtimeSystemd {
		defer os.RemoveAll(downloadDir(target.Dir()))
	}
	if len(added) > 0 {
		inst.State.Secrets = withSecrets
		if err := saveInstance(inst); err != nil {
			return err
		}
		app.UI.OK("Created %s, which Fluxer %s needs. The old containers don't use %s.", ui.JoinAnd(added), stack.EmbeddedRelease(), oneOrMany(len(added), "it", "them"))
	}
	if err := target.Prepare(ctx); err != nil {
		return unchanged(err)
	}
	if len(modes) > 0 {
		if err := moveModes(ctx, app, inst, modes); err != nil {
			return err
		}
		fresh, err := instance.Find(inst.Dir)
		if err != nil {
			return err
		}
		inst = fresh
		target = newMoveTarget(app, inst, f)
	}
	if err := keepHandRunFiles(ctx, app, inst); err != nil {
		return err
	}
	recorded, err := loadMigrations(inst)
	if err != nil {
		return err
	}
	folders := oldFoldersOf(ctx, app, inst)
	var r *migrate.Run
	err = app.Locked(ctx, inst, func() error {
		var err error
		_, during := moveModesOf(inst)
		r, _, err = executeMigrate(ctx, app, inst, []migrate.Step{migrate.NewDockerStep(target, recorded, during, customOnlyVars(inst))}, []migrate.Option{migrate.OptDocker})
		return err
	})
	if err != nil {
		return err
	}
	moved, err := instance.Find(r.Host.Dir())
	if err != nil {
		return err
	}
	if moved.State.MovedFrom.HandsOver() {
		app.UI.OK("Fluxer %s runs from %s. The backup from before the move is %s.", moved.State.Release, moved.Dir, r.Moved)
		finishShared(ctx, app, inst, moved)
		return finishHandOver(ctx, app, inst, moved, readSchedules(ctx, app, inst))
	}
	if moved.State.MovedFrom != nil {
		moved.State.MovedFrom.AutoUpgrade = carrySchedules(ctx, app, inst, moved)
		if err := saveInstance(moved); err != nil {
			return err
		}
	}
	app.UI.OK("Fluxer %s runs from %s. The backup from before the move is %s.", moved.State.Release, moved.Dir, r.Moved)
	finishShared(ctx, app, inst, moved)
	if len(folders) > 0 {
		app.UI.Info("The old containers kept their data in %s on this machine. rexctl leaves these folders as they are, also after rexctl migrate --clean-up, so delete them yourself once you no longer need them.", ui.JoinAnd(folders))
	}
	if oneWayMove(inst, moved.State.Release) {
		app.UI.Info("The old containers are stopped and stay until rexctl migrate --clean-up. Fluxer %s has updated your own PostgreSQL database, so the move can't be undone.", moved.State.Release)
		return nil
	}
	app.UI.Info("The old containers are stopped and stay until rexctl migrate --clean-up. To go back, run rexctl migrate --undo. If you undo, anything posted after the move is lost.")
	return nil
}

func stoppedBackupText(inst *instance.Instance) string {
	if strings.TrimSpace(inst.State.Settings[settings.StorageEndpoint]) != "" {
		return "Back up the stopped instance"
	}
	return "Back up the stopped instance with its uploads"
}

func moveSecrets(inst *instance.Instance) (map[string]string, []string, error) {
	next := maps.Clone(inst.State.Secrets)
	if next == nil {
		next = map[string]string{}
	}
	added, err := secrets.Mint(next, true)
	var missing *secrets.StatefulMissingError
	switch {
	case errors.As(err, &missing):
		if lost := unsetSecrets(inst, missing.Keys); len(lost) > 0 {
			return nil, nil, lostSecrets(inst, lost)
		}
	case err != nil:
		return nil, nil, ui.Wrap(err, fmt.Sprintf("Couldn't create the secrets Fluxer %s needs. Nothing changed.", stack.EmbeddedRelease()), "Run "+migrateCommand+" --verbose to see why.")
	}
	return next, added, nil
}

func unsetSecrets(inst *instance.Instance, keys []string) []string {
	return slices.DeleteFunc(slices.Clone(keys), func(k string) bool {
		_, recorded := inst.State.Secrets[k]
		return !recorded || !secrets.IsUnset(inst.State.Settings[k])
	})
}

func lostSecrets(inst *instance.Instance, keys []string) error {
	msg := fmt.Sprintf("This instance has no value for %s, and the data it keeps needs the value the old containers use. Nothing changed.", ui.JoinAnd(keys))
	if inst.State.HandRun != nil {
		return ui.Refused(msg, "Put the value back in .env, then run this again.")
	}
	sets := make([]string, len(keys))
	for i, k := range keys {
		sets[i] = k + "=value"
	}
	return ui.Refused(msg, "Set the value the old containers use with rexctl config set "+strings.Join(sets, " ")+", then run this again.")
}

func secretsPlanItem(added []string) ui.PlanItem {
	it := oneOrMany(len(added), "it", "them")
	return ui.PlanItem{Verb: ui.PlanCreate, Text: "Create " + ui.JoinAnd(added), Detail: fmt.Sprintf("Fluxer %s needs %s, and the old containers don't use %s", stack.EmbeddedRelease(), it, it)}
}

func unchanged(err error) error {
	var ee *ui.ExitError
	if !errors.As(err, &ee) || ee.Code != ui.ExitFailed {
		return err
	}
	refused := *ee
	refused.Code = ui.ExitRefused
	return &refused
}

func movePreflight(ctx context.Context, inst *instance.Instance, target migrate.MoveTarget) error {
	_, during := moveModesOf(inst)
	c, err := migrate.ForNative(migrate.WithModes(inst.State.Settings, during), customOnlyVars(inst))
	if err == nil {
		err = target.Preflight(ctx, c.Settings)
	}
	var refused *ui.ExitError
	switch {
	case err == nil:
		return nil
	case errors.As(err, &refused):
		return refused
	}
	return &ui.ExitError{Code: ui.ExitRefused, Msg: "rexctl didn't change anything.", Fix: migrateReason(err), Err: err}
}

func moveModes(ctx context.Context, app *App, inst *instance.Instance, modes []migrate.Option) error {
	var steps []migrate.Step
	for _, o := range modes {
		if o == migrate.OptKV {
			steps = append(steps, migrate.NewKVStep())
		} else {
			steps = append(steps, migrate.NewStorageStep())
		}
	}
	return app.Locked(ctx, inst, func() error {
		r, st, err := executeMigrate(ctx, app, inst, steps, modes)
		if err != nil {
			return err
		}
		for _, n := range r.Notes {
			app.UI.Info("%s", n)
		}
		if st.Storage != nil && !st.Storage.Open() {
			return openWrites(ctx, app, r.Host, &st)
		}
		return nil
	})
}

type schedules struct {
	auto       bool
	day, at    string
	fullBackup string
	backups    string
	upgrade    host.AutoUpgrade
	backup     host.ScheduledBackup
}

func upgradeUnitFor(ctx context.Context, app *App, inst *instance.Instance) (host.AutoUpgrade, error) {
	if scopes, err := autoUpgradeScope(ctx, app, inst, true); err == nil {
		return scopes[0], nil
	}
	return checks.AutoUpgradeFor(inst, nil)
}

func readSchedules(ctx context.Context, app *App, inst *instance.Instance) schedules {
	var out schedules
	if host.UpgradeScheduler() == "" {
		return out
	}
	if a, err := upgradeUnitFor(ctx, app, inst); err == nil && a.Scheduler != "" {
		for _, cand := range a.Scopes() {
			st, err := host.CheckAutoUpgrade(ctx, cand, time.Now())
			if err != nil || !st.On {
				continue
			}
			was := cand
			if st.OtherDir != "" {
				was.Dir = st.OtherDir
			}
			out.auto, out.upgrade = true, cand
			out.day, out.at = was.Requested(st.Day, st.At)
			out.fullBackup = st.FullBackup
			break
		}
	}
	if r, err := rt.Open(ctx, inst, nil); err == nil {
		if s, err := backupScheduleFor(r, inst); err == nil {
			for _, cand := range s.Scopes() {
				if every := cand.Current(); every != host.ScheduleOff {
					out.backups, out.backup = every, cand
					break
				}
			}
		}
	}
	return out
}

func dropSchedules(ctx context.Context, s schedules) error {
	var errs []error
	if s.auto {
		_, err := host.RemoveAutoUpgrade(ctx, s.upgrade)
		errs = append(errs, err)
	}
	if s.backups != "" {
		_, err := s.backup.Remove(ctx)
		errs = append(errs, err)
	}
	return errors.Join(errs...)
}

func applySchedules(ctx context.Context, app *App, inst *instance.Instance, s schedules) {
	if s.auto {
		a, err := upgradeUnitFor(ctx, app, inst)
		if err == nil {
			a.Day, a.At, a.FullBackup = s.day, s.at, s.fullBackup
			err = host.InstallAutoUpgrade(ctx, a)
			if errors.Is(err, host.ErrReadOnlyUnits) {
				err = upgradeTimersByHand(app, inst, a)
			}
		}
		if s.upgrade.Scheduler != "" && (err != nil || !s.upgrade.SameFiles(a)) {
			if _, rerr := host.RemoveAutoUpgrade(ctx, s.upgrade); rerr != nil {
				app.UI.Detail("removing the automatic upgrade timer for %s: %v", s.upgrade.Dir, rerr)
			}
		}
		if err != nil {
			app.UI.Detail("%v", err)
			app.UI.Warn("Couldn't turn on automatic upgrades for "+inst.Dir+".", "Run rexctl auto-upgrade on --dir "+shellWord(inst.Dir)+".")
		}
	}
	if s.backups != "" {
		var b host.ScheduledBackup
		r, err := rt.Open(ctx, inst, nil)
		if err == nil {
			if b, err = backupScheduleFor(r, inst); err == nil {
				err = b.Set(ctx, s.backups)
			}
			if errors.Is(err, host.ErrReadOnlyUnits) {
				var units []host.UnitFile
				if units, err = b.UnitFiles(s.backups); err == nil {
					err = timersByHand(app, inst, instance.TimersBackup, "scheduled backups", units)
				}
			}
		}
		if s.backup.Scheduler != "" && (err != nil || !s.backup.SameFiles(b)) {
			if _, rerr := s.backup.Remove(ctx); rerr != nil {
				app.UI.Detail("removing the backup timer for %s: %v", s.backup.Dir, rerr)
			}
		}
		if err != nil {
			app.UI.Detail("%v", err)
			app.UI.Warn("Couldn't turn on scheduled backups for "+inst.Dir+".", "Run rexctl backup schedule "+s.backups+" --dir "+shellWord(inst.Dir)+".")
		}
	}
}

func carrySchedules(ctx context.Context, app *App, from, to *instance.Instance) bool {
	s := readSchedules(ctx, app, from)
	applySchedules(ctx, app, to, s)
	return s.auto
}

func movedPair(inst *instance.Instance) (*instance.Instance, *instance.Instance, error) {
	moved := inst
	if inst.State.MovedTo != "" {
		next, err := instance.Find(inst.State.MovedTo)
		if err != nil {
			return nil, nil, ui.Refused("There's no move to undo.", "Run rexctl status to check this instance.")
		}
		moved = next
	}
	if moved.State.MovedFrom == nil {
		return nil, nil, ui.Refused("This instance didn't move here with rexctl migrate, so there's nothing to undo or clean up.", "Run rexctl status to check it.")
	}
	old, err := instance.Find(moved.State.MovedFrom.Dir)
	if err != nil {
		return moved, nil, nil
	}
	return moved, old, nil
}

func runUndoMove(ctx context.Context, app *App, inst *instance.Instance, confirm string) error {
	if moved := inst.Moved(); moved != nil && moved.Composed {
		return ui.Refused(moved.Error(), "There's nothing to go back to. Fluxer runs from compose.yaml in "+inst.State.MovedTo+".")
	}
	if inst.State.MovedTo != "" {
		if _, err := instance.Find(inst.State.MovedTo); errors.Is(err, instance.ErrNotFound) {
			return finishGoneUndo(ctx, app, inst)
		}
	}
	moved, old, err := movedPair(inst)
	if err != nil {
		return err
	}
	if old == nil || instance.RealPath(old.State.MovedTo) != instance.RealPath(moved.Dir) {
		return ui.Refused(fmt.Sprintf("The old instance in %s is gone, so there's nothing to go back to.", moved.State.MovedFrom.Dir), "Run rexctl status to check this one.")
	}
	if err := handRunChangedRefusal(old); err != nil {
		return err
	}
	if euid() != 0 && (rt.KindOf(moved) == rt.Native || rootOwned(old)) {
		return ui.Refused("Going back needs root.", "Run "+sudoAgain(moved.Dir)+".")
	}
	if oneWayMove(old, moved.State.Release) {
		return ui.Refused(fmt.Sprintf("Fluxer %s has already updated your own PostgreSQL database, and the old containers on Fluxer %s can't run on it, so rexctl can't go back.", moved.State.Release, old.State.Release), "Keep the new instance and run rexctl status to check it. The backup from before the move is in "+old.BackupDir()+".")
	}
	if moved.State.Detached() && moved.State.MovedFrom.HandsOver() {
		return undoHandOver(ctx, app, moved, old, confirm)
	}
	what := fmt.Sprintf("This removes Fluxer from %s and starts the old containers in %s again, with the data from before the move. rexctl backs up the new instance first, but anything posted after the move is gone from the old one. Any change rexctl made to Valkey or SeaweedFS before the move stays.", moved.Dir, old.Dir)
	if err := app.UI.ConfirmDestructive(what, moved.Domain(), confirm); err != nil {
		return err
	}
	if err := os.Chdir(old.Dir); err != nil {
		return ui.Wrap(err, "Couldn't open "+old.Dir+", so rexctl didn't go back.", "Check that "+old.Dir+" is there and readable, then run "+migrateCommand+" --undo again.")
	}
	if err := oldImagesHere(ctx, app, old); err != nil {
		return err
	}
	runner := &moveBase{app: app, inst: old}
	if err := runner.self(ctx, migrateOutput(app), nil, "backup", "--dir", moved.Dir); err != nil {
		return ui.Wrap(err, "Couldn't back up the new instance, so rexctl didn't go back.", "Run rexctl backup --dir "+shellWord(moved.Dir)+" to see why.")
	}
	s := readSchedules(ctx, app, moved)
	if err := dropSchedules(ctx, s); err != nil {
		app.UI.Detail("removing the schedules of %s: %v", moved.Dir, err)
	}
	rules := moved.State.MovedFrom.Firewall
	if err := keepRules(moved, rules); err != nil {
		return err
	}
	if err := runner.selfQuiet(ctx, "uninstall", "--dir", moved.Dir, "--confirm", moved.Domain()); err != nil {
		return ui.Wrap(err, "Couldn't remove the new instance in "+moved.Dir+".", "Run rexctl uninstall --dir "+shellWord(moved.Dir)+", then run "+migrateCommand+" --undo again.")
	}
	return finishUndo(ctx, app, old, rules, s)
}

func oldImagesHere(ctx context.Context, app *App, old *instance.Instance) error {
	e, err := app.Engine(ctx, old)
	if err != nil {
		return err
	}
	err = app.UI.Step(ctx, "Checking the images of the old containers", func(ctx context.Context, s *ui.Step) error {
		p, err := deploy.Load(ctx, old, e)
		if err != nil {
			return err
		}
		if err := p.Pull(ctx, app.progress(s, "Downloading")); err != nil {
			return err
		}
		s.Done("The images of the old containers are on this machine.")
		return nil
	})
	return rt.ContainerError(err, "Couldn't get the images of the old containers, so rexctl didn't go back.")
}

func finishGoneUndo(ctx context.Context, app *App, old *instance.Instance) error {
	if euid() != 0 && rootOwned(old) {
		return ui.Refused("Going back needs root.", "Run "+sudoAgain(old.Dir)+".")
	}
	app.UI.Warn(fmt.Sprintf("The new instance in %s is already gone.", old.State.MovedTo), "rexctl starts the old containers in "+old.Dir+" again.")
	if err := finishUndo(ctx, app, old, nil, schedules{}); err != nil {
		return err
	}
	app.UI.Info("Automatic upgrades, backup schedules and firewall rules from the new instance didn't come back. Check them with %s.", sudoRun(old.Dir, "status"))
	return nil
}

func finishUndo(ctx context.Context, app *App, old *instance.Instance, rules []instance.OpenedPort, s schedules) error {
	return app.Locked(ctx, old, func() error {
		if err := undoShared(ctx, app, old); err != nil {
			return err
		}
		old.State.MovedTo = ""
		for _, p := range rules {
			if !slices.Contains(old.State.Firewall, p) {
				old.State.Firewall = append(old.State.Firewall, p)
			}
		}
		if err := saveInstance(old); err != nil {
			return err
		}
		app.remember(old.Dir)
		if old.State.BootService != instance.BootServiceOff {
			if e, err := app.Engine(ctx, old); err == nil {
				if err := undoBootUnit(ctx, app, old, e); err != nil {
					app.UI.Detail("%v", err)
					app.UI.Warn("Couldn't put back the service that starts Fluxer with this machine.", "Run rexctl doctor --fix --dir "+shellWord(old.Dir)+".")
				}
			}
		}
		if err := migrateStart(ctx, app, old); err != nil {
			return err
		}
		applySchedules(ctx, app, old, s)
		app.UI.OK("Fluxer %s runs from the old containers in %s again.", old.State.Release, old.Dir)
		return nil
	})
}

func undoBootUnit(ctx context.Context, app *App, old *instance.Instance, e *engine.Engine) error {
	if checks.BootServiceWant(old.State.BootService, e.Kind == engine.Podman, false) != checks.BootOn {
		return refreshBootUnit(ctx, app, old, e, nil)
	}
	u, err := checks.BootUnitFor(old, e, nil)
	if err != nil {
		return err
	}
	steps, err := u.InstallSteps(ctx)
	if err != nil {
		return err
	}
	return host.RunSteps(ctx, steps)
}

func runCleanUpMove(ctx context.Context, app *App, inst *instance.Instance, confirm string) error {
	moved, old, err := movedPair(inst)
	if err != nil {
		return err
	}
	if from, finish := unrecordedMove(moved); finish != "" {
		if moveUnderWay(from) {
			return ui.Refused(fmt.Sprintf("Fluxer is moving here from %s.", from), "Run "+migrateCommand+" --clean-up again when the move is done.")
		}
		return ui.Refused(fmt.Sprintf("The move from %s stopped before rexctl recorded it.", from), "Run "+finish+" first, then run "+migrateCommand+" --clean-up again.")
	}
	handsOver := moved.State.MovedFrom.HandsOver() && moved.State.Detached()
	var folders []string
	if old != nil {
		if err := handRunChangedRefusal(old); err != nil {
			return err
		}
		e, err := app.Engine(ctx, old)
		if err != nil {
			return err
		}
		folders = oldFoldersOf(ctx, app, old)
		what := fmt.Sprintf("This deletes the old containers and volumes in %s, which hold the data from before the move. Backups in %s stay, and you can't undo the move afterwards.", old.Dir, old.BackupDir())
		if len(folders) > 0 {
			what += fmt.Sprintf(" rexctl doesn't delete %s, the %s the old containers kept data in.", ui.JoinAnd(folders), oneOrMany(len(folders), "folder", "folders"))
		}
		if handsOver {
			what += fmt.Sprintf(" rexctl then removes its own files from %s and leaves Fluxer there to you.", moved.Dir)
		}
		if err := app.UI.ConfirmDestructive(what, moved.Domain(), confirm); err != nil {
			return err
		}
		left, foreign := "", ""
		err = app.UI.Step(ctx, "Removing the old containers", func(ctx context.Context, s *ui.Step) error {
			if old.Shared() != nil {
				if err := removeSharedOld(ctx, e, old); err != nil {
					return err
				}
				s.Done("Removed the old containers and their volumes.")
				return nil
			}
			p, err := deploy.Load(ctx, old, e)
			if err != nil {
				return err
			}
			res, err := p.DownReport(ctx, true)
			if err != nil {
				return err
			}
			others := res.Foreign
			if handsOver {
				others = slices.DeleteFunc(others, func(n string) bool { return n == rt.ComposedContainer(moved) })
			}
			foreign = rt.ForeignLine(others)
			if err := rt.RemoveProjectVolumes(ctx, e, p.Name); err != nil {
				return err
			}
			if !handsOver {
				left = rt.NetworksLeft(ctx, e, p.Name)
			}
			s.Done("Removed the old containers and their volumes.")
			return nil
		})
		if err != nil {
			return ui.Wrap(err, "Couldn't remove the old containers.", "Run "+migrateCommand+" --clean-up --verbose to see why.")
		}
		if foreign != "" {
			app.UI.Info("%s", foreign)
		}
		if left != "" {
			app.UI.Warn(left, "")
		}
	}
	oldDir := moved.State.MovedFrom.Dir
	moved.State.MovedFrom = nil
	if err := saveInstance(moved); err != nil {
		return err
	}
	app.UI.OK("The move to %s is complete.", moved.Dir)
	if _, err := moveFolderTarget(moved, oldDir); !handsOver && err == nil {
		app.UI.Info("To move this instance back to %s, run %s.", oldDir, runThere(moved.Dir, "move-folder", oldDir))
	}
	if line := sharedCleanUpLine(old); line != "" {
		app.UI.Info("%s", line)
	}
	handRunCleanedUp(app, old)
	if handsOver {
		stepAway(app, moved)
		if bin, err := os.Executable(); err == nil && !slices.ContainsFunc(instance.Others(moved.Dir), func(o *instance.Instance) bool { return o.Moved() == nil }) {
			app.UI.Info("rexctl no longer manages anything here. To remove rexctl itself, delete %s.", bin)
		}
	}
	if len(folders) > 0 {
		app.UI.Info("%s still %s the data from before the move. Delete %s yourself once you no longer need %s.", ui.JoinAnd(folders), oneOrMany(len(folders), "holds", "hold"), oneOrMany(len(folders), "it", "them"), oneOrMany(len(folders), "it", "them"))
	}
	return nil
}

type containerHost struct {
	app  *App
	inst *instance.Instance
	from *instance.Instance
}

func (h *containerHost) Runtime() migrate.Runtime    { return migrate.Runtime(instance.RuntimeContainer) }
func (h *containerHost) Dir() string                 { return h.inst.Dir }
func (h *containerHost) Settings() map[string]string { return maps.Clone(h.inst.State.Settings) }
func (h *containerHost) AppProxyURL() string         { return "" }
func (h *containerHost) ObjectsRoot() string         { return "" }
func (h *containerHost) Importer() migrate.Importer  { return nil }
func (h *containerHost) Backup(context.Context) (string, error) {
	return "", errContainerHost
}
func (h *containerHost) Stop(context.Context, []string) error      { return errContainerHost }
func (h *containerHost) StartOnly(context.Context, []string) error { return errContainerHost }
func (h *containerHost) Remove(context.Context, []string) error    { return errContainerHost }
func (h *containerHost) Services(context.Context) ([]migrate.Service, error) {
	return nil, errContainerHost
}
func (h *containerHost) Apply(context.Context, map[string]string) error { return errContainerHost }
func (h *containerHost) Env(map[string]string) (map[string]string, error) {
	return nil, errContainerHost
}
func (h *containerHost) CheckTarget(context.Context, map[string]string) error {
	return errContainerHost
}
func (h *containerHost) FreePorts(context.Context, []int) error { return errContainerHost }
func (h *containerHost) CheckObjects(context.Context) error     { return errContainerHost }
func (h *containerHost) PrepareObjects(context.Context) error   { return errContainerHost }
func (h *containerHost) AwaitObjects(context.Context) error     { return errContainerHost }
func (h *containerHost) RetireValkey(context.Context, string) (string, error) {
	return "", errContainerHost
}
func (h *containerHost) ReviveValkey(context.Context, string) error { return errContainerHost }
func (h *containerHost) HoldsData(context.Context, string) (bool, error) {
	return false, errContainerHost
}
func (h *containerHost) DropData(context.Context, string) error { return errContainerHost }

func (h *containerHost) Halt(ctx context.Context) error {
	r, err := h.app.Runtime(ctx, h.inst)
	if err != nil {
		return err
	}
	return h.app.UI.Step(ctx, "Stopping Fluxer", func(ctx context.Context, s *ui.Step) error { return r.Stop(ctx, s) })
}

const (
	moveStartLog  = "move-start.log"
	moveCheckLog  = "move-check.log"
	moveCheckTail = 40
)

func (h *containerHost) Start(ctx context.Context) error {
	if err := h.checkConfig(ctx); err != nil {
		return err
	}
	err := migrateStart(ctx, h.app, h.inst)
	var ee *ui.ExitError
	if err == nil || !errors.As(err, &ee) {
		return err
	}
	if r, rerr := h.app.Runtime(context.WithoutCancel(ctx), h.inst); rerr == nil {
		h.keepLogs(ctx, r, ee, nil, moveStartLog)
	}
	return err
}

func (h *containerHost) partFailed(ctx context.Context, r rt.Runtime, part, msg string) error {
	ee := &ui.ExitError{Code: ui.ExitFailed, Msg: msg}
	h.keepLogs(ctx, r, ee, []string{part}, moveCheckLog)
	return ee
}

func (h *containerHost) checkConfig(ctx context.Context) error {
	r, err := h.app.Runtime(ctx, h.inst)
	if err != nil {
		return err
	}
	return h.app.UI.Check(ctx, "Checking Fluxer's settings", func(ctx context.Context, s *ui.Step) error {
		rejected, err := rt.CheckConfig(ctx, r)
		if err != nil {
			h.app.UI.Detail("checking the settings before the start: %v", err)
			s.Done("Skipped the check of Fluxer's settings.")
			return nil
		}
		if len(rejected) > 0 {
			ee := &ui.ExitError{Code: ui.ExitFailed, Msg: "Fluxer doesn't accept its settings in the new layout.", Tail: rejected}
			h.writeLog(ee, moveStartLog, func(w io.Writer) error {
				_, err := io.WriteString(w, strings.Join(rejected, "\n")+"\n")
				return err
			})
			return ee
		}
		s.Done("Fluxer accepts its settings.")
		return nil
	})
}

func (h *containerHost) keepLogs(ctx context.Context, r rt.Runtime, ee *ui.ExitError, parts []string, name string) {
	ctx = context.WithoutCancel(ctx)
	var tail strings.Builder
	if err := r.Logs(ctx, &tail, rt.LogOptions{Parts: parts, Tail: moveCheckTail}); err == nil && tail.Len() > 0 {
		ee.Tail = strings.Split(strings.TrimRight(tail.String(), "\n"), "\n")
	}
	h.writeLog(ee, name, func(w io.Writer) error { return r.Logs(ctx, w, rt.LogOptions{}) })
}

func (h *containerHost) writeLog(ee *ui.ExitError, name string, body func(io.Writer) error) {
	if h.from == nil {
		return
	}
	f, err := openStateLog(h.from, name, os.O_CREATE|os.O_WRONLY|os.O_TRUNC)
	if err != nil {
		return
	}
	defer f.Close()
	fmt.Fprintf(f, "rexctl: %s\n", ee.Msg)
	if ee.Err != nil {
		fmt.Fprintf(f, "rexctl: %v\n", ee.Err)
	}
	fmt.Fprintln(f)
	if body(f) == nil {
		ee.LogPath = h.from.Path(instance.StateDirName, name)
	}
}

func (h *containerHost) Check(ctx context.Context) error {
	r, err := h.app.Runtime(ctx, h.inst)
	if err != nil {
		return err
	}
	return h.app.UI.Check(ctx, "Checking Fluxer", func(ctx context.Context, s *ui.Step) error {
		st, err := r.Status(ctx)
		if err != nil {
			return err
		}
		if !st.Running {
			return fmt.Errorf("fluxer isn't running in the container")
		}
		for _, p := range st.Parts {
			if !p.Optional && (p.State == rt.PartFailed || p.State == rt.PartStopped) {
				return h.partFailed(ctx, r, p.Name, fmt.Sprintf("%s is %s", p.Name, p.State))
			}
		}
		s.Done("Fluxer runs in its container.")
		return nil
	})
}
