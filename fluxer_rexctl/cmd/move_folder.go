// SPDX-License-Identifier: AGPL-3.0-or-later

package cmd

import (
	"bytes"
	"context"
	"crypto/sha256"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"io/fs"
	"os"
	"path/filepath"
	"slices"
	"strconv"
	"strings"
	"syscall"
	"time"

	"github.com/spf13/cobra"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/deploy"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/host"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/migrate"
	rt "github.com/fluxerapp/fluxer/fluxer_rexctl/internal/runtime"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

const moveFolderCommand = "rexctl move-folder"

func newMoveFolderCmd(app *App) *cobra.Command {
	return &cobra.Command{
		Use:   "move-folder <folder>",
		Short: "Move your instance to another folder",
		Long: "Stop Fluxer, move its folder to the one you pass and start it from there. rexctl updates every place that has the old folder, " +
			"such as its list of instances, the timers for scheduled backups and automatic upgrades, and other instances that go through this one. " +
			"If Fluxer doesn't start from the new folder, rexctl moves everything back. The new folder must be missing or empty, or be the folder this instance moved from with rexctl migrate. " +
			"This works for an instance that runs in one container.",
		Example: "rexctl move-folder /opt/fluxer\nrexctl move-folder /srv/fluxer --dir /opt/fluxer-container",
		Args:    exactArgs("the new folder"),
		RunE: func(c *cobra.Command, args []string) error {
			return runMoveFolder(c.Context(), app, args[0])
		},
	}
}

func runMoveFolder(ctx context.Context, app *App, to string) error {
	inst, err := app.Instance()
	if err != nil {
		return err
	}
	if err := moveFolderAllowed(inst); err != nil {
		return err
	}
	dest, err := moveFolderTarget(inst, to)
	if err != nil {
		return err
	}
	r, err := app.Runtime(ctx, inst)
	if err != nil {
		return err
	}
	if euid() != 0 && (rootOwned(inst) || r.Info(ctx).Root) {
		if ok, err := app.asRoot(inst.Dir); err != nil || !ok {
			return err
		}
	}
	how := "renames the folder"
	if !sameDisk(inst.Dir, dest) {
		if err := roomFor(inst.Dir, dest); err != nil {
			return err
		}
		how = "copies it to the other disk, checks the copy and then deletes the old folder"
	}
	items := []ui.PlanItem{{Verb: ui.PlanChange, Text: "Stop Fluxer"}}
	if !folderFree(dest) {
		items = append(items, ui.PlanItem{Verb: ui.PlanChange, Text: "Put the old files in " + dest + " aside", Detail: "its backups move into the instance, and rexctl deletes the record of the old instance"})
	}
	items = append(items, ui.PlanItem{Verb: ui.PlanChange, Text: "Move " + inst.Dir + " to " + dest, Detail: how})
	switch data := rt.DataFolder(inst); {
	case dataInside(inst, dest) != "" && !folderFree(dest):
		items = append(items, ui.PlanItem{Verb: ui.PlanKeep, Text: "Keep Fluxer's data in " + data, Detail: "the folder stays at the same path when rexctl puts the old files aside"})
	case dataInside(inst, inst.Dir) != "":
		items = append(items, ui.PlanItem{Verb: ui.PlanChange, Text: "Move Fluxer's data to " + filepath.Join(dest, dataInside(inst, inst.Dir)), Detail: "the data folder moves with the instance folder, and rexctl updates data.folder"})
	}
	items = append(items,
		ui.PlanItem{Verb: ui.PlanChange, Text: "Update the folder in rexctl's records", Detail: "the list of instances, scheduled backups and automatic upgrades"},
		ui.PlanItem{Verb: ui.PlanRun, Text: "Start Fluxer and check that it works", Detail: "if it doesn't, rexctl moves everything back"},
	)
	app.UI.Plan("rexctl will do this", items...)
	ok, err := app.UI.Confirm("Move Fluxer to "+dest+"?", true)
	if err != nil {
		return err
	}
	if !ok {
		app.UI.Info("Nothing changed.")
		return nil
	}
	from := inst.Dir
	err = app.Locked(ctx, inst, func() error { return moveFolder(ctx, app, inst, r, dest) })
	if err != nil {
		return err
	}
	if err := instance.Rename(instance.OwnScope(), from, dest); err != nil {
		app.UI.Detail("%v", err)
		app.UI.Warn("rexctl still lists "+from+" in "+instance.RecordPath(instance.OwnScope())+".", "Run rexctl use "+shellWord(dest)+" to pick the new folder.")
	}
	app.UI.OK("Fluxer runs from %s now.", dest)
	return nil
}

func moveFolderAllowed(inst *instance.Instance) error {
	switch rt.KindOf(inst) {
	case rt.Native:
		return ui.Refused("rexctl can't move a systemd install to another folder, because its files are in fixed system folders.", "Keep it where it is.")
	case rt.Compose:
		return ui.Refused("This instance uses the older layout with one container per service, and rexctl only moves it with rexctl migrate.", "Run rexctl migrate --to docker --new-dir <folder> to move it to the new layout in the folder you want.")
	}
	if err := managed(inst); err != nil {
		return err
	}
	if m := inst.State.MovedFrom; m != nil {
		return ui.Refused(fmt.Sprintf("Fluxer moved here from %s with rexctl migrate, and that move isn't finished.", m.Dir), "Run rexctl migrate --clean-up to finish it, or rexctl migrate --undo to go back, then move the folder.")
	}
	if st, err := migrate.LoadState(inst.Dir); err == nil && (st.Docker != nil || st.Storage.Pending() || st.KV.Pending()) {
		return ui.Refused("A change from rexctl migrate isn't finished on this instance.", "Run rexctl migrate to see it, then move the folder.")
	}
	if inst.State.Upgrade != nil || inst.State.Restoring != "" || inst.State.Installing || deploy.Interrupted(inst) != "" {
		return ui.Refused("Another change to this instance isn't finished.", "Run rexctl status to check it, then move the folder.")
	}
	return nil
}

func moveFolderTarget(inst *instance.Instance, to string) (string, error) {
	dest, err := filepath.Abs(to)
	if err != nil {
		return "", err
	}
	dest = filepath.Clean(dest)
	from := instance.RealPath(inst.Dir)
	switch real := instance.RealPath(dest); {
	case real == from:
		return "", ui.Refused("Fluxer is already in "+dest+".", "Pass another folder.")
	case strings.HasPrefix(real, from+string(filepath.Separator)):
		return "", ui.Refused(dest+" is inside the instance folder "+inst.Dir+".", "Pass a folder outside it.")
	case strings.HasPrefix(from, real+string(filepath.Separator)):
		return "", ui.Refused("The instance folder "+inst.Dir+" is inside "+dest+".", "Pass a folder outside it.")
	}
	parent := filepath.Dir(dest)
	if info, err := os.Stat(parent); err != nil || !info.IsDir() {
		return "", ui.Refused("There's no folder "+parent+" to move Fluxer into.", "Create it first, or pass another folder.")
	}
	if !folderFree(dest) && !movedHere(dest, inst) {
		return "", ui.Refused(dest+" already has files in it.", "Pass a folder that is missing or empty.")
	}
	if err := moveDataAllowed(inst, dest); err != nil {
		return "", err
	}
	return dest, nil
}

func moveDataAllowed(inst *instance.Instance, dest string) error {
	data := rt.DataFolder(inst)
	if data == "" {
		return nil
	}
	if within(instance.RealPath(data), instance.RealPath(dest)) {
		return ui.Refused(dest+" is inside Fluxer's data folder "+data+".", "Pass a folder outside it.")
	}
	rel := dataInside(inst, inst.Dir)
	if rel == "" && !folderFree(dest) {
		rel = dataInside(inst, dest)
		if rel != "" {
			if _, err := os.Lstat(filepath.Join(inst.Dir, rel)); err == nil {
				return ui.Refused(fmt.Sprintf("Fluxer's data folder has to stay at %s, but the instance folder already has %s.", data, filepath.Join(inst.Dir, rel)), "Move "+filepath.Join(inst.Dir, rel)+" out of the instance folder, then try again.")
			}
		}
	}
	if rel != "" && !sameDisk(data, filepath.Dir(data)) {
		return ui.Refused("Fluxer's data folder "+data+" is a disk mounted inside the folder rexctl moves, and rexctl can't move a mounted disk.", "Pass another folder.")
	}
	return nil
}

func dataInside(inst *instance.Instance, dir string) string {
	data := rt.DataFolder(inst)
	if data == "" {
		return ""
	}
	rel, err := filepath.Rel(instance.RealPath(dir), instance.RealPath(data))
	if err != nil || rel == "." || !filepath.IsLocal(rel) {
		return ""
	}
	return rel
}

func folderFree(dir string) bool {
	entries, err := os.ReadDir(dir)
	return errors.Is(err, fs.ErrNotExist) || err == nil && len(entries) == 0
}

func movedHere(dir string, inst *instance.Instance) bool {
	old, err := instance.Find(dir)
	return err == nil && old.State.MovedTo != "" && instance.RealPath(old.State.MovedTo) == instance.RealPath(inst.Dir) && inst.State.MovedFrom == nil
}

func sameDisk(dir, dest string) bool {
	a, aerr := host.DiskID(dir)
	b, berr := host.DiskID(dest)
	return aerr == nil && berr == nil && a == b
}

func folderSize(dir string) (int64, error) {
	var total int64
	err := filepath.WalkDir(dir, func(_ string, d fs.DirEntry, err error) error {
		if err != nil || !d.Type().IsRegular() {
			return err
		}
		info, err := d.Info()
		if err == nil {
			total += info.Size()
		}
		return err
	})
	return total, err
}

func roomFor(dir, dest string) error {
	need, err := folderSize(dir)
	if err != nil {
		return ui.Wrap(err, "rexctl can't open every file in "+dir+".", "Check that you can open them, then try again.")
	}
	free, err := host.FreeDisk(dest)
	if err == nil && int64(free) < need {
		return ui.Refused(fmt.Sprintf("There isn't enough free space for the %s in %s next to %s.", ui.Bytes(need), dir, dest), "Free up "+ui.Bytes(need-int64(free))+" on that disk, or pass another folder.")
	}
	return nil
}

type folderMove struct {
	app     *App
	inst    *instance.Instance
	from    string
	dest    string
	aside   string
	taken   []string
	keep    string
	made    []string
	kept    bool
	emptied bool
	copied  bool
	moved   bool
	before  []byte
	repoint []*instance.Instance
	timers  schedules
}

func moveFolder(ctx context.Context, app *App, inst *instance.Instance, r rt.Runtime, dest string) error {
	before, err := json.Marshal(inst.State)
	if err != nil {
		return err
	}
	m := &folderMove{app: app, inst: inst, from: inst.Dir, dest: dest, keep: dataInside(inst, dest), before: before, timers: readSchedules(ctx, app, inst)}
	wasStopped := inst.State.Stopped
	if err := app.UI.Step(ctx, "Stopping Fluxer", func(ctx context.Context, s *ui.Step) error { return r.Stop(ctx, s) }); err != nil {
		return err
	}
	err = app.UI.Step(ctx, "Moving the folder", func(ctx context.Context, s *ui.Step) error {
		if err := m.move(); err != nil {
			return err
		}
		s.Done("Moved %s to %s.", m.from, m.dest)
		return nil
	})
	if err == nil {
		err = m.rewrite()
	}
	if err == nil && !wasStopped {
		err = migrateStart(ctx, app, inst)
	}
	if err != nil {
		return m.rollback(context.WithoutCancel(ctx), err, wasStopped)
	}
	applySchedules(ctx, app, inst, m.timers)
	m.finish()
	return nil
}

func (m *folderMove) move() error {
	if entries, err := os.ReadDir(m.dest); err == nil {
		if len(entries) == 0 {
			if err := os.Remove(m.dest); err != nil {
				return err
			}
			m.emptied = true
		} else {
			m.aside = m.dest + ".before-move-" + strconv.FormatInt(time.Now().Unix(), 10)
			if err := os.Rename(m.dest, m.aside); err != nil {
				m.aside = ""
				return err
			}
		}
	}
	err := os.Rename(m.from, m.dest)
	switch {
	case err == nil:
	case !errors.Is(err, syscall.EXDEV):
		return err
	default:
		m.copied = true
		if err := copyFolder(m.from, m.dest); err != nil {
			return err
		}
		if err := sameFolder(m.from, m.dest); err != nil {
			return err
		}
	}
	m.moved = true
	if err := m.keepData(); err != nil {
		return err
	}
	return m.takeBackups()
}

func (m *folderMove) keepData() error {
	if m.aside == "" || m.keep == "" {
		return nil
	}
	from, to := filepath.Join(m.aside, m.keep), filepath.Join(m.dest, m.keep)
	if _, err := os.Lstat(from); errors.Is(err, fs.ErrNotExist) {
		return nil
	}
	if _, err := os.Lstat(to); err == nil {
		return fmt.Errorf("move-folder: %s already exists", to)
	}
	var missing []string
	for dir := filepath.Dir(to); dir != m.dest && dir != filepath.Dir(dir); dir = filepath.Dir(dir) {
		if _, err := os.Lstat(dir); err == nil {
			break
		}
		missing = append(missing, dir)
	}
	for _, dir := range slices.Backward(missing) {
		mode := fs.FileMode(0o755)
		if info, err := os.Stat(filepath.Join(m.aside, strings.TrimPrefix(dir, m.dest+string(filepath.Separator)))); err == nil {
			mode = info.Mode().Perm()
		}
		if err := os.Mkdir(dir, mode); err != nil {
			return err
		}
		m.made = append(m.made, dir)
	}
	if err := os.Rename(from, to); err != nil {
		return err
	}
	m.kept = true
	return nil
}

func (m *folderMove) takeBackups() error {
	if m.aside == "" || m.inst.State.BackupDir != filepath.Join(m.dest, instance.BackupsDir) {
		return nil
	}
	from, to := filepath.Join(m.aside, instance.BackupsDir), filepath.Join(m.dest, instance.BackupsDir)
	entries, err := os.ReadDir(from)
	if errors.Is(err, fs.ErrNotExist) {
		return nil
	}
	if err != nil {
		return err
	}
	if err := os.MkdirAll(to, 0o700); err != nil {
		return err
	}
	for _, e := range entries {
		if _, err := os.Lstat(filepath.Join(to, e.Name())); err == nil {
			continue
		}
		if err := os.Rename(filepath.Join(from, e.Name()), filepath.Join(to, e.Name())); err != nil {
			return err
		}
		m.taken = append(m.taken, e.Name())
	}
	return nil
}

func (m *folderMove) rewrite() error {
	st := m.inst.State
	guesses := oldFolderGuesses(m.from, st.BackupDir)
	at := func(p string) string { return movedPath(p, m.from, m.dest) }
	st.BackupDir, st.MigrateBackup, st.PreviousBackup, st.ForcedFolder = at(st.BackupDir), at(st.MigrateBackup), at(st.PreviousBackup), at(st.ForcedFolder)
	if st.Restored != nil {
		st.Restored.From, st.Restored.Safety = at(st.Restored.From), at(st.Restored.Safety)
	}
	for k, v := range st.Settings {
		st.Settings[k] = at(v)
	}
	if st.BackupDir == filepath.Join(m.dest, instance.BackupsDir) {
		st.BackupDir = ""
	}
	if m.timers.auto {
		delete(st.TimersNeeded, instance.TimersUpgrade)
	}
	if m.timers.backups != "" {
		delete(st.TimersNeeded, instance.TimersBackup)
	}
	m.inst.Dir = m.dest
	if err := saveInstance(m.inst); err != nil {
		return err
	}
	m.repoint = repointOthers(m.from, m.dest, guesses)
	return nil
}

func movedPath(p, from, to string) string {
	if p == from {
		return to
	}
	if rest, ok := strings.CutPrefix(p, from+string(filepath.Separator)); ok {
		return filepath.Join(to, rest)
	}
	return p
}

func oldFolderGuesses(from, backups string) []string {
	out := []string{strings.TrimSuffix(from, "-container")}
	if backups != "" {
		out = append(out, filepath.Dir(backups))
	}
	if def, err := instance.DefaultDir(); err == nil {
		out = append(out, def)
	}
	return out
}

func repointOthers(from, to string, guesses []string) []*instance.Instance {
	var changed []*instance.Instance
	real := instance.RealPath(from)
	others := instance.Others(from)
	for _, d := range guesses {
		o, err := instance.Find(d)
		if err == nil && instance.RealPath(o.Dir) != real && !slices.ContainsFunc(others, func(x *instance.Instance) bool { return instance.RealPath(x.Dir) == instance.RealPath(o.Dir) }) {
			others = append(others, o)
		}
	}
	for _, o := range others {
		if instance.RealPath(o.Dir) == instance.RealPath(to) {
			continue
		}
		touched := false
		if o.State.ProxiedBy != "" && instance.RealPath(o.State.ProxiedBy) == real {
			o.State.ProxiedBy, touched = to, true
		}
		if o.State.MovedTo != "" && instance.RealPath(o.State.MovedTo) == real {
			o.State.MovedTo, touched = to, true
		}
		if touched && o.Save() == nil {
			changed = append(changed, o)
		}
	}
	return changed
}

func (m *folderMove) rollback(ctx context.Context, cause error, wasStopped bool) error {
	app := m.app
	var errs []error
	if m.moved {
		if r, err := app.Runtime(ctx, m.inst); err == nil {
			_ = r.Stop(ctx, nil)
		}
	}
	for _, o := range m.repoint {
		if o.State.ProxiedBy == m.dest {
			o.State.ProxiedBy = m.from
		}
		if o.State.MovedTo == m.dest {
			o.State.MovedTo = m.from
		}
		errs = append(errs, o.Save())
	}
	var st instance.State
	if err := json.Unmarshal(m.before, &st); err != nil {
		errs = append(errs, err)
	} else {
		*m.inst.State = st
	}
	m.inst.Dir = m.from
	for _, name := range m.taken {
		errs = append(errs, os.Rename(filepath.Join(m.dest, instance.BackupsDir, name), filepath.Join(m.aside, instance.BackupsDir, name)))
	}
	dataBack := true
	if m.kept {
		err := os.Rename(filepath.Join(m.dest, m.keep), filepath.Join(m.aside, m.keep))
		errs = append(errs, err)
		dataBack = err == nil
	}
	if dataBack {
		for _, dir := range slices.Backward(m.made) {
			errs = append(errs, os.Remove(dir))
		}
	}
	switch {
	case !dataBack:
	case m.copied:
		errs = append(errs, os.RemoveAll(m.dest))
	case m.moved:
		errs = append(errs, os.Rename(m.dest, m.from))
	}
	switch {
	case !dataBack:
	case m.aside != "":
		errs = append(errs, os.Rename(m.aside, m.dest))
	case m.emptied:
		errs = append(errs, os.Mkdir(m.dest, 0o755))
	}
	errs = append(errs, m.inst.Save())
	if err := errors.Join(errs...); err != nil {
		app.UI.Detail("%v", err)
		return ui.Wrap(cause, "The move didn't work, and rexctl couldn't put everything back in "+m.from+".", "Check both folders. The instance's record is in "+filepath.Join(m.from, instance.StateDirName)+" or "+filepath.Join(m.dest, instance.StateDirName)+".")
	}
	if !wasStopped {
		if err := migrateStart(ctx, app, m.inst); err != nil {
			return ui.Wrap(cause, "The move didn't work. rexctl put Fluxer back in "+m.from+", but it didn't start there either.", "Run rexctl doctor --dir "+shellWord(m.from)+" to see why.")
		}
	}
	if errors.Is(cause, context.Canceled) {
		return &ui.ExitError{Code: ui.ExitInterrupted, Msg: "Stopped the move before it finished, and rexctl put Fluxer back in " + m.from + ".", Err: cause}
	}
	return ui.Wrap(cause, "The move didn't work, and rexctl put Fluxer back in "+m.from+".", "Run "+moveFolderCommand+" "+shellWord(m.dest)+" --verbose to see why.")
}

func (m *folderMove) finish() {
	if m.copied {
		if err := os.RemoveAll(m.from); err != nil {
			m.app.UI.Detail("%v", err)
			m.app.UI.Warn("Couldn't delete the old folder "+m.from+".", "Delete it yourself. Fluxer runs from "+m.dest+".")
		}
	}
	if m.aside == "" {
		return
	}
	if err := os.RemoveAll(filepath.Join(m.aside, instance.StateDirName)); err != nil {
		m.app.UI.Detail("%v", err)
	}
	removeEmptyFolders(m.aside)
	if _, err := os.Stat(m.aside); err == nil {
		m.app.UI.Info("The other files that were in %s are in %s now. Delete that folder once you no longer need them.", m.dest, m.aside)
	}
}

func removeEmptyFolders(dir string) {
	entries, err := os.ReadDir(dir)
	if err != nil {
		return
	}
	for _, e := range entries {
		if e.IsDir() {
			removeEmptyFolders(filepath.Join(dir, e.Name()))
		}
	}
	_ = os.Remove(dir)
}

func copyFolder(src, dst string) error {
	asRoot := euid() == 0
	return filepath.WalkDir(src, func(p string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		rel, err := filepath.Rel(src, p)
		if err != nil {
			return err
		}
		target := filepath.Join(dst, rel)
		info, err := d.Info()
		if err != nil {
			return err
		}
		switch {
		case d.IsDir():
			if err := os.Mkdir(target, info.Mode().Perm()); err != nil {
				return err
			}
		case d.Type()&fs.ModeSymlink != 0:
			link, err := os.Readlink(p)
			if err != nil {
				return err
			}
			if err := os.Symlink(link, target); err != nil {
				return err
			}
		case d.Type().IsRegular():
			if err := copyFile(p, target, info.Mode().Perm()); err != nil {
				return err
			}
		default:
			return nil
		}
		if uid, gid, ok := host.OwnerOf(info); ok && asRoot {
			if err := os.Lchown(target, uid, gid); err != nil {
				return err
			}
		}
		if d.IsDir() {
			return os.Chmod(target, info.Mode().Perm())
		}
		if d.Type().IsRegular() {
			return os.Chtimes(target, info.ModTime(), info.ModTime())
		}
		return nil
	})
}

func copyFile(src, dst string, mode fs.FileMode) error {
	in, err := os.Open(src)
	if err != nil {
		return err
	}
	defer in.Close()
	out, err := os.OpenFile(dst, os.O_CREATE|os.O_EXCL|os.O_WRONLY, mode)
	if err != nil {
		return err
	}
	if _, err := io.Copy(out, in); err != nil {
		out.Close()
		return err
	}
	if err := out.Sync(); err != nil {
		out.Close()
		return err
	}
	return out.Close()
}

func sameFolder(src, dst string) error {
	return filepath.WalkDir(src, func(p string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		rel, err := filepath.Rel(src, p)
		if err != nil {
			return err
		}
		target := filepath.Join(dst, rel)
		got, err := os.Lstat(target)
		if err != nil {
			return err
		}
		want, err := d.Info()
		if err != nil {
			return err
		}
		if got.Mode().Type() != want.Mode().Type() || (d.Type().IsRegular() && got.Size() != want.Size()) {
			return fmt.Errorf("move-folder: %s differs from %s", target, p)
		}
		if !d.Type().IsRegular() {
			return nil
		}
		a, err := fileSum(p)
		if err != nil {
			return err
		}
		b, err := fileSum(target)
		if err != nil {
			return err
		}
		if !bytes.Equal(a, b) {
			return fmt.Errorf("move-folder: %s differs from %s", target, p)
		}
		return nil
	})
}

func fileSum(path string) ([]byte, error) {
	f, err := os.Open(path)
	if err != nil {
		return nil, err
	}
	defer f.Close()
	h := sha256.New()
	if _, err := io.Copy(h, f); err != nil {
		return nil, err
	}
	return h.Sum(nil), nil
}
