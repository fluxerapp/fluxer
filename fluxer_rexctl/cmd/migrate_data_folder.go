// SPDX-License-Identifier: AGPL-3.0-or-later

package cmd

import (
	"context"
	"fmt"
	"path/filepath"
	goruntime "runtime"
	"slices"
	"strconv"
	"strings"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/backup"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/checks"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/migrate"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/settings"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

const movedDataName = "fluxer-data"

var dataFolderOrder = []string{stack.SeaweedFSVolume, stack.ObjectsVolume, "postgres-data"}

func (t *moveBase) pickDataFolder() error {
	if t.runtime != instance.RuntimeContainer {
		return nil
	}
	delete(t.chosen, settings.DataFolder)
	dir, proposed := "", false
	switch {
	case t.data != nil:
		dir = *t.data
	case goruntime.GOOS == "linux":
		dir, proposed = proposedDataFolder(t.mounts), true
	}
	if dir == "" {
		return nil
	}
	refuse := func(msg, fix string) error {
		if proposed {
			fix = fmt.Sprintf("Pass --data-folder with an empty folder on that disk, or --data-folder=\"\" to keep the data in a volume of %s instead.", engineName(t.inst))
		}
		return ui.Refused(msg, fix)
	}
	if msg, fix := checks.NewDataFolderProblem(dir, t.force); msg != "" {
		return refuse(msg, fix)
	}
	t.chosen[settings.DataFolder] = dir
	return nil
}

type moveSpace struct {
	data    uint64
	backup  uint64
	uploads uint64
	free    uint64
	where   string
}

func (s moveSpace) need() uint64 { return s.data + s.backup + s.uploads }

func measureMove(ctx context.Context, inst *instance.Instance, p *engine.Project, where string) (moveSpace, error) {
	sz, err := backup.Measure(ctx, inst, p, backup.ScopeFull, nil)
	if err != nil {
		return moveSpace{}, err
	}
	s := moveSpace{data: sz.Restore * 11 / 10, where: where}
	if sameDisk(where, inst.BackupDir()) {
		s.backup = sz.Restore
	}
	if _, during := moveModesOf(inst); slices.Contains(during, migrate.OptStorage) && sameDisk(where, engine.Stores(inst.Dir, p.Engine, "").Data) {
		rest, err := backup.Measure(ctx, inst, p, backup.ScopeFull, []string{backup.PartOfVolume(stack.UploadsVolume(inst.State.Settings))})
		if err != nil {
			return moveSpace{}, err
		}
		if sz.Restore > rest.Restore {
			s.uploads = (sz.Restore - rest.Restore) * 11 / 10
		}
	}
	if s.free, err = backup.FreeSpace(where); err != nil {
		return moveSpace{}, err
	}
	return s, nil
}

func (t *containerTarget) checkSpace(ctx context.Context) error {
	if t.live == nil {
		return nil
	}
	where := t.chosen[settings.DataFolder]
	if where == "" {
		var e *engine.Engine
		if t.live.Engine != nil && t.live.Engine.Kind == t.engine {
			e = t.live.Engine
		}
		where = engine.Stores(t.inst.Dir, e, t.engine).Data
	}
	s, err := measureMove(ctx, t.inst, t.live, where)
	if err != nil {
		t.app.UI.Detail("measuring the space the move needs: %v", err)
		return nil
	}
	if s.free >= s.need() {
		return nil
	}
	parts := []string{"the moved data"}
	if s.uploads > 0 {
		parts = append(parts, "the uploads moved off SeaweedFS first")
	}
	if s.backup > 0 {
		parts = append(parts, "the backup it restores from")
	}
	fix := "Free up " + ui.Bytes(int64(s.need()-s.free)) + " on that disk, or pass --data-folder with a folder on a bigger disk."
	if line := seaweedFSLeft(t.inst); line != "" {
		fix = line + " " + fix
	}
	return ui.Refused(fmt.Sprintf("%s has %s free, and the move needs about %s there for %s.", s.where, ui.Bytes(int64(s.free)), ui.Bytes(int64(s.need())), ui.JoinAnd(parts)), fix)
}

func seaweedFSLeft(inst *instance.Instance) string {
	st, err := loadMigrations(inst)
	if err != nil {
		return ""
	}
	newest, err := newestFullBackup(inst)
	if err != nil {
		return ""
	}
	for _, d := range migrate.OldDataOf(st, newest) {
		if d.Option != migrate.OptStorage {
			continue
		}
		if d.Ready {
			return "SeaweedFS still keeps the uploads from before the move off it. Run rexctl migrate --clean-up to remove them first."
		}
		return "SeaweedFS still keeps the uploads from before the move off it, and rexctl migrate --clean-up removes them. " + d.Wait
	}
	return ""
}

func proposedDataFolder(mounts []migrate.DataMount) string {
	var binds []string
	for _, short := range dataFolderOrder {
		dm := stack.DataMounts[short]
		for _, m := range mounts {
			if m.Folder() != "" && m.Service == dm.Service && m.Target == dm.Target {
				binds = append(binds, m.Folder())
			}
		}
	}
	for _, m := range mounts {
		if m.Folder() != "" && !slices.Contains(binds, m.Folder()) {
			binds = append(binds, m.Folder())
		}
	}
	if len(binds) == 0 {
		return ""
	}
	parent := filepath.Dir(binds[0])
	for n := 1; n < 10; n++ {
		dir := filepath.Join(parent, movedDataName)
		if n > 1 {
			dir += "-" + strconv.Itoa(n)
		}
		if msg, _ := checks.NewDataFolderProblem(dir, false); msg == "" || !folderHoldsData(dir) {
			return dir
		}
	}
	return filepath.Join(parent, movedDataName)
}

func dataLines(items []ui.PlanItem, target migrate.MoveTarget) {
	t, ok := target.(*containerTarget)
	if !ok {
		return
	}
	dir := t.chosen[settings.DataFolder]
	if t.compose && len(target.Mounts()) > 0 {
		items[len(items)-2].Detail = "the new files keep everything in Fluxer's volume, also what the old containers kept in folders on this machine"
		if dir != "" {
			items[len(items)-2].Detail = "the new files keep everything in " + dir
		}
	}
	if dir == "" {
		return
	}
	for i, item := range items {
		if strings.HasPrefix(item.Text, "Create "+target.Dir()+" ") {
			items[i].Detail = "with its data in " + dir
		}
	}
}
