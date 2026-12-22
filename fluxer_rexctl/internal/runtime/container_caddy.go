// SPDX-License-Identifier: AGPL-3.0-or-later

package runtime

import (
	"bytes"
	"context"
	"errors"
	"io"
	"maps"
	"os"
	"path"
	"path/filepath"
	"slices"
	"strings"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/native"
)

const containerCaddyDir = native.ContainerFiles + "/" + instance.CaddyDropInDir

func hostCaddyFiles(inst *instance.Instance) (map[string][]byte, error) {
	out := map[string][]byte{}
	for _, sub := range []string{"", "sites"} {
		dir := inst.Path(instance.CaddyDropInDir, sub)
		entries, err := os.ReadDir(dir)
		if errors.Is(err, os.ErrNotExist) {
			continue
		}
		if err != nil {
			return nil, err
		}
		for _, ent := range entries {
			info, err := os.Stat(filepath.Join(dir, ent.Name()))
			if err != nil || !info.Mode().IsRegular() {
				continue
			}
			data, err := os.ReadFile(filepath.Join(dir, ent.Name()))
			if err != nil {
				return nil, err
			}
			out[path.Join(sub, ent.Name())] = data
		}
	}
	return out, nil
}

func containerCaddyFiles(ctx context.Context, e containerEngine, name string) (map[string][]byte, error) {
	out := map[string][]byte{}
	prefix := path.Base(containerCaddyDir) + "/"
	err := e.CopyOut(ctx, name, containerCaddyDir, func(n string, _ int64, r io.Reader) error {
		data, err := io.ReadAll(r)
		if err != nil {
			return err
		}
		out[strings.TrimPrefix(n, prefix)] = data
		return nil
	})
	if errors.Is(err, engine.ErrNoFile) {
		return out, nil
	}
	return out, err
}

func (r *containerRT) pushCaddy(ctx context.Context, e containerEngine) (bool, error) {
	want, err := hostCaddyFiles(r.inst)
	if err != nil {
		return false, err
	}
	have, err := containerCaddyFiles(ctx, e, r.name())
	if err != nil {
		return false, err
	}
	if maps.EqualFunc(want, have, bytes.Equal) {
		return false, nil
	}
	var stale []string
	for _, rel := range slices.Sorted(maps.Keys(have)) {
		if _, ok := want[rel]; !ok {
			stale = append(stale, instance.ShellQuote(dataFrom+strings.TrimPrefix(containerCaddyDir, ContainerData)+"/"+rel))
		}
	}
	if len(stale) > 0 {
		folder := DataFolder(r.inst)
		if err := e.RunOnce(ctx, r.dataHelper(folder, folder, "rm -f "+strings.Join(stale, " ")), nil, io.Discard, io.Discard); err != nil {
			return false, err
		}
	}
	rel := strings.TrimPrefix(containerCaddyDir, ContainerData+"/")
	files := []engine.File{
		{Name: path.Dir(rel) + "/", Mode: 0o700},
		{Name: rel + "/", Mode: 0o700},
		{Name: rel + "/sites/", Mode: 0o700},
	}
	for _, name := range slices.Sorted(maps.Keys(want)) {
		files = append(files, engine.File{Name: rel + "/" + name, Data: want[name], Mode: 0o600})
	}
	if err := e.WriteSingleFiles(ctx, r.name(), ContainerData, ContainerUID, ContainerUID, files...); err != nil {
		return false, err
	}
	return true, nil
}
