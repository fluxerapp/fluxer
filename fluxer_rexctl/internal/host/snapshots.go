// SPDX-License-Identifier: AGPL-3.0-or-later

package host

import (
	"errors"
	"io/fs"
	"os"
	"path/filepath"
	"slices"
	"strings"
)

var SnapshotDirs = []string{".zfs", ".snapshot", ".snapshots", "#snapshot", "~snapshot", "@Recently-Snapshot"}

func SnapshotDir(name string) bool {
	return slices.Contains(SnapshotDirs, name)
}

func SkipSnapshot(d fs.DirEntry) bool {
	return d != nil && d.IsDir() && SnapshotDir(d.Name())
}

func FindPrune() string {
	names := make([]string, len(SnapshotDirs))
	for i, n := range SnapshotDirs {
		names[i] = "-name '" + n + "'"
	}
	return `\( ` + strings.Join(names, " -o ") + ` \) -prune -o`
}

func ExcludeFlags() []string {
	flags := make([]string, len(SnapshotDirs))
	for i, n := range SnapshotDirs {
		flags[i] = "--exclude=" + n
	}
	return flags
}

func ExcludeArgs() string {
	flags := ExcludeFlags()
	for i, f := range flags {
		flags[i] = "'" + f + "'"
	}
	return strings.Join(flags, " ")
}

func ClearScript(dir string, keep ...string) string {
	prune := FindPrune()
	for _, k := range keep {
		prune = `-path '` + dir + `/` + k + `' -prune -o ` + prune
	}
	return `find ` + dir + ` -mindepth 1 ` + prune + ` ! -type d -exec rm -f {} + && ` +
		`find ` + dir + ` -mindepth 1 ` + prune + ` -type d -print | sort -r | while IFS= read -r d; do rmdir "$d" 2>/dev/null || true; done`
}

func RemoveTree(path string) error {
	info, err := os.Lstat(path)
	if errors.Is(err, fs.ErrNotExist) {
		return nil
	}
	if err != nil {
		return err
	}
	if !info.IsDir() {
		return os.Remove(path)
	}
	kept, err := clearTree(path)
	if err != nil || kept {
		return err
	}
	return os.Remove(path)
}

func clearTree(dir string) (kept bool, err error) {
	entries, err := os.ReadDir(dir)
	if err != nil {
		return false, err
	}
	for _, e := range entries {
		p := filepath.Join(dir, e.Name())
		switch {
		case SkipSnapshot(e):
			kept = true
		case e.IsDir():
			k, err := clearTree(p)
			if err != nil {
				return kept, err
			}
			if k {
				kept = true
			} else if err := os.Remove(p); err != nil {
				return kept, err
			}
		default:
			if err := os.Remove(p); err != nil && !errors.Is(err, fs.ErrNotExist) {
				return kept, err
			}
		}
	}
	return kept, nil
}
