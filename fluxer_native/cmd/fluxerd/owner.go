// SPDX-License-Identifier: AGPL-3.0-or-later

package main

import (
	"errors"
	"fmt"
	"io/fs"
	"os"
	"os/user"
	"path/filepath"
	"strconv"
	"strings"
	"syscall"

	"golang.org/x/sys/unix"

	"github.com/fluxerapp/fluxer/fluxer_native/internal/backup"
	"github.com/fluxerapp/fluxer/fluxer_native/internal/spec"
)

const imageUID = 65532

var ownedCommands = map[string]bool{"backup": true, "restore": true, "postgres-upgrade": true}

var writingCommands = map[string]bool{"run": true, "init": true, "backup": true, "restore": true, "postgres-upgrade": true}

func checkDataOwner(name string, euid int, data string) error {
	if !ownedCommands[name] || euid != 0 {
		return nil
	}
	fi, err := os.Stat(data)
	if errors.Is(err, fs.ErrNotExist) {
		return nil
	}
	if err != nil {
		return err
	}
	st, ok := fi.Sys().(*syscall.Stat_t)
	if !ok || st.Uid == 0 {
		return nil
	}
	owner := strconv.FormatUint(uint64(st.Uid), 10)
	if u, err := user.LookupId(owner); err == nil {
		owner = u.Username
	}
	return fmt.Errorf("%s belongs to %s, and running this as root would leave files %s can't open. Run it as %s, for example with sudo -u %s", data, owner, owner, owner, owner)
}

func dataOwnerCheck(name string) error {
	return checkDataOwner(name, os.Geteuid(), spec.LayoutFromEnv(os.Getenv).Data)
}

func ownerOf(path string) (uid, gid int, ok bool) {
	fi, err := os.Lstat(path)
	if err != nil {
		return 0, 0, false
	}
	st, isStat := fi.Sys().(*syscall.Stat_t)
	if !isStat {
		return 0, 0, false
	}
	return int(st.Uid), int(st.Gid), true
}

func dataFiles(l spec.Layout) []string {
	return []string{l.SecretsFile(), l.ModesFile(), l.PostgresDir(), l.LockFile()}
}

func containerTarget(l spec.Layout, creates bool) (uid, gid int, ok bool) {
	for _, path := range append(dataFiles(l), l.Data) {
		if uid, gid, found := ownerOf(path); found && uid != 0 {
			return uid, gid, true
		}
	}
	if creates {
		return imageUID, imageUID, true
	}
	return 0, 0, false
}

func voiceOnlyArgs(args []string) bool {
	for _, a := range args {
		v, ok := strings.CutPrefix(strings.TrimLeft(a, "-"), "voice-only")
		if ok && (v == "" || v == "=true" || v == "=1") {
			return true
		}
	}
	on, _ := strconv.ParseBool(strings.TrimSpace(os.Getenv(spec.VoiceOnlyEnv)))
	return on
}

func dropRoot(name string, args []string) error {
	if os.Geteuid() != 0 || os.Getenv(spec.ContainerEnv) != "1" || !writingCommands[name] {
		return nil
	}
	if name == "run" && voiceOnlyArgs(args) {
		return nil
	}
	l := spec.LayoutFromEnv(os.Getenv)
	creates := name == "run" || name == "init"
	uid, gid, ok := containerTarget(l, creates)
	if !ok {
		return nil
	}
	if creates {
		for _, dir := range []string{l.Data, l.Runtime} {
			if err := chownTree(dir, uid, gid); err != nil {
				return fmt.Errorf("Fluxer started as root and couldn't give %s to uid %d: %w. Start the container as uid %d, with user: \"%d:%d\" in compose or --user %d:%d, or keep the default capabilities of the container", dir, uid, err, uid, uid, gid, uid, gid)
			}
		}
	}
	self, err := os.Executable()
	if err != nil {
		return err
	}
	if err := setIDs(uid, gid); err != nil {
		return fmt.Errorf("Fluxer started as root and couldn't switch to uid %d, the owner of %s: %w. Start the container as uid %d, with user: \"%d:%d\" in compose or --user %d:%d, or keep the default capabilities of the container", uid, l.Data, err, uid, uid, gid, uid, gid)
	}
	env := append(os.Environ(), "HOME="+l.Data)
	return syscall.Exec(self, os.Args, env)
}

func setIDs(uid, gid int) error {
	if err := syscall.Setgroups(nil); err != nil {
		return err
	}
	if err := syscall.Setgid(gid); err != nil {
		return err
	}
	return syscall.Setuid(uid)
}

func chownTree(root string, uid, gid int) error {
	err := filepath.WalkDir(root, func(path string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if path != root && backup.SnapshotDir(d) {
			return fs.SkipDir
		}
		owner, group, ok := ownerOf(path)
		if ok && owner == uid && group == gid {
			return nil
		}
		return os.Lchown(path, uid, gid)
	})
	if errors.Is(err, fs.ErrNotExist) {
		return nil
	}
	return err
}

func checkWritable(name string) error {
	euid := os.Geteuid()
	if !writingCommands[name] || euid == 0 {
		return nil
	}
	l := spec.LayoutFromEnv(os.Getenv)
	egid := os.Getegid()
	for _, dir := range []string{l.Data, l.Runtime} {
		uid, gid, ok := ownerOf(dir)
		if !ok || unix.Access(dir, unix.W_OK|unix.X_OK) == nil {
			continue
		}
		return mismatch(dir, dir, uid, gid, euid, egid)
	}
	for _, path := range dataFiles(l) {
		if uid, gid, ok := ownerOf(path); ok && uid != euid {
			return mismatch(l.Data, path, uid, gid, euid, egid)
		}
	}
	for _, dir := range []string{l.Data, l.Runtime} {
		tighten(dir, euid)
	}
	return nil
}

func mismatch(folder, path string, owner, group, euid, egid int) error {
	return fmt.Errorf("%s belongs to uid %d, but Fluxer runs as uid %d and can't use it. Give the folder to uid %d with chown -R %d:%d %s on the host, or run Fluxer as uid %d with user: \"%d:%d\" in compose or --user %d:%d", path, owner, euid, euid, euid, egid, folder, owner, owner, group, owner, group)
}

func tighten(dir string, euid int) {
	fi, err := os.Stat(dir)
	if err != nil {
		return
	}
	uid, _, ok := ownerOf(dir)
	if !ok || uid != euid || fi.Mode()&os.ModeSticky == 0 || fi.Mode().Perm() != 0o777 {
		return
	}
	_ = os.Chmod(dir, 0o700)
}
