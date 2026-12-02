// SPDX-License-Identifier: AGPL-3.0-or-later

package pg

import (
	"fmt"
	"os"
	"os/user"
	"path/filepath"
	"strconv"
)

var nssWrapperGlobs = []string{
	"/usr/lib/*/libnss_wrapper.so",
	"/usr/lib/libnss_wrapper.so",
	"/usr/lib64/libnss_wrapper.so",
	"/usr/local/lib/libnss_wrapper.so",
}

func lookupEnv() ([]string, func(), error) {
	uid, gid := os.Getuid(), os.Getgid()
	if _, err := user.LookupId(strconv.Itoa(uid)); err == nil {
		return nil, func() {}, nil
	}
	lib := nssWrapper()
	if lib == "" {
		return nil, nil, fmt.Errorf("postgres: initdb and pg_upgrade need a passwd entry for uid %d, and libnss_wrapper isn't installed to stand in for one. Add a user for uid %d or install libnss-wrapper", uid, uid)
	}
	dir, err := os.MkdirTemp("", "fluxer-nss-")
	if err != nil {
		return nil, nil, err
	}
	cleanup := func() { os.RemoveAll(dir) }
	passwd := filepath.Join(dir, "passwd")
	group := filepath.Join(dir, "group")
	files := map[string]string{
		passwd: fmt.Sprintf("fluxer:x:%d:%d:Fluxer:/:/usr/sbin/nologin\n", uid, gid),
		group:  fmt.Sprintf("fluxer:x:%d:\n", gid),
	}
	for path, line := range files {
		if err := os.WriteFile(path, []byte(line), 0o600); err != nil {
			cleanup()
			return nil, nil, err
		}
	}
	env := []string{"LD_PRELOAD=" + lib, "NSS_WRAPPER_PASSWD=" + passwd, "NSS_WRAPPER_GROUP=" + group}
	return env, cleanup, nil
}

func nssWrapper() string {
	for _, pattern := range nssWrapperGlobs {
		matches, _ := filepath.Glob(pattern)
		for _, m := range matches {
			if _, err := os.Stat(m); err == nil {
				return m
			}
		}
	}
	return ""
}
