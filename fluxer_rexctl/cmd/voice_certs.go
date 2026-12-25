// SPDX-License-Identifier: AGPL-3.0-or-later

package cmd

import (
	"archive/tar"
	"bytes"
	"context"
	"errors"
	"io"
	"io/fs"
	"os"
	"os/user"
	"path"
	"path/filepath"
	"slices"
	"strconv"
	"strings"
	"time"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/native"
	rt "github.com/fluxerapp/fluxer/fluxer_rexctl/internal/runtime"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/voice"
)

const (
	voiceCaddyStore    = "edge/caddy"
	composeCaddyStore  = "/data/caddy"
	voiceCertsMaxBytes = 32 << 20
)

var voiceCertDirs = []string{"certificates", "acme"}

type certFile struct {
	name string
	data []byte
	dir  bool
}

func readCertTar(r io.Reader, files []certFile) ([]certFile, error) {
	tr := tar.NewReader(io.LimitReader(r, voiceCertsMaxBytes))
	for {
		hdr, err := tr.Next()
		if errors.Is(err, io.EOF) {
			return files, nil
		}
		if err != nil {
			return files, err
		}
		name := path.Clean(hdr.Name)
		if name == "." || strings.HasPrefix(name, "../") || path.IsAbs(name) {
			continue
		}
		switch hdr.Typeflag {
		case tar.TypeDir:
			files = append(files, certFile{name: name, dir: true})
		case tar.TypeReg:
			data, err := io.ReadAll(tr)
			if err != nil {
				return files, err
			}
			files = append(files, certFile{name: name, data: data})
		}
	}
}

func exportVoiceCerts(ctx context.Context, old *instance.Instance, oldEngine *engine.Engine) []certFile {
	var files []certFile
	switch {
	case old.State.Runtime == instance.RuntimeNative:
		files = readCertTree(filepath.Join(native.New(old).Root(), voiceCaddyStore))
	case old.State.Runtime == instance.RuntimeContainer:
		e, err := rt.VoiceEngine(ctx, old)
		if err != nil {
			return nil
		}
		files = copyCertsOut(ctx, e, rt.VoiceContainer, rt.ContainerData+"/"+voiceCaddyStore)
	case oldEngine != nil && ownComposeEdge(old):
		cs, err := oldEngine.Named(voice.EdgeProject, old.Path(voice.EdgeDir)).PS(ctx)
		if err != nil {
			return nil
		}
		for _, c := range cs {
			if c.Service == "edge" {
				files = copyCertsOut(ctx, oldEngine, c.ID, composeCaddyStore)
			}
		}
	}
	return files
}

func readCertTree(base string) []certFile {
	var files []certFile
	for _, dir := range voiceCertDirs {
		_ = filepath.WalkDir(filepath.Join(base, dir), func(p string, d fs.DirEntry, err error) error {
			if err != nil {
				return nil
			}
			rel, _ := filepath.Rel(base, p)
			if d.IsDir() {
				files = append(files, certFile{name: filepath.ToSlash(rel), dir: true})
				return nil
			}
			if data, err := os.ReadFile(p); err == nil && d.Type().IsRegular() {
				files = append(files, certFile{name: filepath.ToSlash(rel), data: data})
			}
			return nil
		})
	}
	return files
}

func writeCertTree(base string, files []certFile) error {
	if err := os.MkdirAll(base, 0o700); err != nil {
		return err
	}
	for _, f := range files {
		name := filepath.FromSlash(f.name)
		if !filepath.IsLocal(name) {
			continue
		}
		p := filepath.Join(base, name)
		if f.dir {
			if err := os.MkdirAll(p, 0o700); err != nil {
				return err
			}
			continue
		}
		if err := os.MkdirAll(filepath.Dir(p), 0o700); err != nil {
			return err
		}
		if err := os.WriteFile(p, f.data, 0o600); err != nil {
			return err
		}
	}
	return nil
}

const (
	voiceCertsKeepFor = 7 * 24 * time.Hour
	keptOwnerFile     = "owner"
)

var keptVoiceCertsRoot = func() string {
	record := instance.RecordPath(instance.OwnScope())
	if record == "" {
		return ""
	}
	return filepath.Join(filepath.Dir(record), "voice-certs")
}

func certHost(name string) string {
	parts := strings.Split(name, "/")
	if len(parts) < 3 || parts[0] != "certificates" {
		return ""
	}
	return parts[2]
}

func storeHost(host string) bool {
	return host != "" && filepath.IsLocal(host) && !strings.ContainsAny(host, `/\~`)
}

func certHosts(files []certFile) []string {
	var hosts []string
	for _, f := range files {
		if h := certHost(f.name); !f.dir && storeHost(h) && !slices.Contains(hosts, h) {
			hosts = append(hosts, h)
		}
	}
	slices.Sort(hosts)
	return hosts
}

func certsFor(files []certFile, host string) []certFile {
	var out []certFile
	for _, f := range files {
		h := certHost(f.name)
		if h == host || h == "" && (f.dir || !strings.HasPrefix(f.name, "certificates/")) {
			out = append(out, f)
		}
	}
	return out
}

func swapCertTree(dir string, files []certFile) error {
	if err := os.MkdirAll(filepath.Dir(dir), 0o700); err != nil {
		return err
	}
	next, old := dir+"~new", dir+"~old"
	if err := os.RemoveAll(next); err != nil {
		return err
	}
	if err := writeCertTree(next, files); err != nil {
		_ = os.RemoveAll(next)
		return err
	}
	if err := os.RemoveAll(old); err != nil {
		return err
	}
	if err := os.Rename(dir, old); err != nil && !errors.Is(err, fs.ErrNotExist) {
		return err
	}
	if err := os.Rename(next, dir); err != nil {
		return err
	}
	return os.RemoveAll(old)
}

func pruneKeptVoiceCerts(root string) {
	entries, _ := os.ReadDir(root)
	for _, entry := range entries {
		if info, err := entry.Info(); err == nil && time.Since(info.ModTime()) > voiceCertsKeepFor {
			_ = os.RemoveAll(filepath.Join(root, entry.Name()))
		}
	}
}

func lockKeptVoiceCerts(ctx context.Context, root string) (*instance.Lock, error) {
	return instance.WaitLock(ctx, root+".lock")
}

func keepVoiceCerts(ctx context.Context, files []certFile) ([]string, error) {
	root := keptVoiceCertsRoot()
	if root == "" {
		return nil, nil
	}
	lock, err := lockKeptVoiceCerts(ctx, root)
	if err != nil {
		return nil, err
	}
	defer lock.Release()
	pruneKeptVoiceCerts(root)
	var kept []string
	for _, host := range certHosts(files) {
		if err := swapCertTree(filepath.Join(root, host), certsFor(files, host)); err != nil {
			return kept, err
		}
		kept = append(kept, host)
	}
	return kept, nil
}

func keptVoiceCerts(ctx context.Context, host string) ([]certFile, error) {
	root := keptVoiceCertsRoot()
	if root == "" || !storeHost(host) {
		return nil, nil
	}
	lock, err := lockKeptVoiceCerts(ctx, root)
	if err != nil {
		return nil, err
	}
	defer lock.Release()
	pruneKeptVoiceCerts(root)
	dir := filepath.Join(root, host)
	if files := readCertTree(dir); len(files) > 0 {
		return files, nil
	}
	return readCertTree(dir + "~old"), nil
}

func keptHostsOf(root, owner string) []string {
	var hosts []string
	entries, _ := os.ReadDir(root)
	for _, entry := range entries {
		host := strings.TrimSuffix(strings.TrimSuffix(entry.Name(), "~old"), "~new")
		data, err := os.ReadFile(filepath.Join(root, entry.Name(), keptOwnerFile))
		if err == nil && string(data) == owner && storeHost(host) && !slices.Contains(hosts, host) {
			hosts = append(hosts, host)
		}
	}
	return hosts
}

func keptAnyVoiceCerts(root string) bool {
	entries, err := os.ReadDir(root)
	return err == nil && len(entries) > 0
}

func keptForMachine(ctx context.Context, inst *instance.Instance, e *engine.Engine) bool {
	root := keptVoiceCertsRoot()
	if root == "" || !keptAnyVoiceCerts(root) {
		return false
	}
	if len(keptHostsOf(root, inst.Dir)) > 0 {
		return true
	}
	for _, host := range certHosts(exportVoiceCerts(ctx, inst, e)) {
		for _, dir := range []string{host, host + "~old"} {
			if _, err := os.Stat(filepath.Join(root, dir)); err == nil {
				return true
			}
		}
	}
	return false
}

func dropKeptVoiceCerts(ctx context.Context, hosts ...string) error {
	return dropKept(ctx, "", hosts)
}

func dropKept(ctx context.Context, owner string, hosts []string) error {
	root := keptVoiceCertsRoot()
	if root == "" || owner == "" && len(hosts) == 0 {
		return nil
	}
	if _, err := os.Stat(root); errors.Is(err, fs.ErrNotExist) {
		return nil
	}
	lock, err := lockKeptVoiceCerts(ctx, root)
	if err != nil {
		return err
	}
	defer lock.Release()
	if owner != "" {
		hosts = append(hosts, keptHostsOf(root, owner)...)
	}
	var errs []error
	for _, host := range hosts {
		if storeHost(host) {
			dir := filepath.Join(root, host)
			errs = append(errs, os.RemoveAll(dir), os.RemoveAll(dir+"~old"), os.RemoveAll(dir+"~new"))
		}
	}
	return errors.Join(errs...)
}

func keepMachineCerts(ctx context.Context, app *App, e *engine.Engine, inst *instance.Instance) {
	files := exportVoiceCerts(ctx, inst, e)
	kept, err := keepVoiceCerts(ctx, append(files, certFile{name: keptOwnerFile, data: []byte(inst.Dir)}))
	if err != nil {
		app.UI.Detail("keeping the certificates: %v", err)
	}
	if len(kept) > 0 {
		app.UI.Info("Kept the certificate for %s in %s for 7 days, so a join with the same hostname reuses it. Delete that folder if this machine won't join again.", ui.JoinAnd(kept), keptVoiceCertsRoot())
	}
}

func dropMachineCerts(ctx context.Context, app *App, e *engine.Engine, inst *instance.Instance) {
	if root := keptVoiceCertsRoot(); root == "" || !keptAnyVoiceCerts(root) {
		return
	}
	if err := dropKept(ctx, inst.Dir, certHosts(exportVoiceCerts(ctx, inst, e))); err != nil {
		app.UI.Detail("deleting the kept certificates: %v", err)
	}
}

func copyCertsOut(ctx context.Context, e *engine.Engine, name, store string) []certFile {
	var files []certFile
	for _, dir := range voiceCertDirs {
		rc, err := e.ReadSingleTar(ctx, name, store+"/"+dir)
		if err != nil {
			continue
		}
		files, _ = readCertTar(rc, files)
		rc.Close()
	}
	return files
}

func importNativeVoiceCerts(ctx context.Context, inst *instance.Instance, files []certFile) error {
	if len(files) == 0 {
		return nil
	}
	if err := native.EnsureUser(ctx); err != nil {
		return err
	}
	u, err := user.Lookup(native.ServiceUser)
	if err != nil {
		return err
	}
	uid, _ := strconv.Atoi(u.Uid)
	gid, _ := strconv.Atoi(u.Gid)
	root := native.New(inst).Root()
	base := filepath.Join(root, voiceCaddyStore)
	for _, dir := range []string{root, filepath.Dir(base), base} {
		if err := os.MkdirAll(dir, 0o700); err != nil {
			return err
		}
		if err := os.Chown(dir, uid, gid); err != nil {
			return err
		}
	}
	for _, f := range files {
		p := filepath.Join(base, filepath.FromSlash(f.name))
		if f.dir {
			err = os.MkdirAll(p, 0o700)
		} else if err = os.MkdirAll(filepath.Dir(p), 0o700); err == nil {
			err = os.WriteFile(p, f.data, 0o600)
		}
		if err == nil {
			err = os.Chown(p, uid, gid)
		}
		if err != nil {
			return err
		}
	}
	return nil
}

func containerCertSeed(e *engine.Engine, files []certFile) func(context.Context) error {
	if len(files) == 0 {
		return nil
	}
	return func(ctx context.Context) error {
		var b bytes.Buffer
		tw := tar.NewWriter(&b)
		for _, dir := range []string{"edge", voiceCaddyStore} {
			if err := tw.WriteHeader(&tar.Header{Name: dir + "/", Typeflag: tar.TypeDir, Mode: 0o700}); err != nil {
				return err
			}
		}
		for _, f := range files {
			name := voiceCaddyStore + "/" + f.name
			if f.dir {
				if err := tw.WriteHeader(&tar.Header{Name: name + "/", Typeflag: tar.TypeDir, Mode: 0o700}); err != nil {
					return err
				}
				continue
			}
			if err := tw.WriteHeader(&tar.Header{Name: name, Typeflag: tar.TypeReg, Mode: 0o600, Size: int64(len(f.data))}); err != nil {
				return err
			}
			if _, err := tw.Write(f.data); err != nil {
				return err
			}
		}
		if err := tw.Close(); err != nil {
			return err
		}
		return e.WriteSingleTar(ctx, rt.VoiceContainer, rt.ContainerData, &b)
	}
}
