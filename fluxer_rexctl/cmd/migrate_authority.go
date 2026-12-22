// SPDX-License-Identifier: AGPL-3.0-or-later

package cmd

import (
	"archive/tar"
	"bytes"
	"context"
	"encoding/pem"
	"errors"
	"fmt"
	"io"
	"io/fs"
	"os"
	"path"
	"path/filepath"
	"slices"
	"strings"
	"time"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/native"
	rt "github.com/fluxerapp/fluxer/fluxer_rexctl/internal/runtime"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

const (
	oldEdgeService  = "edge"
	oldEdgeData     = "/data/"
	edgeFilesLimit  = 64 << 20
	authorityWait   = 30 * time.Second
	oldAuthorityCmd = migrateCommand + " --old-authority"
)

type edgeFile struct {
	name string
	dir  bool
	mode fs.FileMode
	data []byte
}

type edgeFiles []edgeFile

func keptEdgePath(name string) bool {
	parts := strings.SplitN(name, "/", 3)
	return len(parts) >= 2 && parts[0] == rt.EdgeCaddyDir && slices.Contains(rt.EdgeKept, parts[1]) && filepath.IsLocal(name)
}

func readEdgeFiles(r io.Reader) (edgeFiles, error) {
	tr := tar.NewReader(r)
	var out edgeFiles
	var total int64
	for {
		hdr, err := tr.Next()
		if errors.Is(err, io.EOF) {
			return out, nil
		}
		if err != nil {
			return nil, err
		}
		name := path.Clean(strings.TrimPrefix(hdr.Name, "./"))
		if !keptEdgePath(name) {
			continue
		}
		f := edgeFile{name: name, mode: hdr.FileInfo().Mode().Perm()}
		switch hdr.Typeflag {
		case tar.TypeDir:
			f.dir = true
		case tar.TypeReg:
			if total += hdr.Size; total > edgeFilesLimit {
				return nil, fmt.Errorf("the edge's certificates take more than %s", ui.Bytes(edgeFilesLimit))
			}
			if f.data, err = io.ReadAll(tr); err != nil {
				return nil, err
			}
		default:
			continue
		}
		out = append(out, f)
	}
}

func (f edgeFiles) root() []byte {
	for _, e := range f {
		if e.name == rootCertPath && !e.dir {
			return e.data
		}
	}
	return nil
}

func (f edgeFiles) tarball() ([]byte, error) {
	var b bytes.Buffer
	tw := tar.NewWriter(&b)
	now := time.Now()
	for _, e := range f {
		hdr := &tar.Header{Name: e.name, Mode: int64(e.mode), Size: int64(len(e.data)), ModTime: now, Typeflag: tar.TypeReg}
		if e.dir {
			hdr.Name, hdr.Typeflag, hdr.Size = e.name+"/", tar.TypeDir, 0
		}
		if err := tw.WriteHeader(hdr); err != nil {
			return nil, err
		}
		if _, err := tw.Write(e.data); err != nil {
			return nil, err
		}
	}
	if err := tw.Close(); err != nil {
		return nil, err
	}
	return b.Bytes(), nil
}

func (f edgeFiles) writeTo(dir string, uid, gid int) error {
	if err := os.MkdirAll(dir, 0o700); err != nil {
		return err
	}
	root, err := os.OpenRoot(dir)
	if err != nil {
		return err
	}
	defer root.Close()
	own := func(name string) error {
		if uid < 0 {
			return nil
		}
		return root.Lchown(name, uid, gid)
	}
	if err := own("."); err != nil {
		return err
	}
	for _, k := range rt.EdgeKept {
		if err := root.RemoveAll(rt.EdgeCaddyDir + "/" + k); err != nil {
			return err
		}
	}
	if err := root.MkdirAll(rt.EdgeCaddyDir, 0o700); err != nil {
		return err
	}
	if err := own(rt.EdgeCaddyDir); err != nil {
		return err
	}
	for _, e := range f {
		name := filepath.FromSlash(e.name)
		if err := root.MkdirAll(filepath.Dir(name), 0o700); err != nil {
			return err
		}
		if e.dir {
			if err := root.MkdirAll(name, e.mode|0o700); err != nil {
				return err
			}
		} else if err := root.WriteFile(name, e.data, e.mode); err != nil {
			return err
		}
		if err := root.Chmod(name, e.mode); err != nil {
			return err
		}
	}
	if uid < 0 {
		return nil
	}
	for _, k := range rt.EdgeKept {
		err := fs.WalkDir(root.FS(), rt.EdgeCaddyDir+"/"+k, func(p string, _ fs.DirEntry, err error) error {
			if errors.Is(err, fs.ErrNotExist) {
				return nil
			}
			if err != nil {
				return err
			}
			return own(p)
		})
		if err != nil {
			return err
		}
	}
	return nil
}

func oldEdgeFiles(ctx context.Context, p *engine.Project) (edgeFiles, error) {
	cs, err := p.PS(ctx)
	if err != nil {
		return nil, err
	}
	i := slices.IndexFunc(cs, func(c engine.Container) bool { return c.Service == oldEdgeService })
	if i < 0 {
		return nil, nil
	}
	content, err := p.Engine.ReadSingleTar(ctx, cs[i].Name, oldEdgeData+rt.EdgeCaddyDir)
	if errors.Is(err, engine.ErrNoFile) {
		return nil, nil
	}
	if err != nil {
		return nil, err
	}
	defer content.Close()
	return readEdgeFiles(content)
}

func putEdgeFiles(ctx context.Context, app *App, inst *instance.Instance, files edgeFiles) error {
	if rt.KindOf(inst) == rt.Native {
		dir, _ := native.New(inst).DataDir("edge-data")
		uid, gid := -1, -1
		if euid() == 0 {
			var err error
			if uid, gid, err = native.ServiceIDs(); err != nil {
				return err
			}
		}
		return files.writeTo(dir, uid, gid)
	}
	r, err := app.Runtime(ctx, inst)
	if err != nil {
		return err
	}
	content, err := files.tarball()
	if err != nil {
		return err
	}
	return rt.PutEdgeData(ctx, r, bytes.NewReader(content))
}

func currentRoot(ctx context.Context, app *App, inst *instance.Instance) ([]byte, error) {
	if rt.KindOf(inst) == rt.Native {
		dir, _ := native.New(inst).DataDir("edge-data")
		return os.ReadFile(filepath.Join(dir, rootCertPath))
	}
	r, err := app.Runtime(ctx, inst)
	if err != nil {
		return nil, err
	}
	return rt.ReadEdgeFile(ctx, r, rootCertPath)
}

func rootFingerprint(data []byte) string {
	block, _ := pem.Decode(data)
	if block == nil || block.Type != "CERTIFICATE" {
		return ""
	}
	return fingerprint(block.Bytes)
}

func (t *moveBase) keepEdgeFiles(ctx context.Context, target *instance.Instance) error {
	if t.live == nil {
		return nil
	}
	err := t.app.UI.Step(ctx, "Copying the edge's certificates", func(ctx context.Context, s *ui.Step) error {
		files, err := oldEdgeFiles(ctx, t.live)
		if err != nil {
			return err
		}
		if len(files) == 0 {
			s.Done("The old edge had no certificates to copy.")
			return nil
		}
		if err := putEdgeFiles(ctx, t.app, target, files); err != nil {
			return err
		}
		if fp := rootFingerprint(files.root()); fp != "" {
			s.Done("Copied the edge's certificates and its local authority, whose root certificate has the SHA-256 fingerprint %s.", fp)
			return nil
		}
		s.Done("Copied the edge's certificates.")
		return nil
	})
	if err != nil {
		return ui.Wrap(err, "Couldn't copy the certificates and local authority of the old edge into "+t.dir+".", "Run "+migrateCommand+" --verbose to see why.")
	}
	return nil
}

type oldAuthority struct {
	moved, old *instance.Instance
	files      edgeFiles
	was, now   string
	nowErr     error
}

func findOldAuthority(ctx context.Context, app *App, inst *instance.Instance) (*oldAuthority, error) {
	moved, old, err := movedPair(inst)
	if err != nil {
		return nil, err
	}
	if old == nil {
		return nil, ui.Refused(fmt.Sprintf("The old instance in %s is gone, and its local authority went with it.", moved.State.MovedFrom.Dir), "Run rexctl status to check this instance.")
	}
	e, err := app.Engine(ctx, old)
	if err != nil {
		return nil, err
	}
	files, err := oldEdgeFiles(ctx, e.Named(old.Project(), old.Dir))
	if err != nil {
		return nil, rt.ContainerError(err, "Couldn't copy the local authority out of the old edge in "+old.Dir+".")
	}
	a := &oldAuthority{moved: moved, old: old, files: files, was: rootFingerprint(files.root())}
	data, err := currentRoot(ctx, app, moved)
	switch {
	case err == nil:
		a.now = rootFingerprint(data)
	case !errors.Is(err, fs.ErrNotExist):
		a.nowErr = err
	}
	return a, nil
}

func runOldAuthority(ctx context.Context, app *App, inst *instance.Instance, dryRun bool) error {
	moved, _, err := movedPair(inst)
	if err != nil {
		return err
	}
	if !dryRun && euid() != 0 && (rt.KindOf(moved) == rt.Native || rootOwned(moved)) {
		return ui.Refused("Bringing back the old local authority needs root.", "Run "+sudoAgain(moved.Dir)+".")
	}
	a, err := findOldAuthority(ctx, app, inst)
	if err != nil {
		return err
	}
	if a.was == "" {
		return ui.Refused(fmt.Sprintf("The old edge in %s has no local authority, so there's nothing to bring back.", a.old.Dir), "Run rexctl doctor --dir "+shellWord(a.moved.Dir)+" to check the certificate Fluxer uses now.")
	}
	if a.was == a.now {
		app.UI.OK("Fluxer already uses the local authority of the old containers. Its root certificate has the SHA-256 fingerprint %s.", a.was)
		return nil
	}
	now := a.now
	switch {
	case a.nowErr != nil:
		app.UI.Detail("reading the root certificate Fluxer uses now: %v", a.nowErr)
		now = "rexctl couldn't open it"
	case now == "":
		now = "none yet"
	}
	app.UI.Info("The old containers in %s signed certificates with a different local authority from the one Fluxer uses now.", a.old.Dir)
	app.UI.KV(ui.KV{Key: "Old root", Value: a.was}, ui.KV{Key: "Root now", Value: now})
	app.UI.Info("rexctl copies the old authority and the old edge's certificates into %s and restarts the edge. Devices that trust the old root certificate then trust this instance again. Devices where you installed the root certificate from after the move need the old one again.", a.moved.Dir)
	if dryRun {
		app.UI.Info("Dry run. Nothing changed.")
		return nil
	}
	ok, err := app.UI.Confirm("Bring back the old local authority?", false)
	if err != nil {
		return err
	}
	if !ok {
		app.UI.Info("Nothing changed.")
		return nil
	}
	ejected := a.moved.State.Ejected != nil
	err = app.Locked(ctx, a.moved, func() error {
		return app.UI.Step(ctx, "Bringing back the old local authority", func(ctx context.Context, s *ui.Step) error {
			if err := putEdgeFiles(ctx, app, a.moved, a.files); err != nil {
				return err
			}
			if ejected || a.moved.State.Stopped {
				s.Done("Copied the old local authority into %s.", a.moved.Dir)
				return nil
			}
			r, err := app.Runtime(ctx, a.moved)
			if err != nil {
				return err
			}
			if err := r.Restart(ctx, s, []string{oldEdgeService}); err != nil {
				return err
			}
			s.Done("Brought back the old local authority and restarted the edge.")
			return nil
		})
	})
	if err != nil {
		return ui.Wrap(err, "Couldn't bring back the old local authority.", "Run "+oldAuthorityCmd+" --verbose to see why.")
	}
	switch {
	case ejected:
		app.UI.Info("Restart Fluxer with %s restart in %s so the edge uses the old authority.", instance.ComposeTool(a.moved.State.Engine.Kind), a.moved.Dir)
	case a.moved.State.Stopped:
		app.UI.Info("Fluxer uses the old authority once you start it with %s.", runThere(a.moved.Dir, "start"))
	default:
		rootCertCard(app.UI, saveRootCert(ctx, app, a.moved, authorityWait), a.moved.Origin())
	}
	return nil
}
