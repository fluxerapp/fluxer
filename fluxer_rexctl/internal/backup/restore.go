// SPDX-License-Identifier: AGPL-3.0-or-later

package backup

import (
	"archive/tar"
	"bytes"
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"maps"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"time"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/deploy"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/envfile"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/host"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/native"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/release"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
)

const postgresReadyTimeout = 3 * time.Minute

var errStop = errors.New("backup: stop")

var ErrArchiveReplaced = errors.New("backup: the backup is in a folder the restore replaces")

var ErrUploadsNotHere = errors.New("backup: the uploads this backup belongs with aren't on this machine")

type UploadsNotHereError struct {
	Why string
}

func (e *UploadsNotHereError) Error() string { return ErrUploadsNotHere.Error() + ": " + e.Why }

func (e *UploadsNotHereError) Unwrap() error { return ErrUploadsNotHere }

type RestoreOptions struct {
	Progress func(stage string)
	OnEvent  func(engine.Event)
	Adopted  func(*instance.Instance)
}

type ProjectInUseError struct {
	Project string
	Dir     string
}

func (e *ProjectInUseError) Error() string {
	return fmt.Sprintf("backup: project %s is in use by %s", e.Project, e.Dir)
}

type RestoreError struct {
	Part   string
	Output string
	Err    error
}

func (e *RestoreError) Error() string {
	return fmt.Sprintf("backup: restoring %s: %v", e.Part, e.Err)
}

func (e *RestoreError) Unwrap() error { return e.Err }

type PullError struct {
	Err error
}

func (e *PullError) Error() string {
	return fmt.Sprintf("backup: downloading images: %v", e.Err)
}

func (e *PullError) Unwrap() error { return e.Err }

const DiskReserve = 1_000_000_000

type RestoreSpaceError struct {
	Dir       string
	Need      uint64
	Available uint64
}

func (e *RestoreSpaceError) Error() string {
	return fmt.Sprintf("backup: restoring needs %d bytes in %s and %d are free", e.Need, e.Dir, e.Available)
}

func restoreDataNeed(m *Manifest) uint64 {
	var n uint64
	for _, en := range m.Entries {
		n += uint64(max(en.Size, 0))
		if m.Database != "" && en.Path == m.Database {
			n += uint64(max(en.Size, 0))
		}
	}
	return n
}

type restoreNeed struct {
	path string
	need uint64
}

func checkRestoreSpace(stores engine.Roots, dir string, pull, data uint64) error {
	var disks []restoreNeed
	for _, want := range []restoreNeed{{stores.Data, data}, {stores.Images, pull}, {dir, 0}} {
		if want.path == "" {
			continue
		}
		i := slices.IndexFunc(disks, func(d restoreNeed) bool { return sameDisk(d.path, want.path) })
		if i >= 0 {
			disks[i].need += want.need
			continue
		}
		disks = append(disks, want)
	}
	for _, d := range disks {
		if err := needFree(d.path, d.need+DiskReserve); err != nil {
			return err
		}
	}
	return nil
}

func needFree(path string, need uint64) error {
	free, err := FreeSpace(path)
	if err != nil {
		return err
	}
	if free >= need {
		return nil
	}
	return &RestoreSpaceError{Dir: path, Need: need, Available: free}
}

func sameDisk(a, b string) bool {
	x, errX := host.DiskID(a)
	y, errY := host.DiskID(b)
	if errX != nil || errY != nil {
		return a == b
	}
	return x == y
}

func Restore(ctx context.Context, path, dir string, e *engine.Engine, opts RestoreOptions) (*instance.Instance, error) {
	progress := opts.Progress
	if progress == nil {
		progress = func(string) {}
	}
	progress(StageVerifying)
	m, err := Verify(path)
	if err != nil {
		return nil, err
	}
	dir, err = filepath.Abs(dir)
	if err != nil {
		return nil, err
	}
	source, err := os.Stat(path)
	if err != nil {
		return nil, err
	}
	if inReplacedFolder(path, dir) {
		return nil, fmt.Errorf("%w: %s", ErrArchiveReplaced, path)
	}
	existing, err := instance.Find(dir)
	if err != nil && !errors.Is(err, instance.ErrNotFound) {
		return nil, err
	}
	if err := CheckUploadsInPlace(ctx, dir, existing, e, m); err != nil {
		return nil, err
	}
	if err := checkProjectFree(ctx, e, m.Project, dir); err != nil {
		return nil, err
	}
	var data uint64
	if existing == nil {
		data = restoreDataNeed(m)
	}

	progress(StagePulling)
	if err := pullFromBackup(ctx, path, dir, e, m, data, opts.OnEvent); err != nil {
		return nil, err
	}

	progress(StageClearing)
	stale, err := clearForRestore(ctx, dir, source, existing, e, m)
	if err != nil {
		return nil, err
	}

	progress(StageFiles)
	if err := os.MkdirAll(dir, 0o755); err != nil {
		return nil, err
	}
	if err := extractInstance(path, dir); err != nil {
		return nil, err
	}
	inst, err := instance.Find(dir)
	if err != nil {
		return nil, err
	}
	keepBackupNotes(inst, existing, path)
	if err := adoptRestored(inst, e, opts.Adopted); err != nil {
		return nil, err
	}
	for _, d := range []string{inst.StateDir(), inst.BackupDir()} {
		if err := os.MkdirAll(d, 0o700); err != nil {
			return nil, err
		}
		if err := envfile.RestrictToOwner(d); err != nil {
			return nil, err
		}
	}

	p, err := deploy.Load(ctx, inst, e)
	if err != nil {
		return nil, &RestoreError{Part: "containers", Err: err}
	}
	if err := down(ctx, p, m); err != nil {
		return nil, err
	}
	if err := p.Create(ctx); err != nil {
		return nil, &RestoreError{Part: "containers", Err: err}
	}

	vols, err := e.Volumes(ctx, p.Name)
	if err != nil {
		return nil, err
	}
	image, err := helperImage(ctx, inst, p, p.Model)
	if err != nil {
		return nil, err
	}
	if m.Database != "" {
		progress(StageDatabase)
		if v, ok := dataVolume(p.Model, p.Name, vols, "postgres-data"); ok && v.bind != "" {
			if err := helper(ctx, p, image, []engine.Mount{v.mount("/data", false)}, nil, io.Discard, "sh", "-c", clearDataScript); err != nil {
				return nil, &RestoreError{Part: "database", Err: err}
			}
		}
		if err := startPostgres(ctx, p); err != nil {
			return nil, err
		}
	}
	if err := restoreData(ctx, path, p, image, m, vols, "", progress); err != nil {
		return nil, err
	}

	progress(StageStarting)
	if _, err := deploy.Apply(ctx, inst, e, deploy.ApplyOptions{}); err != nil {
		return nil, err
	}
	if err := os.Remove(restoreMarkerPath(dir)); err != nil && !errors.Is(err, os.ErrNotExist) {
		return nil, err
	}
	removeStaleImages(ctx, p, stale)
	return inst, nil
}

func clearForRestore(ctx context.Context, dir string, source os.FileInfo, existing *instance.Instance, e *engine.Engine, m *Manifest) ([]string, error) {
	if existing == nil {
		return nil, nil
	}
	var stale []string
	if existing.State != nil {
		stale = slices.Collect(maps.Values(existing.State.Images.Refs))
	}
	stale = append(stale, release.KeptImages(existing)...)
	if m.WithoutUploads() {
		if err := writeRestoreMarker(dir, m, e); err != nil {
			return nil, err
		}
	}
	if err := down(ctx, e.Named(existing.Project(), existing.Dir), m); err != nil {
		return nil, err
	}
	if err := clearInstanceFiles(dir, source); err != nil {
		return nil, err
	}
	return stale, nil
}

func down(ctx context.Context, p *engine.Project, m *Manifest) error {
	if keep := keptVolumes(m); len(keep) > 0 {
		return p.DownKeeping(ctx, keep...)
	}
	return p.Down(ctx, true)
}

const restoreMarkerName = "restoring-without-uploads.json"

type restoreMarker struct {
	Project string             `json:"project"`
	Domain  string             `json:"domain"`
	Engine  instance.EngineRef `json:"engine"`
	Uploads UploadsRef         `json:"uploads"`
}

func restoreMarkerPath(dir string) string {
	return filepath.Join(dir, instance.StateDirName, restoreMarkerName)
}

func writeRestoreMarker(dir string, m *Manifest, e *engine.Engine) error {
	data, err := json.Marshal(restoreMarker{Project: m.Project, Domain: m.Domain, Engine: instance.EngineRef{Kind: string(e.Kind), Host: e.Host, ID: e.ID}, Uploads: *m.Uploads})
	if err != nil {
		return err
	}
	if err := os.MkdirAll(filepath.Dir(restoreMarkerPath(dir)), 0o700); err != nil {
		return err
	}
	return envfile.WriteFileAtomic(restoreMarkerPath(dir), data, true)
}

func ResumesRestore(dir string, m *Manifest) bool {
	mk := readRestoreMarker(dir)
	return mk != nil && m.Uploads != nil && mk.Project == m.Project && mk.Domain == m.Domain && mk.Uploads == *m.Uploads
}

func readRestoreMarker(dir string) *restoreMarker {
	if dir == "" {
		return nil
	}
	data, err := os.ReadFile(restoreMarkerPath(dir))
	if err != nil {
		return nil
	}
	var mk restoreMarker
	if json.Unmarshal(data, &mk) != nil {
		return nil
	}
	return &mk
}

func keptVolumes(m *Manifest) []string {
	out := slices.Clone(m.Left)
	if m.WithoutUploads() {
		out = append(out, m.Uploads.VolumeShort())
	}
	for _, part := range m.Omitted {
		out = append(out, composePartVolumes[part]...)
	}
	return out
}

func CheckUploadsInPlace(ctx context.Context, dir string, existing *instance.Instance, e *engine.Engine, m *Manifest) error {
	if existing != nil {
		if err := os.Remove(restoreMarkerPath(dir)); err != nil && !errors.Is(err, os.ErrNotExist) {
			return err
		}
	}
	if !m.WithoutUploads() {
		return nil
	}
	var vols []engine.Volume
	if m.Uploads != nil && m.Uploads.Bind == "" && e != nil && (existing != nil || ResumesRestore(dir, m)) {
		var err error
		if vols, err = e.Volumes(ctx, m.Project); err != nil {
			return err
		}
	}
	return uploadsInPlace(dir, existing, e, vols, m)
}

func uploadsInPlace(dir string, existing *instance.Instance, e *engine.Engine, vols []engine.Volume, m *Manifest) error {
	refuse := func(why string) error { return &UploadsNotHereError{Why: why} }
	if existing == nil && ResumesRestore(dir, m) {
		mk := readRestoreMarker(dir)
		switch {
		case e == nil:
			return refuse("no engine to check the uploads on")
		case movesEngine(mk.Engine, e):
			return refuse("the restore moves the instance to another engine")
		}
		return uploadsIdentity(m.Uploads, vols)
	}
	switch {
	case existing == nil || existing.State == nil:
		return refuse("there is no instance here")
	case m.Project != existing.Project() || m.Domain != existing.Domain():
		return refuse(fmt.Sprintf("the backup is for %s and the instance here is %s", m.Domain, existing.Domain()))
	case e == nil:
		return refuse("no engine to check the uploads on")
	case movesEngine(existing.State.Engine, e):
		return refuse("the restore moves the instance to another engine")
	case m.Uploads == nil:
		return refuse("the backup doesn't record which uploads it belongs with")
	case m.Uploads.Definition == "" || m.Uploads.Definition != uploadsDefinition(existing):
		return refuse("the uploads here were written by another version of the uploads service")
	}
	return uploadsIdentity(m.Uploads, vols)
}

func uploadsIdentity(u *UploadsRef, vols []engine.Volume) error {
	refuse := func(why string) error { return &UploadsNotHereError{Why: why} }
	if u.Bind != "" {
		ino, ok := fileInode(u.Bind)
		if !ok {
			return refuse(u.Bind + " is missing")
		}
		id, err := bindID(u.Bind, false)
		if err != nil {
			return refuse("couldn't read " + filepath.Join(u.Bind, uploadsIDFile))
		}
		if u.ID == "" || id != u.ID || ino != u.Inode {
			return refuse(u.Bind + " was made again since the backup")
		}
		return nil
	}
	for _, v := range vols {
		if v.Name != u.Volume {
			continue
		}
		if v.CreatedAt != u.CreatedAt {
			return refuse("volume " + u.Volume + " was made again since the backup")
		}
		return nil
	}
	return refuse("volume " + u.Volume + " is missing")
}

func movesEngine(was instance.EngineRef, e *engine.Engine) bool {
	if was.Kind != "" && was.Kind != string(e.Kind) {
		return true
	}
	return was.ID != "" && e.ID != "" && was.ID != e.ID
}

func keepBackupNotes(inst, existing *instance.Instance, path string) {
	if inst.State == nil {
		return
	}
	if abs, err := filepath.Abs(path); err == nil {
		path = abs
	}
	inst.State.Restored = &instance.Restored{From: path}
	if existing == nil || existing.State == nil {
		return
	}
	if inst.State.MigrateBackup == "" {
		inst.State.MigrateBackup = existing.State.MigrateBackup
	}
	if inst.State.EnvKeys == nil || existing.State.EnvKeys == nil {
		inst.State.EnvKeys = nil
	} else {
		keys := append(slices.Clone(inst.State.EnvKeys), existing.State.EnvKeys...)
		slices.Sort(keys)
		inst.State.EnvKeys = slices.Compact(keys)
	}
	if r := existing.State.Restored; r != nil && samePath(r.From, path) {
		inst.State.Restored = r
	}
}

func adoptRestored(inst *instance.Instance, e *engine.Engine, adopted func(*instance.Instance)) error {
	st := inst.State
	if st == nil {
		return fmt.Errorf("%w: no state in the backup", ErrDamaged)
	}
	st.Engine = instance.EngineRef{Kind: string(e.Kind), Host: e.Host, ID: e.ID}
	st.Stopped = false
	st.Installing = false
	st.Ejected = nil
	st.Upgrade = nil
	st.Pending = nil
	if prev := st.PreviousRelease; prev != "" {
		if _, err := os.Stat(inst.ReleaseDir(prev)); err != nil {
			st.PreviousRelease = ""
		}
	}
	if st.PreviousBackup != "" {
		if _, err := os.Stat(st.PreviousBackup); err != nil || st.PreviousRelease == "" {
			st.PreviousBackup = ""
		}
	}
	if adopted != nil {
		adopted(inst)
	}
	rendered, err := renderRestored(inst)
	if err != nil {
		return err
	}
	st.Rendered = rendered
	return inst.Save()
}

func renderRestored(inst *instance.Instance) (map[string]string, error) {
	st := inst.State
	if st.Release != stack.LegacyRelease {
		if set, err := release.LoadSet(inst, st.Release); err == nil {
			r, err := inst.Render(set, stack.OverlaysFor(st.Settings), st.Images.Refs)
			if err != nil {
				return nil, err
			}
			return r.Hashes, nil
		}
	}
	out := map[string]string{}
	for name := range st.Rendered {
		data, err := os.ReadFile(inst.Generated(name))
		if err != nil {
			continue
		}
		out[name] = stack.Hash(data)
	}
	return out, nil
}

func removeStaleImages(ctx context.Context, p *engine.Project, stale []string) {
	current := p.Images()
	var drop []string
	for _, r := range stale {
		if !slices.Contains(current, r) && !slices.Contains(drop, r) {
			drop = append(drop, r)
		}
	}
	if len(drop) > 0 {
		_ = p.Engine.RemoveImages(ctx, drop)
	}
}

func pullFromBackup(ctx context.Context, path, dir string, e *engine.Engine, m *Manifest, data uint64, onEvent func(engine.Event)) error {
	staging, err := os.MkdirTemp("", "rexctl-restore-")
	if err != nil {
		return err
	}
	defer os.RemoveAll(staging)
	if err := extractInstance(path, staging); err != nil {
		return err
	}
	inst, err := instance.Find(staging)
	if err != nil {
		return err
	}
	if inst.Project() != m.Project {
		return fmt.Errorf("%w: the backup's state is for project %s and its manifest is for %s", ErrDamaged, inst.Project(), m.Project)
	}
	p, err := deploy.Load(ctx, inst, e)
	if err != nil {
		return &PullError{Err: err}
	}
	if err := checkRestoreSpace(engine.Stores(dir, e, ""), dir, e.PullNeed(ctx, p.Images(), nil), data); err != nil {
		return err
	}
	if err := p.Pull(ctx, onEvent); err != nil {
		return &PullError{Err: err}
	}
	return nil
}

func checkProjectFree(ctx context.Context, e *engine.Engine, project, dir string) error {
	projects, err := e.Projects(ctx)
	if err != nil {
		return err
	}
	for _, pr := range projects {
		if pr.Name != project || pr.ConfigFiles == "" {
			continue
		}
		first, _, _ := strings.Cut(pr.ConfigFiles, ",")
		other := stack.ProjectDir(strings.TrimSpace(first))
		if !samePath(other, dir) {
			return &ProjectInUseError{Project: project, Dir: other}
		}
	}
	return nil
}

func samePath(a, b string) bool {
	ra, err1 := filepath.EvalSymlinks(a)
	rb, err2 := filepath.EvalSymlinks(b)
	if err1 == nil && err2 == nil {
		return ra == rb
	}
	return filepath.Clean(a) == filepath.Clean(b)
}

func replacedFolders(dir string) []string {
	return []string{
		filepath.Join(dir, instance.CertsDir),
		filepath.Join(dir, instance.CADir),
		filepath.Join(dir, instance.CaddyDropInDir),
		stack.GeneratedPath(dir),
		filepath.Join(dir, instance.StateDirName, instance.ReleasesDir),
		filepath.Join(dir, instance.StateDirName, instance.StateFileName),
	}
}

func inReplacedFolder(path, dir string) bool {
	abs, err := filepath.Abs(path)
	if err != nil {
		abs = path
	}
	for _, at := range []string{abs, instance.RealPath(path)} {
		for _, p := range replacedFolders(dir) {
			for _, folder := range []string{p, instance.RealPath(p)} {
				if rel, err := filepath.Rel(folder, at); err == nil && filepath.IsLocal(rel) {
					return true
				}
			}
		}
	}
	return false
}

func clearInstanceFiles(dir string, source os.FileInfo) error {
	names, err := instanceFiles(dir)
	if err != nil {
		return err
	}
	for _, name := range names {
		p := filepath.Join(dir, name)
		if fi, err := os.Stat(p); err == nil && source != nil && os.SameFile(fi, source) {
			continue
		}
		if err := os.Remove(p); err != nil && !errors.Is(err, os.ErrNotExist) {
			return err
		}
	}
	for _, p := range replacedFolders(dir) {
		if err := os.RemoveAll(p); err != nil {
			return err
		}
	}
	return nil
}

func extractFiles(path, dir string) error {
	source, err := os.Stat(path)
	if err != nil {
		return err
	}
	err = walkArchive(path, func(hdr *tar.Header, r io.Reader) error {
		if !strings.HasPrefix(hdr.Name, filesPrefix) {
			return errStop
		}
		rel := strings.TrimSuffix(strings.TrimPrefix(hdr.Name, filesPrefix), "/")
		if rel == "" {
			return nil
		}
		if !filepath.IsLocal(filepath.FromSlash(rel)) {
			return fmt.Errorf("%w: unsafe path %q", ErrDamaged, hdr.Name)
		}
		target := filepath.Join(dir, filepath.FromSlash(rel))
		switch hdr.Typeflag {
		case tar.TypeDir:
			return os.MkdirAll(target, dirMode(hdr.Mode))
		case tar.TypeReg:
			if isArchiveName(rel) && !strings.Contains(rel, "/") {
				return nil
			}
			if fi, err := os.Stat(target); err == nil && os.SameFile(fi, source) {
				return nil
			}
			if err := os.MkdirAll(filepath.Dir(target), 0o755); err != nil {
				return err
			}
			return writeFile(target, r, os.FileMode(hdr.Mode).Perm(), rel == instance.EnvFileName)
		}
		return nil
	})
	if errors.Is(err, errStop) {
		return nil
	}
	return err
}

const (
	nativeSecretsName = "secrets.env"
	maxStateSize      = 16 << 20
)

type NativeArchive struct {
	Native bool
	State  []byte
}

func FromNative(path string) (NativeArchive, error) {
	name := filesPrefix + instance.StateDirName + "/" + instance.StateFileName
	var out NativeArchive
	hasSecrets := false
	err := walkArchive(path, func(hdr *tar.Header, r io.Reader) error {
		if !strings.HasPrefix(hdr.Name, filesPrefix) {
			return errStop
		}
		hasSecrets = hasSecrets || hdr.Name == filesPrefix+nativeSecretsName
		if hdr.Name == name {
			data, err := io.ReadAll(io.LimitReader(r, maxStateSize+1))
			if err != nil {
				return err
			}
			if len(data) > maxStateSize {
				return fmt.Errorf("%w: %s is too large", ErrDamaged, hdr.Name)
			}
			out.State = data
		}
		return nil
	})
	if errors.Is(err, errStop) {
		err = nil
	}
	if err != nil {
		return out, err
	}
	if out.State == nil {
		out.Native = hasSecrets
		return out, nil
	}
	var st struct {
		Runtime string `json:"runtime"`
	}
	if err := json.Unmarshal(out.State, &st); err != nil {
		return out, fmt.Errorf("%w: %s: %v", ErrDamaged, name, err)
	}
	out.Native = st.Runtime == instance.RuntimeNative || st.Runtime == instance.RuntimeContainer
	return out, nil
}

func ExtractNativeFiles(path, dir string) error {
	err := walkArchive(path, func(hdr *tar.Header, r io.Reader) error {
		if !strings.HasPrefix(hdr.Name, filesPrefix) {
			return errStop
		}
		rel := strings.TrimSuffix(strings.TrimPrefix(hdr.Name, filesPrefix), "/")
		if rel == "" || !slices.ContainsFunc(native.InstanceFiles, func(f string) bool { return rel == f || strings.HasPrefix(rel, f+"/") }) {
			return nil
		}
		if !filepath.IsLocal(filepath.FromSlash(rel)) {
			return fmt.Errorf("%w: unsafe path %q", ErrDamaged, hdr.Name)
		}
		target := filepath.Join(dir, filepath.FromSlash(rel))
		switch hdr.Typeflag {
		case tar.TypeDir:
			return os.MkdirAll(target, dirMode(hdr.Mode))
		case tar.TypeReg:
			if err := os.MkdirAll(filepath.Dir(target), 0o700); err != nil {
				return err
			}
			return writeFile(target, r, os.FileMode(hdr.Mode).Perm(), false)
		}
		return nil
	})
	if errors.Is(err, errStop) {
		return nil
	}
	return err
}

func dirMode(mode int64) os.FileMode {
	m := os.FileMode(mode).Perm()
	if m == 0 {
		return 0o755
	}
	return m | 0o700
}

func writeFile(target string, r io.Reader, mode os.FileMode, private bool) error {
	if private {
		data, err := io.ReadAll(r)
		if err != nil {
			return err
		}
		return envfile.WriteFileAtomic(target, data, true)
	}
	if mode == 0 {
		mode = 0o644
	}
	tmp, err := os.CreateTemp(filepath.Dir(target), "."+filepath.Base(target)+".*")
	if err != nil {
		return err
	}
	name := tmp.Name()
	defer os.Remove(name)
	if _, err := io.Copy(tmp, r); err != nil {
		tmp.Close()
		return err
	}
	if err := tmp.Close(); err != nil {
		return err
	}
	if err := os.Chmod(name, mode); err != nil {
		return err
	}
	return os.Rename(name, target)
}

func startPostgres(ctx context.Context, p *engine.Project) error {
	if err := p.Start(ctx, postgresService); err != nil {
		return err
	}
	ctx, cancel := context.WithTimeout(ctx, postgresReadyTimeout)
	defer cancel()
	var stderr bytes.Buffer
	err := inPostgres(ctx, p, engine.ExecOptions{Stderr: &stderr, KillOnCancel: true},
		`until pg_isready -q -h 127.0.0.1 -U "$POSTGRES_USER" -d "$POSTGRES_DB"; do sleep 1; done`)
	if err != nil {
		return &RestoreError{Part: "database", Output: strings.TrimSpace(stderr.String()), Err: err}
	}
	return nil
}

type volumeSink struct {
	name string
	pw   *io.PipeWriter
	tw   *tar.Writer
	done chan error
	out  *bytes.Buffer
}

func RestoreVolume(ctx context.Context, path string, inst *instance.Instance, p *engine.Project, short string) error {
	m, err := ReadManifest(path)
	if err != nil {
		return err
	}
	if !slices.Contains(m.Volumes, short) {
		return fmt.Errorf("backup: %s isn't in the backup", short)
	}
	vols, err := p.Engine.Volumes(ctx, p.Name)
	if err != nil {
		return err
	}
	image, err := helperImage(ctx, inst, p, p.Model)
	if err != nil {
		return err
	}
	return restoreData(ctx, path, p, image, m, vols, short, func(string) {})
}

var clearDataScript = host.ClearScript("/data")

func ClearVolume(ctx context.Context, inst *instance.Instance, p *engine.Project, short string) error {
	vols, err := p.Engine.Volumes(ctx, p.Name)
	if err != nil {
		return err
	}
	v, ok := dataVolume(p.Model, p.Name, vols, short)
	if !ok {
		return nil
	}
	image, err := helperImage(ctx, inst, p, p.Model)
	if err != nil {
		return err
	}
	return helper(ctx, p, image, []engine.Mount{v.mount("/data", false)}, nil, io.Discard, "sh", "-c", clearDataScript)
}

func restoreData(ctx context.Context, path string, p *engine.Project, image string, m *Manifest, vols []engine.Volume, only string, progress func(string)) error {
	ctx, cancel := context.WithCancel(ctx)
	defer cancel()
	var sink *volumeSink
	uploadsBind := ""
	closeSink := func(failed error) error {
		if sink == nil {
			return failed
		}
		s := sink
		sink = nil
		if failed != nil {
			s.pw.CloseWithError(failed)
			<-s.done
			return failed
		}
		werr := s.tw.Close()
		s.pw.CloseWithError(werr)
		rerr := <-s.done
		if werr != nil {
			return werr
		}
		if rerr != nil {
			return &RestoreError{Part: s.name, Output: strings.TrimSpace(s.out.String()), Err: rerr}
		}
		return nil
	}
	openSink := func(short string) error {
		v, ok := dataVolume(p.Model, p.Name, vols, short)
		if !ok {
			return &RestoreError{Part: short, Err: errors.New("the volume wasn't created")}
		}
		if uploadsVolume(short) && v.bind != "" {
			uploadsBind = v.bind
		}
		pr, pw := io.Pipe()
		s := &volumeSink{name: short, pw: pw, tw: tar.NewWriter(pw), done: make(chan error, 1), out: &bytes.Buffer{}}
		go func() {
			err := p.Helper(ctx, engine.HelperOptions{
				Image:      image,
				Entrypoint: []string{"sh", "-c"},
				Command:    []string{clearDataScript + " && exec tar -xf - -C /data"},
				Mounts:     []engine.Mount{v.mount("/data", false)},
				Stdin:      pr,
				Stderr:     s.out,
			})
			if err == nil {
				io.Copy(io.Discard, pr)
			}
			pr.CloseWithError(err)
			s.done <- err
		}()
		sink = s
		return nil
	}
	volumesStarted := false
	err := walkArchive(path, func(hdr *tar.Header, r io.Reader) error {
		if hdr.Name == dumpName {
			if err := closeSink(nil); err != nil {
				return err
			}
			if only != "" {
				return nil
			}
			return restoreDump(ctx, p, r)
		}
		short, inner, ok := volumeOf(hdr.Name)
		if !ok || only != "" && short != only {
			return closeSink(nil)
		}
		if !slices.Contains(m.Volumes, short) {
			return fmt.Errorf("%w: %s isn't in the manifest", ErrDamaged, short)
		}
		if !volumesStarted {
			volumesStarted = true
			progress(StageVolumes)
		}
		if sink == nil || sink.name != short {
			if err := closeSink(nil); err != nil {
				return err
			}
			if err := openSink(short); err != nil {
				return err
			}
		}
		out := *hdr
		out.Name = "./" + inner
		if inner == "." {
			out.Name = "./"
		}
		if hdr.Typeflag == tar.TypeDir && !strings.HasSuffix(out.Name, "/") {
			out.Name += "/"
		}
		if hdr.Typeflag == tar.TypeLink {
			_, target, ok := volumeOf(hdr.Linkname)
			if !ok {
				return fmt.Errorf("%w: unsafe link %q", ErrDamaged, hdr.Linkname)
			}
			out.Linkname = "./" + target
		}
		out.PAXRecords = nil
		out.Format = tar.FormatPAX
		if err := sink.tw.WriteHeader(&out); err != nil {
			return err
		}
		if hdr.Typeflag == tar.TypeReg {
			if _, err := io.Copy(sink.tw, r); err != nil {
				return err
			}
		}
		return nil
	})
	if err != nil {
		err = closeSink(err)
	} else {
		err = closeSink(nil)
	}
	if uploadsBind != "" {
		if ferr := forgetUploadsID(uploadsBind); err == nil {
			err = ferr
		}
	}
	return err
}

func forgetUploadsID(bind string) error {
	if err := os.Remove(filepath.Join(bind, uploadsIDFile)); err != nil && !errors.Is(err, os.ErrNotExist) {
		return &RestoreError{Part: "uploads", Err: err}
	}
	return nil
}

func restoreDump(ctx context.Context, p *engine.Project, r io.Reader) error {
	var stderr bytes.Buffer
	err := inPostgres(ctx, p, engine.ExecOptions{Stdin: r, Stderr: &stderr, KillOnCancel: true},
		`exec pg_restore -U "$POSTGRES_USER" -d "$POSTGRES_DB" --exit-on-error --single-transaction`)
	if err != nil {
		return &RestoreError{Part: "database", Output: strings.TrimSpace(stderr.String()), Err: err}
	}
	return nil
}
