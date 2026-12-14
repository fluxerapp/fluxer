// SPDX-License-Identifier: AGPL-3.0-or-later

package backup

import (
	"archive/tar"
	"bufio"
	"bytes"
	"cmp"
	"context"
	"crypto/rand"
	"encoding/hex"
	"errors"
	"fmt"
	"io"
	"maps"
	"net"
	"net/url"
	"os"
	"path/filepath"
	"slices"
	"strconv"
	"strings"
	"time"

	"github.com/compose-spec/compose-go/v2/types"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/deploy"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/envfile"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/host"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/release"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/settings"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
)

const (
	postgresService = "postgres"
	maxLinkDepth    = 8
	diskHeadroomPct = 110
)

var ErrNeverStarted = errors.New("backup: Fluxer has never run and has no data yet")

type CreateOptions struct {
	Reason   string
	Scope    string
	Skip     []string
	Sizes    *Sizes
	Progress func(stage string)
	OnEvent  func(engine.Event)
}

type MissingDataError struct {
	Volume string
}

func (e *MissingDataError) Error() string {
	return fmt.Sprintf("backup: no database data found in volume %s or a bind mount", e.Volume)
}

type DiskError struct {
	Dir       string
	Need      uint64
	Available uint64
}

func (e *DiskError) Error() string {
	return fmt.Sprintf("backup: %s needs %d bytes and has %d", e.Dir, e.Need, e.Available)
}

type DumpError struct {
	Output string
	Err    error
}

func (e *DumpError) Error() string {
	if e.Err != nil {
		return "backup: pg_dump failed: " + e.Err.Error()
	}
	return "backup: pg_dump output has no PGDMP header"
}

func (e *DumpError) Unwrap() error { return e.Err }

func Create(ctx context.Context, inst *instance.Instance, p *engine.Project, opts CreateOptions) (*Info, error) {
	progress := opts.Progress
	if progress == nil {
		progress = func(string) {}
	}
	dir := inst.BackupDir()
	if err := os.MkdirAll(dir, 0o700); err != nil {
		return nil, err
	}
	os.Chmod(dir, 0o700)
	removePartials(dir)

	now := time.Now().UTC().Truncate(time.Second)
	final, err := newPath(dir, inst.Domain(), now)
	if err != nil {
		return nil, err
	}
	partial := final + partialSuffix

	m := &Manifest{
		Project:   inst.Project(),
		Domain:    inst.Domain(),
		CreatedAt: now,
		Reason:    opts.Reason,
		Volumes:   []string{},
	}
	if inst.State != nil {
		m.Release = inst.State.Release
	}
	values := instanceValues(inst)
	model := projectModel(ctx, inst, p)
	bundledDB := bundledDatabase(values, model)
	if !bundledDB {
		m.Skipped = append(m.Skipped, SkippedDatabase)
	}
	dump := bundledDB && !slices.Contains(opts.Skip, PartDatabase)
	if bundledDB && !dump {
		addOmitted(m, PartDatabase)
	}
	volumes, err := volumesToCopy(ctx, inst, values, p, model, m, opts.Scope, opts.Skip, true)
	if err != nil {
		return nil, err
	}
	if bundledDB && len(volumes) == 0 {
		have, err := p.Engine.Volumes(ctx, p.Name)
		if err != nil {
			return nil, err
		}
		if _, ok := dataVolume(model, p.Name, have, "postgres-data"); !ok {
			if ps, err := p.PS(ctx); err == nil && len(ps) > 0 {
				return nil, &MissingDataError{Volume: p.Name + "_postgres-data"}
			}
			return nil, ErrNeverStarted
		}
	}
	running, err := runningServices(ctx, p)
	if err != nil {
		return nil, err
	}
	image, err := helperImage(ctx, inst, p, model)
	if err != nil {
		return nil, err
	}
	if opts.Sizes != nil {
		if err := NeedSpace(dir, opts.Sizes.Need); err != nil {
			return nil, err
		}
	} else if err := checkDisk(ctx, p, image, dir, volumes, dump); err != nil {
		return nil, err
	}

	w, err := createArchive(partial)
	if err != nil {
		return nil, err
	}
	ok := false
	defer func() {
		if !ok {
			w.abort()
		}
	}()

	progress(StageFiles)
	if err := addInstanceFiles(w, inst); err != nil {
		return nil, err
	}

	if dump {
		progress(StageDatabase)
		if !slices.Contains(running, postgresService) {
			if len(volumes) == 0 {
				defer p.Stop(context.WithoutCancel(ctx), postgresService)
			}
			if err := startPostgres(ctx, p); err != nil {
				return nil, err
			}
		}
		if err := addDump(ctx, w, p, final+".dump"+partialSuffix); err != nil {
			return nil, err
		}
		m.Database = dumpName
	}

	if len(volumes) > 0 {
		spool := final + ".vol" + partialSuffix
		if err := copyVolumes(ctx, w, p, image, volumes, running, spool, progress, opts.OnEvent); err != nil {
			return nil, err
		}
		for _, v := range volumes {
			m.Volumes = append(m.Volumes, v.short)
		}
	}

	if err := w.finish(m); err != nil {
		return nil, err
	}
	if err := os.Rename(partial, final); err != nil {
		return nil, err
	}
	ok = true
	syncDir(dir)
	fi, err := os.Stat(final)
	if err != nil {
		return nil, err
	}
	return infoFor(final, m, fi.Size()), nil
}

func syncDir(dir string) {
	d, err := os.Open(dir)
	if err != nil {
		return
	}
	d.Sync()
	d.Close()
}

func instanceValues(inst *instance.Instance) map[string]string {
	if inst.State == nil {
		return map[string]string{}
	}
	values, err := inst.Environment()
	if err != nil {
		return map[string]string{}
	}
	return values
}

func ExternalData(inst *instance.Instance) (database, uploads bool) {
	values := instanceValues(inst)
	return externalPostgres(values), externalUploads(inst, values)
}

func ExternalPostgresURL(inst *instance.Instance) string {
	values := instanceValues(inst)
	if !externalPostgres(values) {
		return ""
	}
	if raw := values["FLUXER_POSTGRES_URL"]; raw != "" {
		return raw
	}
	host := values["FLUXER_POSTGRES_HOST"]
	if port := values["FLUXER_POSTGRES_PORT"]; port != "" {
		host = net.JoinHostPort(host, port)
	}
	u := url.URL{Scheme: "postgres", Host: host, Path: "/" + cmp.Or(values["FLUXER_POSTGRES_DATABASE"], "fluxer")}
	user := cmp.Or(values["FLUXER_POSTGRES_USERNAME"], "fluxer")
	if pw := cmp.Or(values["FLUXER_POSTGRES_PASSWORD"], values["POSTGRES_PASSWORD"]); pw != "" {
		u.User = url.UserPassword(user, pw)
	} else {
		u.User = url.User(user)
	}
	if ssl := strings.ToLower(values["FLUXER_POSTGRES_SSL"]); ssl == "true" || ssl == "1" || ssl == "require" {
		u.RawQuery = "sslmode=require"
	}
	return u.String()
}

func externalPostgres(values map[string]string) bool {
	if h := values["FLUXER_POSTGRES_HOST"]; h != "" && h != postgresService {
		return true
	}
	if raw := values["FLUXER_POSTGRES_URL"]; raw != "" {
		u, err := url.Parse(raw)
		return err != nil || u.Hostname() != postgresService
	}
	return false
}

func bundledDatabase(values map[string]string, model *types.Project) bool {
	if externalPostgres(values) {
		return false
	}
	if model == nil {
		return true
	}
	_, ok := model.Services[postgresService]
	return ok
}

func externalUploads(inst *instance.Instance, values map[string]string) bool {
	if inst.State != nil && inst.State.Settings[settings.StorageEndpoint] != "" {
		return true
	}
	for _, raw := range s3Endpoints(inst, values) {
		u, err := url.Parse(raw)
		if err != nil || u.Hostname() != "seaweedfs" {
			return true
		}
	}
	return false
}

func s3Endpoints(inst *instance.Instance, values map[string]string) []string {
	var out []string
	add := func(v string) {
		if v = strings.TrimSpace(v); v != "" {
			out = append(out, v)
		}
	}
	add(values["FLUXER_S3_ENDPOINT"])
	if inst.State != nil {
		add(inst.State.Settings["FLUXER_S3_ENDPOINT"])
	}
	if f, err := envfile.Load(inst.Path(instance.EnvFileName)); err == nil {
		add(f.Map()["FLUXER_S3_ENDPOINT"])
	}
	return out
}

func composeUploads(model *types.Project) bool {
	if model == nil {
		return false
	}
	for _, name := range []string{"api", "worker"} {
		svc, ok := model.Services[name]
		if !ok {
			continue
		}
		if v := svc.Environment["FLUXER_S3_ENDPOINT"]; v != nil && strings.TrimSpace(*v) != "" {
			u, err := url.Parse(strings.TrimSpace(*v))
			return err != nil || u.Hostname() != "seaweedfs"
		}
	}
	return false
}

type volumeRef struct {
	short string
	full  string
	bind  string
	label string
}

func (v volumeRef) mount(target string, readOnly bool) engine.Mount {
	return engine.Mount{Volume: v.full, Bind: v.bind, Target: target, ReadOnly: readOnly, SELinux: v.label}
}

func dataVolume(model *types.Project, project string, have []engine.Volume, short string) (volumeRef, bool) {
	if bind, label := boundData(model, short); bind != "" {
		return volumeRef{short: short, bind: bind, label: label}, true
	}
	if full, ok := findVolume(have, project, short); ok {
		return volumeRef{short: short, full: full}, true
	}
	return volumeRef{}, false
}

func boundData(model *types.Project, short string) (string, string) {
	dm, ok := stack.DataMounts[short]
	if !ok || model == nil {
		return "", ""
	}
	for _, v := range model.Services[dm.Service].Volumes {
		if v.Type == types.VolumeTypeBind && v.Target == dm.Target && v.Source != "" {
			label := ""
			if v.Bind != nil {
				label = v.Bind.SELinux
			}
			return v.Source, label
		}
	}
	return "", ""
}

func volumesToCopy(ctx context.Context, inst *instance.Instance, values map[string]string, p *engine.Project, model *types.Project, m *Manifest, scope string, skip []string, mark bool) ([]volumeRef, error) {
	have, err := p.Engine.Volumes(ctx, p.Name)
	if err != nil {
		return nil, err
	}
	definition := ""
	if scope == ScopeWithoutUploads {
		definition = uploadsDefinition(inst)
	}
	var chosen map[string]string
	if inst.State != nil {
		chosen = inst.State.Settings
	}
	return pickVolumes(model, p.Name, have, chosen, externalUploads(inst, values) || composeUploads(model), scope, definition, skip, mark, m), nil
}

func pickVolumes(model *types.Project, project string, have []engine.Volume, chosen map[string]string, skipUploads bool, scope, definition string, skip []string, mark bool, m *Manifest) []volumeRef {
	if skipUploads {
		m.Skipped = append(m.Skipped, SkippedUploads)
	}
	uploads := stack.UploadsVolume(chosen)
	left := stack.SkippedVolumes(chosen)
	var out []volumeRef
	for _, short := range stack.BackupVolumes {
		v, ok := dataVolume(model, project, have, short)
		if slices.Contains(left, short) {
			if ok {
				m.Left = append(m.Left, short)
			}
			continue
		}
		if short == uploads && ok && !skipUploads && scope == ScopeWithoutUploads && definition != "" {
			if ref := uploadsRef(v, have, mark); ref != nil {
				ref.Short = uploadsShort(short)
				ref.Definition = definition
				m.Scope, m.Uploads = ScopeWithoutUploads, ref
				continue
			}
		}
		if skipUploads && short == uploads {
			continue
		}
		if ok && slices.Contains(skip, PartOfVolume(short)) {
			addOmitted(m, PartOfVolume(short))
			continue
		}
		if ok {
			out = append(out, v)
		}
	}
	return out
}

func uploadsShort(short string) string {
	if short == stack.SeaweedFSVolume {
		return ""
	}
	return short
}

const uploadsIDFile = ".rexctl-uploads-id"

func uploadsRef(v volumeRef, have []engine.Volume, mark bool) *UploadsRef {
	if v.bind != "" {
		ino, ok := fileInode(v.bind)
		if !ok {
			return nil
		}
		id, err := bindID(v.bind, mark)
		if err != nil || (mark && id == "") {
			return nil
		}
		return &UploadsRef{Bind: v.bind, ID: id, Inode: ino}
	}
	ref := &UploadsRef{Volume: v.full}
	for _, h := range have {
		if h.Name == v.full {
			ref.CreatedAt = h.CreatedAt
		}
	}
	return ref
}

func UploadsDefinition(set *stack.Set, st *instance.State) string {
	if stack.FilesystemStorage(st.Settings) {
		overlay, err := stack.ReadFile(set, stack.OverlayFiles[stack.OverlayFilesystemStore])
		if err != nil {
			return ""
		}
		return stack.Hash([]byte(stack.ObjectsVolume + "\n" + stack.ObjectsLayout + "\n" + string(overlay)))
	}
	services := stack.UploadsServices(st.Settings)
	refs := maps.Clone(st.Images.Refs)
	for _, svc := range services {
		delete(refs, svc)
	}
	def, err := stack.ServicesDefinition(set, stack.OverlaysFor(st.Settings), refs, services...)
	if err != nil {
		return ""
	}
	return stack.Hash([]byte(settings.ImageRef(st.Settings, refs, "seaweedfs") + "\n" + def))
}

func uploadsDefinition(inst *instance.Instance) string {
	if inst == nil || inst.State == nil {
		return ""
	}
	set, err := release.LoadSet(inst, inst.State.Release)
	if err != nil {
		if set, err = inst.Set(); err != nil {
			return ""
		}
	}
	return UploadsDefinition(set, inst.State)
}

func bindID(dir string, create bool) (string, error) {
	path := filepath.Join(dir, uploadsIDFile)
	data, err := os.ReadFile(path)
	if err == nil && strings.TrimSpace(string(data)) != "" {
		return strings.TrimSpace(string(data)), nil
	}
	if err != nil && !errors.Is(err, os.ErrNotExist) {
		return "", err
	}
	if !create {
		return "", nil
	}
	raw := make([]byte, 16)
	if _, err := rand.Read(raw); err != nil {
		return "", err
	}
	id := hex.EncodeToString(raw)
	if err := envfile.WriteFileAtomic(path, []byte(id+"\n"), false); err != nil {
		return "", err
	}
	return id, nil
}

func findVolume(vols []engine.Volume, project, short string) (string, bool) {
	for _, v := range vols {
		if v.Labels["com.docker.compose.volume"] == short && (v.Project == "" || v.Project == project) {
			return v.Name, true
		}
	}
	for _, v := range vols {
		if v.Name == project+"_"+short {
			return v.Name, true
		}
	}
	return "", false
}

const stagingDir = ".staging"

var helperServices = []string{postgresService, "valkey", "nats"}

func helperImage(ctx context.Context, inst *instance.Instance, p *engine.Project, model *types.Project) (string, error) {
	cs, _ := p.PS(ctx)
	for _, svc := range helperServices {
		if model != nil {
			if _, off := model.DisabledServices[svc]; off {
				continue
			}
			if img := model.Services[svc].Image; img != "" {
				return img, nil
			}
		}
		for _, c := range cs {
			if c.Service == svc && c.Image != "" {
				return c.Image, nil
			}
		}
		if inst.State != nil {
			if img := inst.State.Images.Refs[svc]; img != "" {
				return img, nil
			}
		}
	}
	return "", errors.New("backup: no image to run the copy with")
}

func helper(ctx context.Context, p *engine.Project, image string, mounts []engine.Mount, stdin io.Reader, stdout io.Writer, entrypoint string, args ...string) error {
	var stderr bytes.Buffer
	err := p.Helper(ctx, engine.HelperOptions{
		Image:      image,
		Entrypoint: []string{entrypoint},
		Command:    args,
		Mounts:     mounts,
		Stdin:      stdin,
		Stdout:     stdout,
		Stderr:     &stderr,
	})
	if err != nil {
		return &HelperError{Output: strings.TrimSpace(stderr.String()), Err: err}
	}
	return nil
}

type HelperError struct {
	Output string
	Err    error
}

func (e *HelperError) Error() string {
	if e.Output == "" {
		return e.Err.Error()
	}
	return e.Err.Error() + ": " + e.Output
}

func (e *HelperError) Unwrap() error { return e.Err }

type Sizes struct {
	Need    uint64
	Volumes uint64
	Restore uint64
}

func Estimate(ctx context.Context, inst *instance.Instance, p *engine.Project, scope string) (uint64, error) {
	sz, err := Measure(ctx, inst, p, scope, nil)
	return sz.Need, err
}

func Measure(ctx context.Context, inst *instance.Instance, p *engine.Project, scope string, skip []string) (Sizes, error) {
	values := instanceValues(inst)
	model := projectModel(ctx, inst, p)
	volumes, err := volumesToCopy(ctx, inst, values, p, model, &Manifest{}, scope, skip, false)
	if err != nil {
		return Sizes{}, err
	}
	var vol uint64
	if len(volumes) > 0 {
		image, err := helperImage(ctx, inst, p, model)
		if err != nil {
			return Sizes{}, err
		}
		kb, err := volumesSize(ctx, p, image, volumes)
		if err != nil {
			return Sizes{}, err
		}
		vol = kb * 1024
	}
	var db uint64
	if bundledDatabase(values, model) && !slices.Contains(skip, PartDatabase) {
		db = databaseSize(ctx, p)
	}
	return Sizes{Need: backupDiskNeed(db, vol), Volumes: vol, Restore: db + vol}, nil
}

func projectModel(ctx context.Context, inst *instance.Instance, p *engine.Project) *types.Project {
	if p.Model != nil {
		return p.Model
	}
	if loaded, err := deploy.Load(ctx, inst, p.Engine); err == nil {
		return loaded.Model
	}
	return nil
}

func checkDisk(ctx context.Context, p *engine.Project, image, dir string, volumes []volumeRef, bundledDB bool) error {
	free, err := FreeSpace(dir)
	if err != nil {
		return err
	}
	need, err := diskNeed(ctx, p, image, volumes, bundledDB)
	if err != nil {
		return err
	}
	if free < need {
		return &DiskError{Dir: dir, Need: need, Available: free}
	}
	return nil
}

func diskNeed(ctx context.Context, p *engine.Project, image string, volumes []volumeRef, bundledDB bool) (uint64, error) {
	var db uint64
	if bundledDB {
		db = databaseSize(ctx, p)
	}
	var vol uint64
	if len(volumes) > 0 {
		kb, err := volumesSize(ctx, p, image, volumes)
		if err != nil {
			return 0, err
		}
		vol = kb * 1024
	}
	return backupDiskNeed(db, vol), nil
}

func backupDiskNeed(db, vol uint64) uint64 {
	return (db + vol*2) * diskHeadroomPct / 100
}

func volumesSize(ctx context.Context, p *engine.Project, image string, volumes []volumeRef) (uint64, error) {
	var mounts []engine.Mount
	var paths []string
	for i, v := range volumes {
		mp := "/v/" + strconv.Itoa(i)
		mounts = append(mounts, v.mount(mp, true))
		paths = append(paths, mp)
	}
	var out bytes.Buffer
	if err := helper(ctx, p, image, mounts, nil, &out, "sh", append([]string{"-c", sizeScript, "sh"}, paths...)...); err != nil {
		return 0, fmt.Errorf("backup: measuring volumes: %w", err)
	}
	var kb uint64
	sc := bufio.NewScanner(&out)
	for sc.Scan() {
		fields := strings.Fields(sc.Text())
		if len(fields) == 0 {
			continue
		}
		n, err := strconv.ParseUint(fields[0], 10, 64)
		if err == nil {
			kb += n
		}
	}
	return kb, nil
}

func inPostgres(ctx context.Context, p *engine.Project, o engine.ExecOptions, script string) error {
	err := p.Exec(ctx, postgresService, engine.ExecOptions{}, "sh", "-c", "exit 0")
	switch {
	case err == nil:
		return p.Exec(ctx, postgresService, o, "sh", "-c", script)
	case !engine.ExecRefused(err):
		return err
	}
	return p.Beside(ctx, postgresService, engine.HelperOptions{
		Entrypoint: []string{"sh", "-c", script},
		Env:        []string{"PGHOST=127.0.0.1"},
		Stdin:      o.Stdin,
		Stdout:     o.Stdout,
		Stderr:     o.Stderr,
	})
}

func databaseSize(ctx context.Context, p *engine.Project) uint64 {
	var out bytes.Buffer
	err := inPostgres(ctx, p, engine.ExecOptions{Stdout: &out, KillOnCancel: true},
		`exec psql -X -tA -U "$POSTGRES_USER" -d "$POSTGRES_DB" -c 'select pg_database_size(current_database())'`)
	if err != nil {
		return 0
	}
	n, err := strconv.ParseUint(strings.TrimSpace(out.String()), 10, 64)
	if err != nil {
		return 0
	}
	return n
}

func isArchiveName(name string) bool {
	return strings.HasSuffix(strings.ToLower(name), extension)
}

func instanceFiles(dir string) ([]string, error) {
	ents, err := os.ReadDir(dir)
	if err != nil {
		return nil, err
	}
	var out []string
	for _, e := range ents {
		name := e.Name()
		if e.IsDir() || name == instance.EnvFileName || strings.HasPrefix(name, "recovery-kit-") || strings.HasSuffix(name, partialSuffix) || isArchiveName(name) {
			continue
		}
		fi, err := os.Stat(filepath.Join(dir, name))
		if err != nil || !fi.Mode().IsRegular() {
			continue
		}
		out = append(out, name)
	}
	return out, nil
}

func addInstanceFiles(w *archiveWriter, inst *instance.Instance) error {
	dir := inst.Dir
	names, err := instanceFiles(dir)
	if err != nil {
		return err
	}
	for _, name := range names {
		if err := addFile(w, filepath.Join(dir, name), filesPrefix+name, 0o644); err != nil {
			return err
		}
	}
	state := filepath.Join(dir, instance.StateDirName, instance.StateFileName)
	if _, err := os.Stat(state); err == nil {
		if err := addFile(w, state, filesPrefix+instance.StateDirName+"/"+instance.StateFileName, 0o600); err != nil {
			return err
		}
	}
	for _, sub := range []string{instance.CertsDir, instance.CADir, instance.CaddyDropInDir, stack.GeneratedDir} {
		if err := addTree(w, filepath.Join(dir, filepath.FromSlash(sub)), filesPrefix+sub, 0); err != nil {
			return err
		}
	}
	if inst.State != nil && inst.State.Release != "" {
		rel := release.Dir(inst, inst.State.Release)
		name, err := filepath.Rel(dir, rel)
		if err != nil || !filepath.IsLocal(name) {
			return nil
		}
		return addTree(w, rel, filesPrefix+filepath.ToSlash(name), 0)
	}
	return nil
}

func addFile(w *archiveWriter, src, name string, mode int64) error {
	f, err := os.Open(src)
	if err != nil {
		return err
	}
	defer f.Close()
	fi, err := f.Stat()
	if err != nil {
		return err
	}
	if mode == 0 {
		mode = int64(fi.Mode().Perm())
	}
	return w.add(&tar.Header{Name: name, Mode: mode, Size: fi.Size(), ModTime: fi.ModTime(), Typeflag: tar.TypeReg}, f)
}

func addTree(w *archiveWriter, src, name string, depth int) error {
	fi, err := os.Stat(src)
	if errors.Is(err, os.ErrNotExist) {
		return nil
	}
	if err != nil {
		return err
	}
	if fi.Mode().IsRegular() {
		return addFile(w, src, name, 0)
	}
	if !fi.IsDir() || depth > maxLinkDepth {
		return nil
	}
	if err := w.add(&tar.Header{Name: name + "/", Mode: int64(fi.Mode().Perm()), ModTime: fi.ModTime(), Typeflag: tar.TypeDir}, nil); err != nil {
		return err
	}
	ents, err := os.ReadDir(src)
	if err != nil {
		return err
	}
	for _, e := range ents {
		if err := addTree(w, filepath.Join(src, e.Name()), name+"/"+e.Name(), depth+1); err != nil {
			return err
		}
	}
	return nil
}

func runningServices(ctx context.Context, p *engine.Project) ([]string, error) {
	ps, err := p.PS(ctx)
	if err != nil {
		return nil, err
	}
	seen := map[string]bool{}
	own := p.Services()
	for _, c := range ps {
		if c.State == "running" && c.Service != "" && (own == nil || slices.Contains(own, c.Service)) {
			seen[c.Service] = true
		}
	}
	return slices.Sorted(maps.Keys(seen)), nil
}

func addDump(ctx context.Context, w *archiveWriter, p *engine.Project, spool string) error {
	f, err := os.OpenFile(spool, os.O_CREATE|os.O_TRUNC|os.O_RDWR, 0o600)
	if err != nil {
		return err
	}
	defer os.Remove(spool)
	defer f.Close()
	var stderr bytes.Buffer
	err = inPostgres(ctx, p, engine.ExecOptions{Stdout: f, Stderr: &stderr, KillOnCancel: true},
		`exec pg_dump -U "$POSTGRES_USER" -d "$POSTGRES_DB" --format=custom`)
	if err != nil {
		return &DumpError{Output: strings.TrimSpace(stderr.String()), Err: err}
	}
	head := make([]byte, 5)
	if _, err := f.ReadAt(head, 0); err != nil || string(head) != "PGDMP" {
		return &DumpError{Output: strings.TrimSpace(stderr.String())}
	}
	fi, err := f.Stat()
	if err != nil {
		return err
	}
	if _, err := f.Seek(0, io.SeekStart); err != nil {
		return err
	}
	return w.add(&tar.Header{Name: dumpName, Mode: 0o600, Size: fi.Size(), ModTime: time.Now(), Typeflag: tar.TypeReg}, f)
}

type InterruptedError struct {
	Restarted bool
	Err       error
}

func (e *InterruptedError) Error() string { return "backup: interrupted" }

func (e *InterruptedError) Unwrap() error { return e.Err }

func restartServices(ctx context.Context, p *engine.Project, running []string, onEvent func(engine.Event)) error {
	err := p.StartWatched(ctx, onEvent, running...)
	if err == nil {
		return nil
	}
	for _, svc := range running {
		if serr := p.Start(ctx, svc); serr != nil {
			return err
		}
	}
	return nil
}

type CompressError struct {
	Err error
}

func (e *CompressError) Error() string { return "backup: compressing the backup: " + e.Err.Error() }

func (e *CompressError) Unwrap() error { return e.Err }

func copyVolumes(ctx context.Context, w *archiveWriter, p *engine.Project, image string, volumes []volumeRef, running []string, spool string, progress func(string), onEvent func(engine.Event)) error {
	if err := spoolVolumes(ctx, spool, p, image, volumes, running, progress, onEvent); err != nil {
		return err
	}
	defer os.Remove(spool)
	if err := ctx.Err(); err != nil {
		return &InterruptedError{Restarted: true, Err: err}
	}
	progress(StageCompressing)
	return compressSpool(ctx, w, spool)
}

func spoolVolumes(ctx context.Context, spoolPath string, p *engine.Project, image string, volumes []volumeRef, running []string, progress func(string), onEvent func(engine.Event)) (err error) {
	progress(StageStopping)
	spool, serr := createSpool(spoolPath)
	if serr != nil {
		return serr
	}
	defer func() {
		if len(running) == 0 {
			return
		}
		progress(StageStarting)
		if serr := restartServices(context.WithoutCancel(ctx), p, running, onEvent); serr != nil {
			if err == nil || ctx.Err() != nil {
				err = serr
			}
			return
		}
		if ctx.Err() != nil {
			err = &InterruptedError{Restarted: true, Err: ctx.Err()}
		}
	}()
	if err := p.Stop(context.WithoutCancel(ctx)); err != nil {
		spool.abort()
		return err
	}
	if err := ctx.Err(); err != nil {
		spool.abort()
		return err
	}
	progress(StageVolumes)
	for _, v := range volumes {
		if err := copyVolume(ctx, spool, p, image, v); err != nil {
			spool.abort()
			return err
		}
	}
	if err := spool.finish(); err != nil {
		spool.abort()
		return err
	}
	return nil
}

func compressSpool(ctx context.Context, w *archiveWriter, spoolPath string) error {
	f, err := os.Open(spoolPath)
	if err != nil {
		return &CompressError{Err: err}
	}
	defer f.Close()
	tr := tar.NewReader(bufio.NewReaderSize(f, 1<<20))
	for {
		if err := ctx.Err(); err != nil {
			return &InterruptedError{Restarted: true, Err: err}
		}
		hdr, err := tr.Next()
		if errors.Is(err, io.EOF) {
			return nil
		}
		if err != nil {
			return &CompressError{Err: err}
		}
		if err := w.add(hdr, tr); err != nil {
			return &CompressError{Err: err}
		}
	}
}

var (
	volumeTarScript = `b=$(find /data ` + host.FindPrune() + ` -type f -exec stat -c '%i %s' {} + | awk '!seen[$1]++ { t += $2 } END { print t + 0 }') || exit 1
tar -cf - -C /data ` + host.ExcludeArgs() + ` . || exit 1
echo "rexctl-bytes $b" >&2`
	objectsTarScript = `b=$(find /data -path /data/` + stagingDir + ` -prune -o ` + host.FindPrune() + ` -type f -exec stat -c '%i %s' {} + | awk '!seen[$1]++ { t += $2 } END { print t + 0 }') || exit 1
tar -cf - -C /data --exclude=./` + stagingDir + ` ` + host.ExcludeArgs() + ` . || exit 1
echo "rexctl-bytes $b" >&2`
	sizeScript = `for d; do find "$d" ` + host.FindPrune() + ` -type f -exec stat -c '%d:%i %s' {} + || exit 1; done | awk '!seen[$1]++ { t += $2 } END { printf "%d\n", t / 1024 }'`
)

func tarScript(short string) string {
	if short == stack.ObjectsVolume {
		return objectsTarScript
	}
	return volumeTarScript
}

func copyVolume(ctx context.Context, spool *volumeSpool, p *engine.Project, image string, v volumeRef) error {
	ctx, cancel := context.WithCancel(ctx)
	defer cancel()
	pr, pw := io.Pipe()
	var stderr bytes.Buffer
	done := make(chan error, 1)
	go func() {
		err := p.Helper(ctx, engine.HelperOptions{
			Image:      image,
			Entrypoint: []string{"sh", "-c"},
			Command:    []string{tarScript(v.short)},
			Mounts:     []engine.Mount{v.mount("/data", true)},
			Stdout:     pw,
			Stderr:     &stderr,
		})
		pw.CloseWithError(err)
		done <- err
	}()
	copied, werr := relayVolume(spool, v.short, tar.NewReader(pr))
	if werr != nil {
		cancel()
		pr.CloseWithError(werr)
	} else {
		io.Copy(io.Discard, pr)
	}
	rerr := <-done
	var stalled *engine.Error
	if errors.Is(rerr, engine.ErrHelperStalled) && errors.As(rerr, &stalled) {
		return fmt.Errorf("backup: copying %s: %w", v.short, stalled.Err)
	}
	if werr != nil {
		return werr
	}
	out := strings.TrimSpace(stderr.String())
	if rerr != nil {
		return fmt.Errorf("backup: copying %s: %w: %s", v.short, rerr, out)
	}
	want, ok := measuredBytes(out)
	if !ok {
		return fmt.Errorf("backup: copying %s: the copy didn't report its size: %s", v.short, out)
	}
	if copied != want {
		return fmt.Errorf("backup: copying %s: copied %d bytes of %d", v.short, copied, want)
	}
	return nil
}

func measuredBytes(stderr string) (int64, bool) {
	lines := strings.Split(stderr, "\n")
	for i := len(lines) - 1; i >= 0; i-- {
		if rest, ok := strings.CutPrefix(strings.TrimSpace(lines[i]), "rexctl-bytes "); ok {
			n, err := strconv.ParseInt(strings.TrimSpace(rest), 10, 64)
			return n, err == nil
		}
	}
	return 0, false
}

func relayVolume(spool *volumeSpool, short string, tr *tar.Reader) (int64, error) {
	var copied int64
	for {
		hdr, err := tr.Next()
		if errors.Is(err, io.EOF) {
			return copied, nil
		}
		if err != nil {
			return copied, err
		}
		inner := strings.TrimPrefix(strings.TrimPrefix(hdr.Name, "./"), "/")
		inner = strings.TrimSuffix(inner, "/")
		if uploadsVolume(short) && inner == uploadsIDFile && hdr.Typeflag == tar.TypeReg {
			copied += hdr.Size
			continue
		}
		name := volumesPrefix + short
		if inner != "" && inner != "." {
			name += "/" + inner
		}
		out := &tar.Header{
			Name:     name,
			Typeflag: hdr.Typeflag,
			Mode:     hdr.Mode,
			Uid:      hdr.Uid,
			Gid:      hdr.Gid,
			Uname:    hdr.Uname,
			Gname:    hdr.Gname,
			ModTime:  hdr.ModTime,
			Devmajor: hdr.Devmajor,
			Devminor: hdr.Devminor,
		}
		switch hdr.Typeflag {
		case tar.TypeReg:
			out.Size = hdr.Size
			copied += hdr.Size
		case tar.TypeDir:
			out.Name += "/"
		case tar.TypeSymlink:
			out.Linkname = hdr.Linkname
		case tar.TypeLink:
			target := strings.TrimPrefix(strings.TrimPrefix(hdr.Linkname, "./"), "/")
			out.Linkname = volumesPrefix + short + "/" + target
		case tar.TypeChar, tar.TypeBlock, tar.TypeFifo:
		default:
			continue
		}
		if err := spool.add(out, tr); err != nil {
			return copied, err
		}
	}
}
