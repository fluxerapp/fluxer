// SPDX-License-Identifier: AGPL-3.0-or-later

package cmd

import (
	"archive/tar"
	"bytes"
	"cmp"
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

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/backup"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/deploy"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/migrate"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/native"
	rt "github.com/fluxerapp/fluxer/fluxer_rexctl/internal/runtime"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/settings"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

const (
	oldValkeyImage    = "docker.io/valkey/valkey:9.1-alpine@sha256:56729e68bdda139cbd3f6a2538683dc3523325fc5711ea1a379938f1b37893f0"
	oldSeaweedFSImage = "docker.io/chrislusf/seaweedfs:4.52@sha256:57877e32bb90073b37dc109b438ba66e84fd5ed9ced5f5c04f56444ef243ce59"
	oldValkeyPort     = "26379"
	oldS3Port         = "28333"
	oldReadyTimeout   = 3 * time.Minute
	oldDataTarget     = "/data"
)

var errWentBack = errors.New("restore: went back to the instance from before the restore")

type oldLayout struct {
	kv       bool
	storage  bool
	drop     []string
	settings map[string]string
	secrets  map[string]string
}

func oldLayoutOf(path string, m *backup.Manifest) (*oldLayout, error) {
	valkey := slices.Contains(m.Volumes, stack.ValkeyVolume)
	weed := slices.Contains(m.Volumes, stack.SeaweedFSVolume) && !slices.Contains(m.Volumes, stack.ObjectsVolume)
	if !valkey && !weed {
		return nil, nil
	}
	na, err := backup.FromNative(path)
	if err != nil {
		return nil, backupFileErr(path, err)
	}
	var st struct {
		Settings map[string]string `json:"settings"`
		Secrets  map[string]string `json:"secrets"`
	}
	if len(na.State) > 0 {
		if err := json.Unmarshal(na.State, &st); err != nil {
			return nil, backupFileErr(path, fmt.Errorf("%w: %v", backup.ErrDamaged, err))
		}
	}
	o := &oldLayout{settings: st.Settings, secrets: st.Secrets}
	if valkey {
		o.drop = append(o.drop, stack.ValkeyVolume)
		o.kv = !stack.KVPostgres(st.Settings) && strings.TrimSpace(st.Settings["FLUXER_KV_URL"]) == "" && !slices.Contains(m.Omitted, backup.PartValkey) && !slices.Contains(m.Omitted, backup.PartDatabase)
	}
	if slices.Contains(m.Volumes, stack.SeaweedFSVolume) {
		o.drop = append(o.drop, stack.SeaweedFSVolume)
		o.storage = weed && strings.TrimSpace(st.Settings[settings.StorageEndpoint]) == "" && !slices.Contains(m.Omitted, backup.PartUploads)
	}
	return o, nil
}

func (o *oldLayout) converts() bool { return o != nil && (o.kv || o.storage) }

func (o *oldLayout) keep(volume string) {
	o.drop = slices.DeleteFunc(o.drop, func(v string) bool { return v == volume })
	switch volume {
	case stack.ValkeyVolume:
		o.kv = false
	case stack.SeaweedFSVolume:
		o.storage = false
	}
}

func (o *oldLayout) what() string {
	switch {
	case o.kv && o.storage:
		return "Valkey and SeaweedFS"
	case o.kv:
		return "Valkey"
	}
	return "SeaweedFS"
}

func (o *oldLayout) sentence() string {
	if !o.converts() {
		return ""
	}
	parts := []string{}
	if o.kv {
		parts = append(parts, "the Valkey data moves into the Postgres database")
	}
	if o.storage {
		parts = append(parts, "uploads move out of SeaweedFS into plain files")
	}
	return fmt.Sprintf(" The backup comes from the older layout with %s, so rexctl converts it on the way in: %s.", o.what(), ui.JoinAnd(parts))
}

func (o *oldLayout) plan(app *App, engineName string) {
	if !o.converts() {
		return
	}
	items := []ui.PlanItem{{Verb: ui.PlanCreate, Text: "Start " + o.what() + " from the backup in short-lived containers", Detail: "on " + engineName}}
	items = append(items, ui.PlanItem{Verb: ui.PlanRun, Text: "Restore the rest of the backup"})
	if o.kv {
		items = append(items, ui.PlanItem{Verb: ui.PlanChange, Text: "Move the Valkey data into the Postgres database", Detail: "with the same checks as rexctl migrate"})
	}
	if o.storage {
		items = append(items, ui.PlanItem{Verb: ui.PlanChange, Text: "Copy uploads out of SeaweedFS into plain files", Detail: "with the same checks as rexctl migrate"})
	}
	items = append(items,
		ui.PlanItem{Verb: ui.PlanRemove, Text: "Remove the short-lived containers and their volumes"},
		ui.PlanItem{Verb: ui.PlanRun, Text: "Start Fluxer and check that it works", Detail: "if the conversion fails, rexctl puts the instance back as it was"},
	)
	app.UI.Plan("rexctl will do this", items...)
}

func (o *oldLayout) s3Env() []string {
	get := func(key, env, def string) string {
		return cmp.Or(strings.TrimSpace(o.settings[key]), strings.TrimSpace(o.settings[env]), strings.TrimSpace(o.secrets[env]), def)
	}
	env := map[string]string{
		"FLUXER_STORAGE_BACKEND":     settings.StorageS3,
		"FLUXER_S3_ENDPOINT":         "http://127.0.0.1:" + oldS3Port,
		"FLUXER_S3_PUBLIC_ENDPOINT":  "http://127.0.0.1:" + oldS3Port,
		"FLUXER_S3_FORCE_PATH_STYLE": "true",
		"FLUXER_S3_REGION":           get(settings.StorageRegion, "FLUXER_S3_REGION", "us-east-1"),
		"FLUXER_S3_ACCESS_KEY":       get(settings.StorageAccess, "FLUXER_S3_ACCESS_KEY", "fluxer"),
		"FLUXER_S3_SECRET_KEY":       get(settings.StorageSecret, "FLUXER_S3_SECRET_KEY", ""),
	}
	maps.Copy(env, migrate.BucketEnv(o.settings))
	out := make([]string, 0, len(env))
	for _, k := range slices.Sorted(maps.Keys(env)) {
		out = append(out, k+"="+env[k])
	}
	return out
}

type oldService struct {
	volume string
	image  string
	spec   func() engine.SingleSpec
}

var oldServices = []oldService{
	{volume: stack.ValkeyVolume, image: oldValkeyImage, spec: func() engine.SingleSpec {
		return engine.SingleSpec{Cmd: []string{"valkey-server", "--appendonly", "yes", "--dir", oldDataTarget, "--save", "", "--bind", "127.0.0.1", "--port", oldValkeyPort, "--protected-mode", "yes"}}
	}},
	{volume: stack.SeaweedFSVolume, image: oldSeaweedFSImage, spec: func() engine.SingleSpec {
		return engine.SingleSpec{
			Cmd: []string{"server", "-s3", "-s3.iam=false", "-dir=" + oldDataTarget, "-ip=127.0.0.1", "-ip.bind=127.0.0.1",
				"-master.port=9333", "-volume.port=28080", "-filer.port=28888", "-s3.port=" + oldS3Port, "-s3.port.iceberg=0", "-s3.port.lance=0",
				"-master.telemetry=false", "-volume.max=10000"},
			Env: []string{"WEED_FILER_OPTIONS_MAX_FILE_NAME_LENGTH=1024"},
		}
	}},
}

type conversion struct {
	app     *App
	old     *oldLayout
	e       *engine.Engine
	prefix  string
	source  string
	core    string
	tmp     string
	safety  string
	network string
}

func (c *conversion) services() []oldService {
	var out []oldService
	for _, s := range oldServices {
		if s.volume == stack.ValkeyVolume && c.old.kv || s.volume == stack.SeaweedFSVolume && c.old.storage {
			out = append(out, s)
		}
	}
	return out
}

func (c *conversion) container(s oldService) string {
	return c.prefix + "-restore-" + strings.TrimSuffix(s.volume, "-data")
}
func (c *conversion) volume(s oldService) string { return c.container(s) + "-data" }

func (c *conversion) archive(path string) string {
	if c == nil {
		return path
	}
	return c.core
}

func oldEngine(ctx context.Context, inst *instance.Instance, systemd bool) (*engine.Engine, error) {
	if !systemd {
		pin := inst.State.Engine
		e, err := engine.Connect(ctx, engine.ConnectOptions{Host: pin.Host, ID: pin.ID, Prefer: engine.Kind(pin.Kind), AllowOld: true})
		if err != nil {
			return nil, rt.EngineError(engine.Kind(pin.Kind), err)
		}
		return e, nil
	}
	e, err := engine.Connect(ctx, engine.ConnectOptions{})
	if err != nil {
		return nil, ui.Refused(
			"This backup comes from the older layout with Valkey and SeaweedFS, and converting it for a systemd service needs Docker or Podman on this machine for a few short-lived containers.",
			"Install Docker or Podman, then run sudo rexctl restore again. You can remove it after the restore. Or restore into one container: run rexctl install --runtime docker first, then rexctl restore.",
		)
	}
	return e, nil
}

func prepareConversion(ctx context.Context, app *App, e *engine.Engine, prefix, source string, old *oldLayout) (*conversion, *backup.Manifest, error) {
	dir := filepath.Dir(source)
	fi, err := os.Stat(source)
	if err != nil {
		return nil, nil, backupFileErr(source, err)
	}
	if free, err := backup.FreeSpace(dir); err == nil && free < uint64(max(fi.Size(), 0)) {
		return nil, nil, ui.Refused(
			fmt.Sprintf("Converting %s needs about %s of free disk space in %s, and %s is free.", source, ui.Bytes(fi.Size()), dir, ui.Bytes(int64(free))),
			"Free up space there, or move the backup to a disk with more room, then run rexctl restore again.",
		)
	}
	tmp, err := os.MkdirTemp(dir, ".rexctl-restore-")
	if err != nil {
		return nil, nil, ui.Wrap(err, "Couldn't create a folder for the conversion in "+dir+".", "Check that you can write there, or move the backup to a folder you can write to.")
	}
	c := &conversion{app: app, old: old, e: e, prefix: prefix, source: source, tmp: tmp, core: filepath.Join(tmp, filepath.Base(source))}
	m, err := c.unpack(ctx)
	if err != nil {
		c.cleanup(ctx)
		return nil, nil, err
	}
	return c, m, nil
}

func (c *conversion) unpack(ctx context.Context) (*backup.Manifest, error) {
	services := c.services()
	if len(services) > 0 {
		err := c.app.UI.Step(ctx, "Downloading "+c.old.what(), func(ctx context.Context, s *ui.Step) error {
			for _, svc := range services {
				if err := c.e.PullImage(ctx, svc.image, func(ev engine.Event) {
					if ev.Total > 0 {
						s.Progress(ev.Current, ev.Total)
					}
				}); err != nil {
					return rt.EngineError(c.e.Kind, err)
				}
			}
			s.Done("Downloaded %s from the last release with the older layout.", c.old.what())
			return nil
		})
		if err != nil {
			return nil, err
		}
	}
	var m *backup.Manifest
	err := c.app.UI.Step(ctx, "Unpacking the backup", func(ctx context.Context, s *ui.Step) error {
		loads := &volumeLoads{ctx: ctx, e: c.e, loaders: map[string]string{}}
		defer loads.remove(context.WithoutCancel(ctx))
		for _, svc := range services {
			c.removeService(context.WithoutCancel(ctx), svc)
			if err := c.e.CreateVolume(ctx, c.volume(svc), map[string]string{rt.LabelManagedBy: rt.ManagedByRexctl}); err != nil {
				return rt.EngineError(c.e.Kind, err)
			}
			name := c.container(svc) + "-load"
			_ = c.e.RemoveSingle(ctx, name)
			if err := c.e.CreateSingle(ctx, engine.SingleSpec{Name: name, Image: svc.image, Labels: map[string]string{rt.LabelManagedBy: rt.ManagedByRexctl}, Volume: c.volume(svc), VolumeTarget: oldDataTarget}); err != nil {
				return rt.EngineError(c.e.Kind, err)
			}
			loads.loaders[svc.volume] = name
		}
		var err error
		m, err = backup.Strip(c.source, c.core, c.old.drop, loads.entry)
		if cerr := loads.close(); err == nil {
			err = cerr
		}
		if err != nil {
			return restoreErr(c.source, err, "")
		}
		s.Done("Unpacked the backup and set aside its %s data.", c.old.what())
		return nil
	})
	return m, err
}

type volumeLoads struct {
	ctx     context.Context
	e       *engine.Engine
	loaders map[string]string
	cur     string
	tw      *tar.Writer
	pw      *io.PipeWriter
	done    chan error
}

func (l *volumeLoads) entry(short string, hdr *tar.Header, r io.Reader) error {
	name, ok := l.loaders[short]
	if !ok {
		return nil
	}
	if short != l.cur {
		if err := l.close(); err != nil {
			return err
		}
		pr, pw := io.Pipe()
		l.cur, l.pw, l.tw, l.done = short, pw, tar.NewWriter(pw), make(chan error, 1)
		go func() {
			err := l.e.WriteSingleTar(l.ctx, name, oldDataTarget, pr)
			pr.CloseWithError(cmp.Or(err, io.ErrClosedPipe))
			l.done <- err
		}()
	}
	if err := l.tw.WriteHeader(hdr); err != nil {
		return l.failed(err)
	}
	if hdr.Typeflag == tar.TypeReg {
		if _, err := io.Copy(l.tw, r); err != nil {
			return l.failed(err)
		}
	}
	return nil
}

func (l *volumeLoads) failed(err error) error {
	l.pw.CloseWithError(err)
	if derr := <-l.done; derr != nil {
		err = derr
	}
	l.tw, l.cur = nil, ""
	return err
}

func (l *volumeLoads) close() error {
	if l.tw == nil {
		return nil
	}
	err := l.tw.Close()
	l.pw.CloseWithError(err)
	derr := <-l.done
	l.tw, l.cur = nil, ""
	return cmp.Or(err, derr)
}

func (l *volumeLoads) remove(ctx context.Context) {
	if l.tw != nil {
		l.pw.CloseWithError(context.Canceled)
		<-l.done
		l.tw = nil
	}
	for _, name := range l.loaders {
		_ = l.e.RemoveSingle(ctx, name)
	}
}

func (c *conversion) removeService(ctx context.Context, s oldService) {
	name := c.container(s)
	_ = c.e.StopSingle(ctx, name, 10*time.Second)
	_ = c.e.RemoveSingle(ctx, name)
	_ = c.e.RemoveSingle(ctx, name+"-load")
	_ = c.e.RemoveVolume(ctx, c.volume(s))
}

func (c *conversion) removeServices(ctx context.Context) {
	for _, s := range c.services() {
		c.removeService(ctx, s)
	}
}

func (c *conversion) cleanup(ctx context.Context) {
	if c == nil {
		return
	}
	ctx = context.WithoutCancel(ctx)
	c.removeServices(ctx)
	if c.tmp != "" {
		_ = os.RemoveAll(c.tmp)
	}
}

func (c *conversion) start(ctx context.Context) error {
	return c.app.UI.Step(ctx, "Starting "+c.old.what()+" from the backup", func(ctx context.Context, s *ui.Step) error {
		for _, svc := range c.services() {
			spec := svc.spec()
			spec.Name, spec.Image = c.container(svc), svc.image
			spec.Volume, spec.VolumeTarget = c.volume(svc), oldDataTarget
			spec.Labels = map[string]string{rt.LabelManagedBy: rt.ManagedByRexctl}
			if c.network == "" {
				spec.HostNetwork = true
			} else {
				spec.NetworkOf = c.network
			}
			if err := c.e.CreateSingle(ctx, spec); err != nil {
				return rt.EngineError(c.e.Kind, err)
			}
			if err := c.e.StartSingle(ctx, spec.Name); err != nil {
				return rt.EngineError(c.e.Kind, err)
			}
		}
		if c.old.kv {
			if err := c.waitFor(ctx, c.container(oldServices[0]), "Valkey", "valkey-cli -p "+oldValkeyPort+" ping | grep -qx PONG"); err != nil {
				return err
			}
		}
		if c.old.storage {
			name := c.container(oldServices[1])
			if err := c.waitFor(ctx, name, "SeaweedFS", "wget -q -T 2 -O /dev/null http://127.0.0.1:"+oldS3Port+"/healthz"); err != nil {
				return err
			}
			exec := func(ctx context.Context, _ string, command ...string) (string, error) {
				var out bytes.Buffer
				err := c.e.ExecSingle(ctx, name, engine.ExecOptions{Stdout: &out}, command...)
				return out.String(), err
			}
			if err := migrate.AwaitSeaweedFS(ctx, exec, migrateOutput(c.app)); err != nil {
				return err
			}
		}
		s.Done("Started %s from the backup.", c.old.what())
		return nil
	})
}

func (c *conversion) waitFor(ctx context.Context, name, what, probe string) error {
	deadline := time.Now().Add(oldReadyTimeout)
	for {
		err := c.e.ExecSingle(ctx, name, engine.ExecOptions{}, "sh", "-c", probe)
		if err == nil {
			return nil
		}
		if ctx.Err() != nil {
			return ctx.Err()
		}
		if time.Now().After(deadline) {
			var logs bytes.Buffer
			_ = c.e.SingleLogs(context.WithoutCancel(ctx), name, engine.LogsOptions{Tail: 20}, &logs)
			return fmt.Errorf("%s from the backup didn't start within %d minutes: %w %s", what, int(oldReadyTimeout/time.Minute), err, strings.TrimSpace(logs.String()))
		}
		select {
		case <-ctx.Done():
			return ctx.Err()
		case <-time.After(time.Second):
		}
	}
}

type apiImporter struct {
	r   rt.Runtime
	env []string
}

func (a apiImporter) Run(ctx context.Context, j migrate.Job) error {
	return rt.ExecAPI(ctx, a.r, nil, engine.ExecOptions{Env: a.env, Stdout: j.Stdout, Stderr: j.Stderr}, j.Command(rt.ContainerNode, rt.ContainerMigrate)...)
}

type convertTarget struct {
	importer func(env []string) migrate.Importer
	env      func() (map[string]string, error)
	root     string
}

func targetOf(inst *instance.Instance, r rt.Runtime) (convertTarget, error) {
	if r.Kind() == rt.Container {
		return convertTarget{
			importer: func(env []string) migrate.Importer { return apiImporter{r: r, env: env} },
			env: func() (map[string]string, error) {
				env, _, err := rt.ContainerEnvWith(r, inst.State.Settings)
				return env, err
			},
			root: rt.ContainerObjects,
		}, nil
	}
	set, err := deploy.ReleaseSet(inst)
	if err != nil {
		return convertTarget{}, err
	}
	n := native.New(inst)
	return convertTarget{
		importer: func(env []string) migrate.Importer { return migrate.NativeImporter{Stack: n, Set: set, Env: env} },
		env: func() (map[string]string, error) {
			env, _, err := n.Environment(set)
			return env, err
		},
		root: filepath.Join(n.Root(), "objects"),
	}, nil
}

func stopWriters(ctx context.Context, n *native.Stack) error {
	entries, err := n.Entries(ctx)
	if err != nil {
		return err
	}
	single := n.RustSingle()
	var stop []string
	for _, s := range migrate.RestoreWriters() {
		name := stack.RunsIn(s, single)
		if slices.ContainsFunc(entries, func(e native.PsEntry) bool { return e.Name == name }) && !slices.Contains(stop, name) {
			stop = append(stop, name)
		}
	}
	if len(stop) == 0 {
		return nil
	}
	return n.Stop(ctx, stop...)
}

func (c *conversion) run(ctx context.Context, inst *instance.Instance, r rt.Runtime) error {
	if !c.old.converts() {
		return nil
	}
	t, err := targetOf(inst, r)
	if err != nil {
		return err
	}
	if err := c.start(ctx); err != nil {
		return err
	}
	log := migrateOutput(c.app)
	if err := stopWriters(ctx, rt.FluxerdStack(r)); err != nil {
		return ui.Wrap(err, "Couldn't pause Fluxer for the conversion.", "Run rexctl restore again with --verbose to see why.")
	}
	if c.old.kv {
		err := c.app.UI.Step(ctx, "Moving the Valkey data into Postgres", func(ctx context.Context, s *ui.Step) error {
			note, err := migrate.CopyKV(ctx, t.importer(nil), "redis://127.0.0.1:"+oldValkeyPort+"/0", log)
			if err != nil {
				return err
			}
			s.Done("%s", note)
			return nil
		})
		if err != nil {
			return err
		}
	}
	if c.old.storage {
		err := c.app.UI.Step(ctx, "Copying uploads out of SeaweedFS", func(ctx context.Context, s *ui.Step) error {
			to, err := t.env()
			if err != nil {
				return err
			}
			note, err := migrate.CopyStorage(ctx, t.importer(c.old.s3Env()), inst.Dir, t.root, migrate.BucketEnv(c.old.settings), migrate.BucketEnv(to), log)
			if err != nil {
				return err
			}
			s.Done("%s", note)
			return nil
		})
		if err != nil {
			return err
		}
	}
	c.removeServices(context.WithoutCancel(ctx))
	if err := migrateStart(ctx, c.app, inst); err != nil {
		return err
	}
	if !c.old.storage {
		return nil
	}
	return c.app.UI.Step(ctx, "Checking uploads", func(ctx context.Context, s *ui.Step) error {
		note, err := migrate.CheckAttachments(ctx, t.importer(nil), t.env, log)
		if err != nil {
			return err
		}
		s.Done("%s", cmp.Or(note, "There were no attachments to check."))
		return nil
	})
}

func (c *conversion) goBack(ctx context.Context, inst *instance.Instance, r rt.Runtime, err error) error {
	if errors.Is(err, context.Canceled) || ctx.Err() != nil {
		ctx = context.WithoutCancel(ctx)
	}
	c.removeServices(ctx)
	what := c.old.what()
	if c.safety == "" {
		return ui.Wrap(err, fmt.Sprintf("Restored the database, but couldn't convert the backup's %s data, so uploads or cached data may be missing.", what), "Fix the problem above, then run rexctl restore "+shellWord(c.source)+" again.")
	}
	m, merr := backup.ReadManifest(c.safety)
	if merr == nil {
		merr = restoreNativeData(ctx, c.app, inst, r, c.safety, m, false, nil)
	}
	if merr != nil {
		return ui.Wrap(errors.Join(err, merr), fmt.Sprintf("Couldn't convert the backup's %s data, and couldn't put your instance back either.", what), "")
	}
	return ui.Wrap(errors.Join(err, errWentBack), fmt.Sprintf("Couldn't convert the backup's %s data, so rexctl put your instance back as it was before the restore.", what), "Run rexctl restore again with --verbose to see why.")
}
