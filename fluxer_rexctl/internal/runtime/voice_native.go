// SPDX-License-Identifier: AGPL-3.0-or-later

package runtime

import (
	"bytes"
	"context"
	"errors"
	"fmt"
	"io"
	"maps"
	"os"
	"os/exec"
	"os/user"
	"path/filepath"
	"slices"
	"strconv"
	"strings"
	"time"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/deploy"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/envfile"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/host"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/native"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/voice"
)

type nativeVoice struct{ r *nativeRT }

func (v nativeVoice) Local(ctx context.Context) ([]instance.VoiceServer, error) {
	return localVoice(v.r.inst), nil
}

func (nativeVoice) Images() bool { return false }

func nativePortFree(number int, proto string) bool {
	used, _, err := host.PortInUse(proto, number)
	return err == nil && !used
}

func (v nativeVoice) Prepare(srv *instance.VoiceServer, pending []instance.VoiceServer) error {
	taken := instance.LocalVoicePorts(append(localVoice(v.r.inst), pending...))
	port := voice.PickNativeHTTPPort(taken, nativePortFree)
	if port == 0 {
		return ui.Refused("No free local port is left for another voice server.", "Remove a voice server you no longer use, then try again.")
	}
	srv.HTTPPort, srv.HTTPBind = port, voice.NativeLoopback
	srv.Project, srv.Network = voice.NativeChild(srv.ID), ""
	srv.Webhook = "http://" + v.r.n.APIAddr() + "/webhooks/livekit"
	srv.Edge = voice.EdgeInstance
	srv.Image, srv.Pinned, srv.BindIP = "", false, ""
	if !srv.FluxerVoice() {
		return nil
	}
	srv.AdminPort = voice.PickNativeHTTPPort(append(taken, port), nativePortFree)
	if srv.AdminPort == 0 {
		return ui.Refused("No free local port is left for another voice server.", "Remove a voice server you no longer use, then try again.")
	}
	srv.Project, srv.Webhook = voice.FluxerVoiceChild(srv.ID), ""
	srv.Events, srv.NodeURL = voice.FluxerVoiceURLs("http://" + v.r.n.APIAddr())
	if !slices.Contains(native.Nested(v.r.n.Root()), srv.Project) {
		return nil
	}
	return ui.Refused(fmt.Sprintf("Another Fluxer on this machine is called %s, and this voice server's files would go in its folder.", srv.Project), "Pick another server ID.")
}

func (nativeVoice) InUse(ctx context.Context) ([]string, []host.Port) { return nil, nil }

func (nativeVoice) IPv6Blocked(ctx context.Context, bindIP string) (string, string, error) {
	return "", "", nil
}

func (nativeVoice) Internal(srv *instance.VoiceServer) string {
	return "http://" + voice.NativeAddr(srv.HTTPPort)
}

func (v nativeVoice) envFile(srv *instance.VoiceServer) string {
	if srv.FluxerVoice() {
		return filepath.Join(voice.ServerDir(v.r.inst.Dir, srv.ID), voice.FluxerVoiceEnvFile)
	}
	return filepath.Join(voice.ServerDir(v.r.inst.Dir, srv.ID), voice.NativeEnvFile)
}

func nativeFiles(inst *instance.Instance, srv *instance.VoiceServer) map[string][]byte {
	env := deploy.VoiceEnv(inst, srv)
	if !srv.FluxerVoice() {
		return map[string][]byte{voice.NativeEnvFile: env.NativeFile()}
	}
	files := env.FluxerVoiceSecrets()
	have, _ := os.ReadFile(filepath.Join(voice.ServerDir(inst.Dir, srv.ID), voice.FluxerVoiceEnvFile))
	files[voice.FluxerVoiceEnvFile] = voice.MergeFluxerVoiceFile(have, env.FluxerVoiceFile())
	return files
}

func (v nativeVoice) dropIn(id string) string {
	return filepath.Join(v.r.inst.Path(instance.CaddyDropInDir), voice.DropInName(id))
}

func (v nativeVoice) Stale(srv *instance.VoiceServer, image string) bool {
	dir := voice.ServerDir(v.r.inst.Dir, srv.ID)
	for name, want := range nativeFiles(v.r.inst, srv) {
		have, err := os.ReadFile(filepath.Join(dir, name))
		if err != nil || !bytes.Equal(have, want) {
			return true
		}
	}
	return voice.OtherEngineFile(dir, srv.FluxerVoice())
}

func serviceGroup() (int, bool) {
	u, err := user.Lookup(native.ServiceUser)
	if err != nil {
		return 0, false
	}
	gid, err := strconv.Atoi(u.Gid)
	return gid, err == nil
}

func (v nativeVoice) Write(srv *instance.VoiceServer) error {
	if err := v.writeFiles(srv); err != nil {
		var ee *ui.ExitError
		if errors.As(err, &ee) {
			return err
		}
		return ui.Wrap(err, "Couldn't write the voice server's files.", "Check that you can write to "+v.r.inst.Dir+".")
	}
	return nil
}

func (v nativeVoice) writeFiles(srv *instance.VoiceServer) error {
	dir := voice.ServerDir(v.r.inst.Dir, srv.ID)
	if err := os.MkdirAll(dir, 0o750); err != nil {
		return err
	}
	if err := voice.RemoveOtherEngineFile(dir, srv.FluxerVoice()); err != nil {
		return err
	}
	files := nativeFiles(v.r.inst, srv)
	var paths []string
	for _, name := range slices.Sorted(maps.Keys(files)) {
		path := filepath.Join(dir, name)
		if err := envfile.WriteFileAtomic(path, files[name], true); err != nil {
			return err
		}
		paths = append(paths, path)
	}
	if os.Geteuid() != 0 || v.r.ctr != nil {
		return nil
	}
	gid, ok := serviceGroup()
	if !ok {
		return ui.Failed("The account "+native.ServiceUser+" doesn't exist on this machine.", "Run rexctl doctor to see what else is missing.")
	}
	for _, p := range append([]string{filepath.Dir(dir), dir}, paths...) {
		if err := os.Chown(p, 0, gid); err != nil {
			return err
		}
	}
	if err := os.Chmod(filepath.Dir(dir), 0o750); err != nil {
		return err
	}
	if err := os.Chmod(dir, 0o750); err != nil {
		return err
	}
	for _, p := range paths {
		if err := os.Chmod(p, 0o640); err != nil {
			return err
		}
	}
	return nil
}

func ReloadEdge(ctx context.Context, inst *instance.Instance) error {
	return reloadNativeUnit(ctx, native.New(inst).Unit())
}

func reloadNativeUnit(ctx context.Context, unit string) error {
	out, err := exec.CommandContext(ctx, "systemctl", "try-reload-or-restart", unit).CombinedOutput()
	if err != nil && len(bytes.TrimSpace(out)) > 0 {
		return errors.New(string(bytes.TrimSpace(out)))
	}
	return err
}

const (
	voiceChildAppear = 10 * time.Second
	voiceChildPoll   = time.Second
)

func (v nativeVoice) reload(ctx context.Context) error {
	if v.r.ctr != nil {
		if _, err := v.r.n.Reload(context.WithoutCancel(ctx)); err != nil {
			return ui.Wrap(err, "Couldn't reload the voice container with the voice servers.", "Run rexctl restart, then rexctl voice status.")
		}
		return nil
	}
	if err := reloadNativeUnit(context.WithoutCancel(ctx), v.r.n.Unit()); err != nil {
		return ui.Wrap(err, "Couldn't reload Fluxer with the voice servers.", "Run rexctl restart, then rexctl voice status.")
	}
	return nil
}

func (v nativeVoice) entry(ctx context.Context, name string) (native.PsEntry, bool) {
	entries, err := v.r.n.Entries(ctx)
	if err != nil {
		return native.PsEntry{}, false
	}
	for _, e := range entries {
		if e.Name == name {
			return e, true
		}
	}
	return native.PsEntry{}, false
}

func (v nativeVoice) appeared(ctx context.Context, name string, after time.Time, within time.Duration) bool {
	deadline := time.Now().Add(within)
	for {
		if e, ok := v.entry(ctx, name); ok && (after.IsZero() || e.StartedAt.After(after)) {
			return true
		}
		if time.Now().After(deadline) {
			return false
		}
		select {
		case <-ctx.Done():
			return false
		case <-time.After(voiceChildPoll):
		}
	}
}

func (v nativeVoice) healthy(ctx context.Context, s *ui.Step, srv *instance.VoiceServer) error {
	ctx, cancel := context.WithTimeout(ctx, deploy.VoiceStartTimeout)
	defer cancel()
	for {
		e, ok := v.entry(ctx, srv.Project)
		if ok {
			c := native.Container(e)
			if c.State == "running" && (c.Health == "" || c.Health == "healthy") {
				return nil
			}
			if s != nil {
				s.Title(fmt.Sprintf("Waiting for voice server %s, %s", srv.ID, strings.TrimSuffix(c.State+", "+c.Health, ", ")))
			}
		}
		select {
		case <-ctx.Done():
			if errors.Is(context.Cause(ctx), context.Canceled) {
				return ctx.Err()
			}
			return voiceStartFailed(srv, fmt.Errorf("it wasn't healthy after %s", deploy.VoiceStartTimeout))
		case <-time.After(voiceChildPoll):
		}
	}
}

func voiceStopWithin(srv *instance.VoiceServer) time.Duration {
	if srv.FluxerVoice() {
		return host.VoiceEvacuation + time.Minute
	}
	return 0
}

func (v nativeVoice) restartChild(ctx context.Context, s *ui.Step, srv *instance.VoiceServer) error {
	if err := v.r.n.ServiceWithin(context.WithoutCancel(ctx), voiceStopWithin(srv), srv.Project, native.ActionRestart); err != nil {
		return voiceStartFailed(srv, err)
	}
	return v.healthy(ctx, s, srv)
}

func (v nativeVoice) startChild(ctx context.Context, s *ui.Step, srv *instance.VoiceServer) error {
	if err := v.reload(ctx); err != nil {
		return err
	}
	if !v.appeared(ctx, srv.Project, time.Time{}, voiceChildAppear) {
		return ui.Failed(fmt.Sprintf("Fluxer didn't pick up the voice server %s.", srv.ID), "Run rexctl restart when no calls are running, then rexctl voice status "+srv.ID+". A restart ends every call on this machine.")
	}
	return v.healthy(ctx, s, srv)
}

func (v nativeVoice) CanChange() error { return v.r.root() }

func (v nativeVoice) Start(ctx context.Context, s *ui.Step, srv *instance.VoiceServer) error {
	if err := v.r.root(); err != nil {
		return err
	}
	before, running := v.entry(ctx, srv.Project)
	old, _ := os.ReadFile(v.envFile(srv))
	if err := v.Write(srv); err != nil {
		return err
	}
	if !running {
		return v.startChild(ctx, s, srv)
	}
	if now, err := os.ReadFile(v.envFile(srv)); err == nil && bytes.Equal(old, now) {
		return v.restartChild(ctx, s, srv)
	}
	if err := v.reload(ctx); err != nil {
		return err
	}
	if !v.appeared(ctx, srv.Project, before.StartedAt, voiceChildAppear) {
		return ui.Failed(fmt.Sprintf("Fluxer didn't pick up the change to %s.", srv.ID), "Run rexctl restart when no calls are running, then rexctl voice status "+srv.ID+". A restart ends every call on this machine.")
	}
	return v.healthy(ctx, s, srv)
}

func (v nativeVoice) Add(ctx context.Context, s *ui.Step, srv instance.VoiceServer) error {
	if err := v.r.root(); err != nil {
		return err
	}
	saved, err := voiceServer(v.r.inst, srv.ID)
	if err != nil {
		return err
	}
	if err := v.Write(saved); err != nil {
		return err
	}
	if err := envfile.WriteFileAtomic(v.dropIn(saved.ID), voice.NativeDropIn(saved.ID, saved.HTTPPort), false); err != nil {
		return ui.Wrap(err, "Couldn't write the edge route.", "Check that you can write to "+v.r.inst.Dir+".")
	}
	return v.startChild(ctx, s, saved)
}

func (v nativeVoice) Remove(ctx context.Context, s *ui.Step, id string) error {
	if err := v.r.root(); err != nil {
		return err
	}
	srv, err := voiceServer(v.r.inst, id)
	if err != nil {
		return err
	}
	if e, running := v.entry(ctx, srv.Project); running {
		if srv.FluxerVoice() && native.Container(e).State == "running" {
			if err := v.drainNow(ctx, srv); err != nil {
				s.Log(fmt.Sprintf("Couldn't ask %s to end its calls at once (%v). It drains as it stops.", id, err))
			}
		}
		if err := v.r.n.ServiceWithin(context.WithoutCancel(ctx), voiceStopWithin(srv), srv.Project, native.ActionStop); err != nil {
			return NativeError(err, "Couldn't stop the voice server "+id+".")
		}
	}
	if err := os.Remove(v.dropIn(id)); err != nil && !errors.Is(err, os.ErrNotExist) {
		return ui.Wrap(err, "Couldn't remove the edge route of "+id+".", "Check that you can write to "+v.r.inst.Dir+", then run the same command again.")
	}
	if err := os.RemoveAll(voice.ServerDir(v.r.inst.Dir, id)); err != nil {
		return ui.Wrap(err, "Couldn't delete the files of "+id+".", "Check that you can write to "+v.r.inst.Dir+", then run the same command again.")
	}
	if err := v.reload(ctx); err != nil {
		s.Warn(fmt.Sprintf("The edge keeps the route of %s until it reloads (%v).", id, err), "Run rexctl restart to drop it.")
	}
	return nil
}

func (v nativeVoice) drainNow(ctx context.Context, srv *instance.VoiceServer) error {
	ctx, cancel := context.WithTimeout(context.WithoutCancel(ctx), deploy.DrainNowTimeout)
	defer cancel()
	argv := voice.NativeDrainNow()
	if v.r.ctr != nil {
		return v.r.ctr.exec(ctx, srv.Project, engine.ExecOptions{}, argv...)
	}
	set, err := deploy.ReleaseSet(v.r.inst)
	if err != nil {
		return err
	}
	var said bytes.Buffer
	if err := v.r.n.Exec(ctx, set, srv.Project, engine.ExecOptions{Stdout: io.Discard, Stderr: &said}, argv...); err != nil {
		if last := strings.TrimSpace(said.String()); last != "" {
			return fmt.Errorf("%w: %s", err, last)
		}
		return err
	}
	return nil
}

func (nativeVoice) StartAll(ctx context.Context, s *ui.Step) error { return nil }

func (nativeVoice) StopAll(ctx context.Context, s *ui.Step) error { return nil }

func (v nativeVoice) Restart(ctx context.Context, s *ui.Step, srv *instance.VoiceServer) error {
	if err := v.r.root(); err != nil {
		return err
	}
	e, running := v.entry(ctx, srv.Project)
	if !running {
		return v.Start(ctx, s, srv)
	}
	if !srv.FluxerVoice() {
		return v.restartChild(ctx, s, srv)
	}
	err := v.r.n.ReloadService(context.WithoutCancel(ctx), voiceStopWithin(srv), srv.Project)
	var re *native.ReloadError
	switch {
	case err == nil:
		return v.healthy(ctx, s, srv)
	case !errors.As(err, &re):
		return voiceStartFailed(srv, err)
	case re.Settings:
		return ui.Wrap(errors.New(re.Reason), fmt.Sprintf("Fluxer couldn't load the settings of %s.", srv.ID), fmt.Sprintf("Fix %s, then run the same command again. %s keeps running with the settings it started with.", v.envFile(srv), srv.ID))
	}
	if v.changedSince(srv, e.StartedAt) {
		s.Warn(voiceSettingsKept(srv, re))
	}
	return v.restartChild(ctx, s, srv)
}

func (v nativeVoice) changedSince(srv *instance.VoiceServer, started time.Time) bool {
	fi, err := os.Stat(v.envFile(srv))
	return err == nil && fi.ModTime().After(started)
}

func voiceSettingsKept(srv *instance.VoiceServer, re *native.ReloadError) (string, string) {
	if re.Missing {
		return fmt.Sprintf("Voice server %s restarted with the settings it started with, because this Fluxer release can't reload one voice server.", srv.ID),
			"Run rexctl upgrade, then rexctl voice restart " + srv.ID + "."
	}
	return fmt.Sprintf("Voice server %s restarted with the settings it started with, because Fluxer couldn't load its new settings (%s).", srv.ID, re.Reason),
		"Run rexctl restart when no calls are running. A restart ends every call on this machine."
}

func (v nativeVoice) State(ctx context.Context, srv *instance.VoiceServer) string {
	entries, err := v.r.n.Entries(ctx)
	if err != nil {
		return "unknown"
	}
	for _, e := range entries {
		if e.Name != srv.Project {
			continue
		}
		if e.Health != "" {
			return e.State + ", " + e.Health
		}
		return e.State
	}
	return "not running"
}

func (v nativeVoice) Logs(ctx context.Context, w io.Writer, srv *instance.VoiceServer, o LogOptions) error {
	opts := engine.LogsOptions{Follow: o.Follow, Since: o.Since, Tail: o.Tail, Stdout: w}
	if err := v.r.n.Logs(ctx, opts, srv.Project); err != nil && ctx.Err() == nil {
		return NativeError(err, "Couldn't read the logs of "+srv.ID+".")
	}
	return nil
}
