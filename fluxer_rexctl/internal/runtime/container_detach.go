// SPDX-License-Identifier: AGPL-3.0-or-later

package runtime

import (
	"context"
	"errors"
	"fmt"
	"io/fs"
	"maps"
	"net/netip"
	"os"
	"regexp"
	"slices"
	"strconv"
	"strings"
	"time"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/deploy"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/envfile"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

const (
	ComposeFileName = "compose.yaml"
	EnvFileName     = "fluxer.env"
	composeService  = "fluxer"
)

var detachDropped = []string{"FLUXER_SIZING_SOURCE", "FLUXER_BACKUP_ON_UPGRADE", "FLUXER_INSTALL_METHOD", "FLUXER_UPGRADE_COMMAND"}

func ComposeYAML(spec engine.SingleSpec, project string, podman bool) []byte {
	var b strings.Builder
	if project != "" {
		b.WriteString("name: " + project + "\n")
	}
	b.WriteString("services:\n")
	b.WriteString("  " + composeService + ":\n")
	b.WriteString("    image: " + spec.Image + "\n")
	restart := spec.Restart
	if restart == restartNever {
		restart = `"` + restart + `"`
	}
	b.WriteString("    restart: " + restart + "\n")
	b.WriteString("    stop_grace_period: " + strconv.Itoa(spec.StopTimeout) + "s\n")
	b.WriteString("    env_file: " + EnvFileName + "\n")
	b.WriteString("    environment:\n")
	b.WriteString("      FLUXER_INSTALL_METHOD: compose\n")
	if podman {
		b.WriteString("    sysctls:\n")
		for _, k := range slices.Sorted(maps.Keys(spec.Sysctls)) {
			b.WriteString("      " + k + ": " + spec.Sysctls[k] + "\n")
		}
	}
	if len(spec.ExtraHosts) > 0 {
		b.WriteString("    extra_hosts:\n")
		for _, h := range spec.ExtraHosts {
			fmt.Fprintf(&b, "      - %q\n", h)
		}
	}
	if len(spec.Ports) > 0 {
		b.WriteString("    ports:\n")
		for _, p := range spec.Ports {
			fmt.Fprintf(&b, "      - %q\n", p.String())
		}
	}
	if spec.Network != "" {
		b.WriteString("    networks:\n")
		if spec.KeepDefault {
			b.WriteString("      default: {}\n")
		}
		if spec.Address == "" && len(spec.Aliases) == 0 {
			b.WriteString("      " + spec.Network + ": {}\n")
		} else {
			b.WriteString("      " + spec.Network + ":\n")
		}
		if spec.Address != "" {
			key := "ipv4_address"
			if a, err := netip.ParseAddr(spec.Address); err == nil && !a.Unmap().Is4() {
				key = "ipv6_address"
			}
			b.WriteString("        " + key + ": " + spec.Address + "\n")
		}
		if len(spec.Aliases) > 0 {
			b.WriteString("        aliases:\n")
			for _, a := range spec.Aliases {
				b.WriteString("          - " + a + "\n")
			}
		}
	}
	if len(spec.Tmpfs) > 0 {
		b.WriteString("    tmpfs:\n")
		for _, k := range slices.Sorted(maps.Keys(spec.Tmpfs)) {
			fmt.Fprintf(&b, "      - %q\n", k+":"+spec.Tmpfs[k])
		}
	}
	b.WriteString("    volumes:\n")
	for _, bind := range spec.Binds {
		fmt.Fprintf(&b, "      - %q\n", bind)
	}
	if spec.Volume != "" {
		b.WriteString("      - " + spec.Volume + ":" + spec.VolumeTarget + "\n")
	}
	if spec.Network != "" {
		b.WriteString("\nnetworks:\n")
		b.WriteString("  " + spec.Network + ":\n")
		b.WriteString("    external: true\n")
	}
	if spec.Volume != "" {
		b.WriteString("\nvolumes:\n")
		b.WriteString("  " + spec.Volume + ":\n")
		b.WriteString("    name: " + spec.Volume + "\n")
	}
	return []byte(b.String())
}

var (
	ErrMultiline  = errors.New("runtime: a setting holds more than one line")
	ErrUnquotable = errors.New("runtime: a setting holds characters fluxer.env can't hold together")
)

type UnquotableError struct {
	Key string
}

func (e *UnquotableError) Error() string {
	return "runtime: the setting " + e.Key + " can't be quoted in fluxer.env"
}

func (e *UnquotableError) Unwrap() error { return ErrUnquotable }

var plainEnvValue = regexp.MustCompile(`^[A-Za-z0-9_.,:/@+=%-]*$`)

const (
	backupScheduleVar = "FLUXER_BACKUP_SCHEDULE"
	backupKeepVar     = "FLUXER_BACKUP_KEEP"
	backupSkipVar     = "FLUXER_BACKUP_SKIP"
)

func envQuote(v string) (string, error) {
	switch {
	case plainEnvValue.MatchString(v):
		return v, nil
	case !strings.Contains(v, "'") && !strings.HasSuffix(v, `\`):
		return "'" + v + "'", nil
	case !strings.ContainsAny(v, "$\"`\\"):
		return `"` + v + `"`, nil
	}
	return "", ErrUnquotable
}

func EnvQuotable(v string) bool {
	if strings.ContainsAny(v, "\r\n") {
		return false
	}
	_, err := envQuote(v)
	return err == nil
}

var releasePorts = []string{"80:80", "443:443", "443:443/udp", "7881:7881", "7882:7882/udp"}

func releaseDiffers(spec engine.SingleSpec, project string, podman bool) []string {
	var out []string
	if project != "fluxer" {
		out = append(out, "the project name and volume")
	}
	ports := make([]string, len(spec.Ports))
	for i, p := range spec.Ports {
		ports[i] = p.String()
	}
	if !slices.Equal(ports, releasePorts) {
		out = append(out, "the ports")
	}
	if spec.Restart != restartUnlessStopped {
		out = append(out, "the restart policy")
	}
	if podman {
		out = append(out, "the Podman sysctls")
	}
	if len(spec.ExtraHosts) > 0 {
		out = append(out, "the extra hosts")
	}
	if spec.Network != "" {
		out = append(out, "the network")
	}
	if spec.Volume == "" {
		out = append(out, "the data folder")
	}
	if len(spec.Tmpfs) > 0 {
		out = append(out, "the temporary files in memory")
	}
	return out
}

const upgradeCommandVar = "FLUXER_UPGRADE_COMMAND"

func ownUpgradeCommand(inst *instance.Instance, kind engine.Kind) string {
	return "Build Fluxer {version} as " + ImageRepo(inst) + ":{version}, change the image line in compose.yaml and run " + instance.ComposeTool(string(kind)) + " up -d"
}

func detachedEnv(env map[string]string, set *stack.Set) ([]byte, error) {
	var b strings.Builder
	b.WriteString("# Fluxer settings, written by rexctl detach. Every setting is at https://docs.fluxer.com/operator/settings/\n")
	for _, k := range slices.Sorted(maps.Keys(env)) {
		v := env[k]
		if slices.Contains(detachDropped, k) {
			continue
		}
		if s, ok := set.Setting(k); ok && s.Default == v {
			continue
		}
		if strings.ContainsAny(v, "\r\n") {
			return nil, fmt.Errorf("%w: %s", ErrMultiline, k)
		}
		q, err := envQuote(v)
		if err != nil {
			return nil, &UnquotableError{Key: k}
		}
		b.WriteString(k + "=" + q + "\n")
	}
	return []byte(b.String()), nil
}

var (
	ErrDetachStartedAgain = errors.New("runtime: rexctl started its own container again")
	ErrDetachLeftStopped  = errors.New("runtime: rexctl couldn't start its own container again")
)

func removeIfThere(path string) error {
	if err := os.Remove(path); err != nil && !errors.Is(err, fs.ErrNotExist) {
		return err
	}
	return nil
}

type Detached struct {
	ComposeFile string
	EnvFile     string
	Container   string
	EnvLeft     bool
	Differs     []string
}

type DetachOptions struct {
	Rexctl   string
	Schedule string
	Keep     int
	Skip     []string
}

func Detach(ctx context.Context, r Runtime, o DetachOptions) (Detached, error) {
	c, ok := r.(*containerRT)
	if !ok {
		return Detached{}, ErrUnsupported
	}
	return c.detach(ctx, o)
}

func (r *containerRT) detach(ctx context.Context, o DetachOptions) (Detached, error) {
	out := Detached{ComposeFile: r.inst.Path(ComposeFileName), EnvFile: r.inst.Path(EnvFileName)}
	e, err := r.engine(ctx)
	if err != nil {
		return out, err
	}
	eng, ok := e.(*engine.Engine)
	if !ok {
		return out, ErrUnsupported
	}
	set, err := deploy.ReleaseSet(r.inst)
	if err != nil {
		return out, err
	}
	env, err := r.environment(set)
	if err != nil {
		return out, err
	}
	if o.Schedule == "daily" || o.Schedule == "weekly" {
		env[backupScheduleVar] = o.Schedule
		if o.Keep > 0 {
			env[backupKeepVar] = strconv.Itoa(o.Keep)
		}
		if len(o.Skip) > 0 {
			env[backupSkipVar] = strings.Join(o.Skip, ",")
		}
	}
	envData, err := detachedEnv(env, set)
	if err != nil {
		return out, err
	}
	if OwnImage(r.inst) {
		q, err := envQuote(ownUpgradeCommand(r.inst, r.kind))
		if err != nil {
			return out, err
		}
		envData = append(envData, []byte(upgradeCommandVar+"="+q+"\n")...)
	}
	spec := ContainerSpec(r.inst, set, r.inst.State.Release, env)
	compose := ComposeYAML(spec, r.inst.Project(), r.kind == engine.Podman)
	out.Differs = releaseDiffers(spec, r.inst.Project(), r.kind == engine.Podman)
	if _, err := r.push(ctx, e, set); err != nil {
		return out, err
	}
	written := func(err error) (Detached, error) {
		return out, errors.Join(err, removeIfThere(out.ComposeFile), removeIfThere(out.EnvFile))
	}
	if err := envfile.WriteFileAtomic(out.EnvFile, envData, true); err != nil {
		return written(err)
	}
	if err := envfile.WriteFileAtomic(out.ComposeFile, compose, false); err != nil {
		return written(err)
	}
	p, err := eng.LoadPublished(ctx, engine.Spec{Name: r.inst.Project(), Dir: r.inst.Dir, Files: []string{out.ComposeFile}})
	if err != nil {
		return written(err)
	}
	startAgain := func(err error, recreate bool) (Detached, error) {
		bg := context.WithoutCancel(ctx)
		_, ferr := written(nil)
		var serr error
		if recreate {
			serr = r.create(bg, e, ContainerSpec(r.inst, set, r.inst.State.Release, env), set)
		}
		if serr == nil {
			serr = e.StartSingle(bg, r.name())
		}
		if serr != nil {
			return out, errors.Join(ErrDetachLeftStopped, err, serr, ferr)
		}
		return out, errors.Join(ErrDetachStartedAgain, err, ferr)
	}
	for i, name := range []string{r.name(), PreviousName(r.inst)} {
		if err := e.StopSingle(ctx, name, ContainerStop); err != nil {
			return startAgain(err, i > 0)
		}
		if err := e.RemoveSingle(ctx, name); err != nil {
			return startAgain(err, i > 0)
		}
	}
	if err := p.Up(ctx, engine.UpOptions{Recreate: engine.RecreateChanged}); err != nil {
		_ = p.Down(context.WithoutCancel(ctx), false)
		return startAgain(err, true)
	}
	r.inst.State.Ejected = &instance.Ejected{At: time.Now().UTC(), Rexctl: o.Rexctl}
	if err := saveState(r.inst); err != nil {
		return out, err
	}
	out.Container = composedName(ctx, p)
	if out.Container != "" {
		if err := e.ExecSingle(context.WithoutCancel(ctx), out.Container, engine.ExecOptions{}, "rm", "-f", containerEnvFile); err != nil {
			out.EnvLeft = true
		}
	}
	return out, nil
}

func ComposedContainer(inst *instance.Instance) string {
	return inst.Project() + "-" + composeService + "-1"
}

func composedName(ctx context.Context, p *engine.Project) string {
	cs, err := p.PS(ctx)
	if err != nil {
		return ""
	}
	for _, c := range cs {
		if c.Service == composeService {
			return c.Name
		}
	}
	return ""
}

type HostCopy struct {
	Dir   string
	Names []string
}

func HostCopies(inst *instance.Instance) []HostCopy {
	var out []HostCopy
	for _, dir := range []string{instance.CertsDir, instance.CADir, instance.GeoIPDir} {
		entries, err := os.ReadDir(inst.Path(dir))
		if err != nil {
			continue
		}
		var names []string
		for _, ent := range entries {
			if ent.Type().IsRegular() {
				names = append(names, ent.Name())
			}
		}
		if len(names) > 0 {
			out = append(out, HostCopy{Dir: inst.Path(dir), Names: names})
		}
	}
	return out
}

func TakeBack(ctx context.Context, r Runtime, out Detached) ([]string, error) {
	c, ok := r.(*containerRT)
	if !ok {
		return nil, ErrUnsupported
	}
	e, err := c.engine(ctx)
	if err != nil {
		return nil, err
	}
	eng, ok := e.(*engine.Engine)
	if !ok {
		return nil, ErrUnsupported
	}
	bg := context.WithoutCancel(ctx)
	p, err := eng.LoadPublished(bg, engine.Spec{Name: c.inst.Project(), Dir: c.inst.Dir, Files: []string{out.ComposeFile}})
	if err != nil {
		return nil, err
	}
	res, err := p.DownReport(bg, false)
	if err != nil {
		return nil, err
	}
	c.inst.State.Ejected = nil
	if err := saveState(c.inst); err != nil {
		return res.Foreign, err
	}
	return res.Foreign, errors.Join(removeIfThere(out.ComposeFile), removeIfThere(out.EnvFile))
}

var ErrNotHandedOver = errors.New("runtime: compose.yaml no longer runs the volume rexctl handed over")

type Undone struct {
	Volume  string
	Folder  string
	Backup  string
	Foreign []string
	Renamed []string
}

func UndoHandOver(ctx context.Context, r Runtime, s *ui.Step, backupDir, oldDir string) (Undone, error) {
	out := Undone{}
	c, ok := r.(*containerRT)
	if !ok {
		return out, ErrUnsupported
	}
	e, err := c.engine(ctx)
	if err != nil {
		return out, err
	}
	eng, ok := e.(*engine.Engine)
	if !ok {
		return out, ErrUnsupported
	}
	out.Volume, out.Folder = VolumeName(c.inst), DataFolder(c.inst)
	file := c.inst.Path(ComposeFileName)
	p, err := eng.LoadPublished(ctx, engine.Spec{Name: c.inst.Project(), Dir: c.inst.Dir, Files: []string{file}})
	if err != nil {
		return out, errors.Join(ErrNotHandedOver, err)
	}
	if !runsData(p, ImageRepo(c.inst), out.Volume, out.Folder) {
		return out, ErrNotHandedOver
	}
	if out.Folder != "" {
		out.Volume = ""
	}
	set, err := deploy.ReleaseSet(c.inst)
	if err != nil {
		return out, err
	}
	bg := context.WithoutCancel(ctx)
	if err := p.Stop(bg); err != nil {
		return out, err
	}
	if _, err := c.push(bg, e, set); err != nil {
		return out, err
	}
	if out.Backup, err = (containerBackups{c}).Create(bg, s, BackupOptions{Reason: "undo", Dir: backupDir}); err != nil {
		return out, err
	}
	res, err := p.DownReport(bg, false)
	if err != nil {
		return out, err
	}
	out.Foreign = res.ForeignOutside(oldDir)
	for _, name := range []string{ComposeFileName, EnvFileName} {
		path := c.inst.Path(name)
		if err := os.Rename(path, path+".undone"); err != nil && !errors.Is(err, fs.ErrNotExist) {
			return out, err
		}
		out.Renamed = append(out.Renamed, name)
	}
	return out, nil
}

func runsData(p *engine.Project, repo, volume, folder string) bool {
	svc, ok := p.Model.Services[composeService]
	if !ok || len(p.Model.Services) != 1 || !engine.SameRepo(engine.RepoOf(svc.Image), repo) {
		return false
	}
	for _, v := range svc.Volumes {
		if v.Target != ContainerData {
			continue
		}
		if folder != "" {
			return v.Type == "bind" && v.Source == folder
		}
		if vol, ok := p.Model.Volumes[v.Source]; ok && vol.Name == volume {
			return true
		}
	}
	return false
}
