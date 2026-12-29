// SPDX-License-Identifier: AGPL-3.0-or-later

package native

import (
	"bytes"
	"context"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"regexp"
	"slices"
	"strings"
	"time"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/envfile"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/settings"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

const checkConfigTimeout = 30 * time.Second

var ErrNoConfigCheck = errors.New("native: fluxerd can't check the settings here")

type ConfigProblem struct {
	Settings []string
	Missing  bool
	Starts   bool
	Reason   string
	Output   []string
}

func (p *ConfigProblem) Why() string {
	switch {
	case len(p.Settings) == 0:
		return "fluxerd doesn't accept Fluxer's settings"
	case p.Missing && len(p.Settings) == 1:
		return p.Settings[0] + " has no value"
	case p.Missing:
		return ui.JoinAnd(p.Settings) + " have no value"
	}
	return "fluxerd doesn't accept " + ui.JoinAnd(p.Settings)
}

func (p *ConfigProblem) Fix() string {
	switch {
	case len(p.Settings) == 0:
		return "Fix what fluxerd reports."
	case p.Missing && len(p.Settings) == 1:
		return "Run rexctl config set " + p.Settings[0] + " and enter the value this instance used before."
	case p.Missing:
		return "Run rexctl config set for each of " + ui.JoinAnd(p.Settings) + ", and enter the values this instance used before."
	case len(p.Settings) == 1:
		return "Run rexctl config set " + p.Settings[0] + " with a value fluxerd accepts, or rexctl config unset " + p.Settings[0] + "."
	}
	return "Change " + ui.JoinAnd(p.Settings) + " with rexctl config set or rexctl config unset, so they fit together."
}

func (p *ConfigProblem) Advice() string {
	return strings.TrimSuffix(p.Reason, ".") + ". " + p.Fix()
}

func (s *Stack) CheckConfig(ctx context.Context) (*ConfigProblem, error) {
	if os.Geteuid() != 0 {
		return nil, ErrNoConfigCheck
	}
	if _, err := os.Stat(s.Fluxerd()); err != nil {
		return nil, ErrNoConfigCheck
	}
	cctx, cancel := context.WithTimeout(ctx, checkConfigTimeout)
	defer cancel()
	c := exec.CommandContext(cctx, "runuser", "-u", ServiceUser, "--", s.Fluxerd(), "check-config",
		"--config", s.EnvFile(), "--caddy-dir", s.Inst.Path(instance.CaddyDropInDir), "--certs-dir", s.Inst.Path(instance.CertsDir))
	c.Dir = s.Root()
	c.Env = []string{"PATH=/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin", "HOME=" + s.Root(),
		"FLUXER_DATA_DIR=" + s.Root(), "RUNTIME_DIRECTORY=" + s.RuntimeDir()}
	var out bytes.Buffer
	c.Stdout, c.Stderr = &out, &out
	err := c.Run()
	var ee *exec.ExitError
	missing := s.storageKeysMissing()
	switch {
	case err == nil && len(missing) == 0:
		return nil, nil
	case err == nil:
		verb := "is"
		if len(missing) > 1 {
			verb = "are"
		}
		return &ConfigProblem{Settings: missing, Missing: true, Starts: true,
			Reason: fmt.Sprintf("FLUXER_S3_ENDPOINT points at your own object store, and %s %s empty.", ui.JoinAnd(missing), verb)}, nil
	case ctx.Err() != nil:
		return nil, ctx.Err()
	case errors.Is(cctx.Err(), context.DeadlineExceeded):
		return &ConfigProblem{Reason: fmt.Sprintf("fluxerd check-config didn't finish within %d seconds.", int(checkConfigTimeout/time.Second))}, nil
	case !errors.As(err, &ee):
		return nil, err
	}
	p := configProblem(out.String(), err)
	if p.Missing {
		for _, m := range missing {
			if !slices.Contains(p.Settings, m) {
				p.Settings = append(p.Settings, m)
			}
		}
	}
	return p, nil
}

func (s *Stack) CheckCommand(ctx context.Context, config string, args ...string) (*exec.Cmd, error) {
	c := exec.CommandContext(ctx, s.Fluxerd(), append([]string{"check-config", "--config", config,
		"--caddy-dir", s.Inst.Path(instance.CaddyDropInDir), "--certs-dir", s.Inst.Path(instance.CertsDir)}, args...)...)
	c.Dir = s.Root()
	c.Env = []string{"PATH=" + hostPath, "HOME=" + s.Root(), dataDirEnv + "=" + s.Root(), runtimeDirEnv + "=" + s.RuntimeDir()}
	c.WaitDelay = cancelGrace
	if err := asService(c, false); err != nil {
		return nil, fmt.Errorf("native: the account %s: %w", ServiceUser, err)
	}
	ownSession(c)
	return c, nil
}

func (s *Stack) storageKeysMissing() []string {
	env, err := envfile.LoadRaw(s.EnvFile())
	if err != nil || strings.TrimSpace(env["FLUXER_S3_ENDPOINT"]) == "" {
		return nil
	}
	stored, _ := envfile.LoadRaw(s.SecretsFile())
	var out []string
	for _, v := range []string{"FLUXER_S3_ACCESS_KEY", "FLUXER_S3_SECRET_KEY"} {
		if strings.TrimSpace(env[v]) == "" && strings.TrimSpace(env[v+"_FILE"]) == "" && strings.TrimSpace(stored[v]) == "" {
			out = append(out, settingName(v))
		}
	}
	return out
}

var settingVar = regexp.MustCompile(`\b[A-Z][A-Z0-9]*(?:_[A-Z0-9]+)+\b`)

func configProblem(out string, err error) *ConfigProblem {
	p := &ConfigProblem{}
	for _, line := range strings.Split(out, "\n") {
		if line = strings.TrimSpace(line); line != "" {
			p.Output = append(p.Output, line)
		}
	}
	p.Reason = rejectReason(p.Output)
	if p.Reason == "" {
		p.Reason = fmt.Sprintf("fluxerd check-config stopped with %v and printed nothing.", err)
		return p
	}
	head := strings.TrimPrefix(p.Reason, "fluxerd check-config: ")
	head, _, _ = strings.Cut(head, ". ")
	p.Missing = strings.Contains(head, "has no value for")
	for _, v := range settingVar.FindAllString(head, -1) {
		if name := settingName(v); name != "" && !slices.Contains(p.Settings, name) {
			p.Settings = append(p.Settings, name)
		}
	}
	return p
}

func rejectReason(lines []string) string {
	for _, prefix := range []string{"fluxerd check-config: ", "panic: "} {
		for _, line := range lines {
			if strings.HasPrefix(line, prefix) {
				return line
			}
		}
	}
	if len(lines) == 0 {
		return ""
	}
	return lines[len(lines)-1]
}

func settingName(v string) string {
	if k, ok := settings.NamedByVar(v); ok {
		return k.Name
	}
	if slices.ContainsFunc(settings.Catalog(), func(s stack.Setting) bool { return s.Name == v }) {
		return v
	}
	return ""
}
