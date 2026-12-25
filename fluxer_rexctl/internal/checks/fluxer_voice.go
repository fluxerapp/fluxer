// SPDX-License-Identifier: AGPL-3.0-or-later

package checks

import (
	"context"
	"fmt"
	"slices"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/deploy"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/host"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

func init() {
	Register(Check{ID: "voice-fluxer-only", Phases: Installed, Run: runFluxerVoiceOnly, Fix: fixFluxerVoiceOnly})
}

func runFluxerVoiceOnly(ctx context.Context, e *Env) Result {
	if e.Admin == nil || e.state() == nil || e.state().IsVoice() || !e.running(ctx, "api") {
		return skip("")
	}
	keys, _, err := deploy.ReadFluxerVoiceOnlyPatch(ctx, e.Admin, e.Instance, false)
	if err != nil || len(keys) == 0 {
		return skip("")
	}
	msg := "Stage channels are on for everyone, but stage_channels.enabled is off, so every stage join is refused."
	if slices.Contains(keys, "fluxer_voice.enabled") {
		msg = "Your instance has only Fluxer voice servers, but fluxer_voice.enabled is off, so every call is refused."
	}
	r := fail(msg, fmt.Sprintf("Run rexctl doctor --fix to turn on %s.", ui.JoinAnd(keys)))
	r.Fixable = true
	return r
}

func fixFluxerVoiceOnly(ctx context.Context, e *Env) error {
	if e.Admin == nil {
		return errNoFix
	}
	keys, patch, err := deploy.ReadFluxerVoiceOnlyPatch(ctx, e.Admin, e.Instance, false)
	if err != nil {
		return err
	}
	if len(keys) == 0 {
		return nil
	}
	return e.run(ctx, host.Step{
		Do: fmt.Sprintf("Turns on %s in your instance's settings.", ui.JoinAnd(keys)),
		Run: func(ctx context.Context) error {
			return e.Admin.PatchConfig(ctx, patch)
		},
	})
}
