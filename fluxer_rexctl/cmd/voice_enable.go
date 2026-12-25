// SPDX-License-Identifier: AGPL-3.0-or-later

package cmd

import (
	"context"
	"strings"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/adminapi"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/deploy"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
)

func enableFluxerVoiceOnly(ctx context.Context, app *App, api *adminapi.Client, inst *instance.Instance) {
	keys, patch, err := deploy.ReadFluxerVoiceOnlyPatch(ctx, api, inst, true)
	if err != nil {
		app.UI.Detail("reading the voice servers and settings of your instance: %v", err)
		return
	}
	if len(keys) == 0 {
		return
	}
	if err := api.PatchConfig(ctx, patch); err != nil {
		app.UI.Warn("Your instance has no LiveKit server, and rexctl couldn't send its calls to the Fluxer voice server ("+adminapi.Explain(err).Error()+").", "Run rexctl doctor --fix.")
		return
	}
	app.UI.OK("Your instance has no LiveKit server, so every call now starts on the Fluxer voice server.")
	app.UI.Detail("set %s", strings.Join(keys, ", "))
}
