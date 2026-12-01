// SPDX-License-Identifier: AGPL-3.0-or-later

package checks

import (
	"context"
	"strings"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/settings"
)

func init() {
	Register(Check{ID: "image", Phases: Installed, Run: runImage})
}

func runImage(ctx context.Context, e *Env) Result {
	st := e.state()
	eng := e.Engine
	if eng == nil {
		eng = e.NetworkEngine
	}
	if !e.Container || st == nil || st.Ejected != nil || st.IsVoice() || eng == nil {
		return skip("")
	}
	if alias := settings.RepositoryAlias(); alias != "" && strings.TrimSpace(st.Settings[settings.ImageRepository]) == "" {
		return warn(settings.RepositoryAliasVar+" is set in this shell, and the timers for automatic upgrades and backups don't see it.",
			"Run rexctl config set "+settings.ImageRepository+"="+alias+", then unset "+settings.RepositoryAliasVar+".")
	}
	repo := settings.Repository(st.Settings)
	if engine.SameRepo(repo, settings.StockRepository) || st.Release == "" {
		return skip("")
	}
	ref := repo + ":" + st.Release
	_, found, err := eng.LocalImage(ctx, ref)
	if err != nil {
		return skip("")
	}
	if !found {
		return fail(ref+" isn't on this machine.",
			"Build Fluxer "+st.Release+" with your change and tag it "+ref+", or run rexctl config set "+settings.ImageRepository+"= to use the stock image.")
	}
	if c, ok, err := eng.Inspect(ctx, e.Instance.Project()); err == nil && ok && c.Image != ref {
		return warn("Fluxer's container runs "+c.Image+", and "+settings.ImageRepository+" is "+repo+".", "Run rexctl restart.")
	}
	return pass("Fluxer runs your own build " + ref + ".")
}
