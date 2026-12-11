// SPDX-License-Identifier: AGPL-3.0-or-later

package checks

import (
	"context"
	"fmt"
	"os"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/deploy"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
)

func init() {
	Register(Check{ID: "edge-caddyfile", Phases: Installed, Run: runEdgeCaddyfile})
}

func runEdgeCaddyfile(_ context.Context, e *Env) Result {
	if e.Instance == nil {
		return skip("")
	}
	compose := !e.Native && e.Project != nil
	if compose {
		if msg, fix := deploy.CaddyfileProblem(e.Project); msg != "" {
			return fail(msg, fix)
		}
	}
	dir := e.Instance.Path(stack.Caddyfile)
	info, err := os.Stat(dir)
	switch {
	case (err != nil || !info.IsDir()) && compose:
		return pass("The edge gets Fluxer's Caddyfile.")
	case err != nil || !info.IsDir():
		return skip("")
	}
	entries, _ := os.ReadDir(dir)
	if len(entries) == 0 {
		return warn(fmt.Sprintf("%s is an empty folder, not a Caddyfile.", dir),
			fmt.Sprintf("Docker makes it when a mount of ./%s points at nothing. Delete it with rmdir %s.", stack.Caddyfile, dir))
	}
	return warn(fmt.Sprintf("%s is a folder, not a Caddyfile.", dir), "Move what you need out of it, then delete it.")
}
