// SPDX-License-Identifier: AGPL-3.0-or-later

package checks

import (
	"context"
)

func init() {
	Register(Check{ID: "old-authority", Phases: Installed, Run: runOldAuthority})
}

func runOldAuthority(ctx context.Context, e *Env) Result {
	if e.Instance == nil || e.OldAuthority == nil {
		return skip("")
	}
	was, now, err := e.OldAuthority(ctx)
	if err != nil || was == "" || now == "" {
		return skip("")
	}
	if was == now {
		return pass("Fluxer signs its certificates with the same local authority as before the move.")
	}
	return warn("Fluxer signs its certificates with a new local authority since the move, so devices that trust the old root certificate show a warning.",
		"To bring back the old authority, run rexctl migrate --old-authority before rexctl migrate --clean-up. Devices where you installed the new root certificate then need the old one again. The old root has the SHA-256 fingerprint "+was+", and the new one has "+now+".")
}
