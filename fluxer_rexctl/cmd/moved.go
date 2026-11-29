// SPDX-License-Identifier: AGPL-3.0-or-later

package cmd

import (
	"os"
	"slices"
	"strings"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
)

var showsMovedInstance = []string{
	"status", "logs", "version", "doctor",
	"config list", "config get",
	"voice list", "voice status", "voice logs",
	"users list", "users show", "admins list", "invites list", "registration pending",
	"backup list", "backup verify", "proxy config", "setup token",
}

var showsWithoutArgs = []string{"auto-upgrade", "boot", "backup location", "backup keep", "backup schedule"}

var keepsMovedRecord = []string{"migrate", "install"}

var movedElsewhere = []string{"uninstall", "restore", "down", "rollback"}

type movedRule int

const (
	movedRefuse movedRule = iota
	movedFollow
	movedKeep
)

func (a *App) movedRule() movedRule {
	if a.cmd == nil {
		return movedKeep
	}
	path := strings.TrimSpace(strings.TrimPrefix(a.command, "rexctl"))
	first, _, _ := strings.Cut(path, " ")
	switch {
	case path == "":
		return movedFollow
	case slices.Contains(keepsMovedRecord, first):
		return movedKeep
	case path == "doctor" && (a.cmd.Flags().Changed("fix") || a.cmd.Flags().Changed("dry-run")):
		return movedRefuse
	case slices.Contains(showsMovedInstance, path):
		return movedFollow
	case slices.Contains(showsWithoutArgs, path) && a.cmd.Flags().NArg() == 0:
		return movedFollow
	}
	return movedRefuse
}

func (a *App) followMove(l instance.Located) (instance.Located, error) {
	rule := a.movedRule()
	if rule == movedKeep {
		return l, nil
	}
	old, err := instance.Find(l.Dir)
	if err != nil {
		return l, nil
	}
	moved := old.Moved()
	if moved == nil {
		return l, nil
	}
	if rule == movedRefuse || moved.Composed {
		refused := movedRefusal(old, moved)
		if a.timerRun() && !moved.Composed {
			refused.Fix += " If a timer runs this command, run " + runThere(moved.To, "doctor", "--fix") + " to make it run for that folder."
		}
		return l, refused
	}
	a.sayMoved(old.Dir, moved.To)
	return instance.Located{Dir: moved.To, From: instance.FromMoved, Scope: l.Scope}, nil
}

func (a *App) timerRun() bool {
	path := strings.TrimSpace(strings.TrimPrefix(a.command, "rexctl"))
	return !a.UI.Interactive() && (path == "upgrade" || path == "backup")
}

func (a *App) sayMoved(from, to string) {
	a.UI.Info("Fluxer moved from %s to %s. rexctl uses the instance in %s.", from, to, to)
}

func movedCommand(dir string) string {
	args := withoutDir(os.Args[1:])
	i := slices.IndexFunc(args, func(a string) bool { return !strings.HasPrefix(a, "-") })
	if i < 0 || slices.Contains(movedElsewhere, args[i]) {
		return ""
	}
	return runThere(dir, args...)
}

func withoutDir(args []string) []string {
	var out []string
	for i := 0; i < len(args); i++ {
		switch a := args[i]; {
		case a == "--dir":
			i++
		case strings.HasPrefix(a, "--dir="):
		default:
			out = append(out, a)
		}
	}
	return out
}
