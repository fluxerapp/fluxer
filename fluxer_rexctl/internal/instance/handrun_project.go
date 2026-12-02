// SPDX-License-Identifier: AGPL-3.0-or-later

package instance

import (
	"context"
	"fmt"
	"path/filepath"
	"slices"
	"strings"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

const MoveByHandDocs = "https://docs.fluxer.com/operator/moving/#move-by-hand-with-docker-compose"

func (h *HandRunFolder) RunningProject(ctx context.Context, e *engine.Engine) (string, error) {
	projects, err := e.Projects(ctx)
	if err != nil {
		return "", err
	}
	var fluxer, here []engine.ProjectInfo
	for _, p := range projects {
		if !slices.Contains(p.Services, "api") || !slices.Contains(p.Services, "gateway") {
			continue
		}
		fluxer = append(fluxer, p)
		if h.startedHere(p) {
			here = append(here, p)
		}
	}
	note := ""
	if h.ProjectFrom != ProjectFromEnv {
		note = h.pickProject(projects, fluxer, here)
	}
	if err := h.sharedProject(projects); err != nil {
		return "", err
	}
	if slices.ContainsFunc(fluxer, func(p engine.ProjectInfo) bool { return p.Name == h.Project }) || len(fluxer) == 0 {
		return note, nil
	}
	vols, err := e.Volumes(ctx, h.Project)
	if err != nil || len(vols) > 0 {
		return note, err
	}
	names := make([]string, len(fluxer))
	for i, p := range fluxer {
		names[i] = p.Name
	}
	msg := fmt.Sprintf("rexctl looked for the compose project %s, which it read from %s, and Docker has no containers or volumes for it.", h.Project, h.ProjectFrom)
	if len(names) == 1 {
		return "", ui.Refused(msg+fmt.Sprintf(" The Fluxer containers on this machine run as the compose project %s%s.", names[0], startedIn(fluxer[0])), fmt.Sprintf("Set COMPOSE_PROJECT_NAME=%s in .env, then run this again.", names[0]))
	}
	return "", ui.Refused(msg+fmt.Sprintf(" Docker has Fluxer containers in the compose projects %s.", ui.JoinAnd(names)), "Set COMPOSE_PROJECT_NAME in .env to the project that runs the containers of this folder, such as "+names[0]+", then run this again.")
}

func (h *HandRunFolder) sharedProject(projects []engine.ProjectInfo) error {
	i := slices.IndexFunc(projects, func(p engine.ProjectInfo) bool { return p.Name == h.Project })
	if i < 0 {
		return nil
	}
	var other []string
	for _, svc := range projects[i].Services {
		if !slices.Contains(stack.Services, svc) {
			other = append(other, svc)
		}
	}
	if len(other) == 0 {
		return nil
	}
	is, these := "is", "it"
	if len(other) > 1 {
		is, these = "are", "them"
	}
	return ui.Refused(
		fmt.Sprintf("The compose project %s also runs %s, which %s not part of Fluxer, and the move would stop or remove %s too.", h.Project, ui.JoinAnd(other), is, these),
		fmt.Sprintf("Give %s a compose project of its own, so that only Fluxer runs as %s, then run this again. Or move by hand with docker compose and fluxerd import, as in %s.", ui.JoinAnd(other), h.Project, MoveByHandDocs),
	)
}

func (h *HandRunFolder) pickProject(all, fluxer, here []engine.ProjectInfo) string {
	if slices.ContainsFunc(here, func(p engine.ProjectInfo) bool { return p.Name == h.Project }) {
		return ""
	}
	was := h.Project
	switch {
	case len(here) == 1 && projectName.MatchString(here[0].Name):
		h.Project = here[0].Name
		return fmt.Sprintf("The containers of this folder run as the compose project %s, and %s says %s. rexctl uses %s, the project that runs. To use another one, set COMPOSE_PROJECT_NAME in .env.", h.Project, h.ProjectFrom, was, h.Project)
	case len(here) == 0 && len(fluxer) == 1 && projectName.MatchString(fluxer[0].Name) && !h.managedElsewhere(fluxer[0]) && !slices.ContainsFunc(all, func(p engine.ProjectInfo) bool { return p.Name == was }):
		h.Project = fluxer[0].Name
		return fmt.Sprintf("Docker has no containers for the compose project %s from %s. The only Fluxer containers on this machine run as the compose project %s%s, so rexctl uses that project. To use another one, set COMPOSE_PROJECT_NAME in .env.", was, h.ProjectFrom, h.Project, startedIn(fluxer[0]))
	}
	return ""
}

func (h *HandRunFolder) startedHere(p engine.ProjectInfo) bool {
	if slices.ContainsFunc(p.WorkingDirs, func(d string) bool { return filepath.Clean(d) == h.Dir }) {
		return true
	}
	for f := range strings.SplitSeq(p.ConfigFiles, ",") {
		if f = strings.TrimSpace(f); f != "" && filepath.Dir(filepath.Clean(f)) == h.Dir {
			return true
		}
	}
	return false
}

func (h *HandRunFolder) managedElsewhere(p engine.ProjectInfo) bool {
	return slices.ContainsFunc(p.WorkingDirs, func(d string) bool {
		return filepath.Clean(d) != h.Dir && isFile(filepath.Join(d, StateDirName, StateFileName))
	})
}

func startedIn(p engine.ProjectInfo) string {
	if len(p.WorkingDirs) == 0 {
		return ""
	}
	return ", started in " + ui.JoinAnd(p.WorkingDirs)
}
