// SPDX-License-Identifier: AGPL-3.0-or-later

package deploy

import (
	"bytes"
	"errors"
	"os"
	"path/filepath"

	"go.yaml.in/yaml/v4"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

var caddyfileLine = "- ./" + stack.GeneratedDir + "/" + stack.Caddyfile + ":" + caddyfileTarget + ":ro"

func CaddyfileProblem(p *engine.Project) (msg, fix string) {
	if p == nil || p.Model == nil {
		return "", ""
	}
	if _, off := p.Model.DisabledServices[edgeService]; off {
		return "", ""
	}
	svc, ok := p.Model.Services[edgeService]
	if !ok {
		return "", ""
	}
	override := edgeOverride(p.Dir)
	for _, v := range svc.Volumes {
		if v.Target != caddyfileTarget {
			continue
		}
		if v.Type != "bind" {
			return "", ""
		}
		info, err := os.Stat(v.Source)
		if err == nil && !info.IsDir() {
			return "", ""
		}
		shown := v.Source
		if rel, err := filepath.Rel(p.Dir, v.Source); err == nil && filepath.IsLocal(rel) {
			shown = "./" + filepath.ToSlash(rel)
		}
		msg = "The edge mounts " + shown + " as its Caddyfile, and that is a folder or missing, not a file. Caddy then runs without Fluxer's config and your site doesn't load."
		fix = "rexctl keeps the Caddyfile in " + stack.GeneratedDir + ", and Docker makes an empty folder when a mount points at nothing. Remove the " + shown + " line from " + instance.CustomCompose + "."
		if override {
			fix += " Also remove !override from services.edge.volumes there. Compose merges mounts by their path in the container, and your own edge mounts still replace the ones at the same path."
		}
		return msg, fix
	}
	msg = "The edge has no Caddyfile mounted at " + caddyfileTarget + ". Caddy then runs without Fluxer's config and your site doesn't load."
	if override {
		return msg, "Remove !override from services.edge.volumes in " + instance.CustomCompose + ". Compose merges mounts by their path in the container, and your own edge mounts still replace the ones at the same path, such as /data and /config. To keep !override, add " + caddyfileLine + " to that list."
	}
	return msg, "Add " + caddyfileLine + " to services.edge.volumes in " + instance.CustomCompose + "."
}

func edgeOverride(dir string) bool {
	data, err := os.ReadFile(filepath.Join(dir, instance.CustomCompose))
	if err != nil {
		return false
	}
	dec := yaml.NewDecoder(bytes.NewReader(data))
	for {
		var doc yaml.Node
		if err := dec.Decode(&doc); err != nil {
			return false
		}
		if len(doc.Content) == 0 {
			continue
		}
		if v := child(child(child(doc.Content[0], "services"), edgeService), "volumes"); v != nil && v.Tag == "!override" {
			return true
		}
	}
}

func child(n *yaml.Node, key string) *yaml.Node {
	if n == nil || n.Kind != yaml.MappingNode {
		return nil
	}
	for i := 0; i+1 < len(n.Content); i += 2 {
		if n.Content[i].Value == key {
			return n.Content[i+1]
		}
	}
	return nil
}

func checkCaddyfile(p *engine.Project) error {
	msg, fix := CaddyfileProblem(p)
	if msg == "" {
		return nil
	}
	return &ui.ExitError{Code: ui.ExitRefused, Msg: msg, Fix: fix + " Then try again.", Err: errors.New(msg)}
}
