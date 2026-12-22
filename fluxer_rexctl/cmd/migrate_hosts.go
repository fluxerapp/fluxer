// SPDX-License-Identifier: AGPL-3.0-or-later

package cmd

import (
	"fmt"
	"net"
	"os"
	"slices"
	"strings"

	"go.yaml.in/yaml/v4"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/migrate"
	rt "github.com/fluxerapp/fluxer/fluxer_rexctl/internal/runtime"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

const etcHosts = "/etc/hosts"

func unaliased(n *yaml.Node) *yaml.Node {
	for n != nil && n.Kind == yaml.AliasNode && n.Alias != nil {
		n = n.Alias
	}
	return n
}

func (r *customReview) extraHosts(where string, v *yaml.Node) {
	v = unaliased(v)
	switch {
	case v.Tag == "!reset", v.Kind == yaml.ScalarNode && v.Tag == "!!null":
	case v.Kind == yaml.SequenceNode:
		for _, item := range v.Content {
			item = unaliased(item)
			r.hostEntry(where, item, item.Value)
		}
	case v.Kind == yaml.MappingNode:
		for i := 0; i+1 < len(v.Content); i += 2 {
			host, addr := v.Content[i].Value, unaliased(v.Content[i+1])
			addrs := []*yaml.Node{addr}
			if addr.Kind == yaml.SequenceNode {
				addrs = addr.Content
			}
			for _, a := range addrs {
				a = unaliased(a)
				r.hostEntry(where, a, host+"="+a.Value)
			}
		}
	default:
		r.add(v.Line, where, "rexctl expects a list of host entries here. Write each one as name:address.")
	}
}

func (r *customReview) hostEntry(where string, n *yaml.Node, raw string) {
	if names := r.unset[n]; len(names) > 0 {
		r.add(n.Line, where, r.unsetFix(names, "the address"))
		return
	}
	entry, err := rt.HostEntry(raw)
	if n.Kind != yaml.ScalarNode || err != nil {
		r.add(n.Line, where, "rexctl can't read this host entry. Write it as name:address, with an IP address or host-gateway.")
		return
	}
	if !slices.Contains(r.hosts, entry) {
		r.hosts = append(r.hosts, entry)
	}
}

func (t *moveBase) keepHosts(target *instance.Instance) {
	for _, h := range t.hosts {
		if !slices.Contains(target.State.ExtraHosts, h) {
			target.State.ExtraHosts = append(target.State.ExtraHosts, h)
		}
	}
}

func (t *containerTarget) hostsNote() {
	if len(t.hosts) == 0 {
		return
	}
	t.app.UI.Info("Fluxer's new container gets the host %s from %s: %s.", oneOrMany(len(t.hosts), "entry", "entries"), instance.CustomCompose, ui.JoinAnd(t.hosts))
}

func hostsLine(entry string) string {
	host, addr, _ := strings.Cut(entry, ":")
	if addr == rt.HostGateway {
		addr = "127.0.0.1"
	}
	return addr + " " + host
}

func hostsFileHas(data []byte, entry string) bool {
	host, addr, _ := strings.Cut(entry, ":")
	want := net.ParseIP(addr)
	for _, line := range strings.Split(string(data), "\n") {
		line, _, _ = strings.Cut(line, "#")
		f := strings.Fields(line)
		if len(f) < 2 || !slices.ContainsFunc(f[1:], func(h string) bool { return strings.EqualFold(h, host) }) {
			continue
		}
		ip := net.ParseIP(f[0])
		if ip != nil && (addr == rt.HostGateway && ip.IsLoopback() || ip.Equal(want)) {
			return true
		}
	}
	return false
}

func (t *nativeTarget) hostsRefusal() error {
	if len(t.hosts) == 0 {
		return nil
	}
	data, _ := os.ReadFile(etcHosts)
	var lines []string
	for _, h := range t.hosts {
		if !hostsFileHas(data, h) {
			lines = append(lines, hostsLine(h))
		}
	}
	if len(lines) == 0 {
		return nil
	}
	return &ui.ExitError{
		Code: ui.ExitRefused,
		Msg:  fmt.Sprintf("%s gives the old containers host entries that %s on this machine doesn't have. Under systemd, there's no container to give them to, and Fluxer uses the host entries in %s.", instance.CustomCompose, etcHosts, etcHosts),
		Fix:  fmt.Sprintf("Add %s to %s, then run %s again. The old containers still use the entries in %s until the move, so keep them there.", oneOrMany(len(lines), "this line", "these lines"), etcHosts, migrateCommand+" --to "+runtimeSystemd, instance.CustomCompose),
		Tail: lines,
		Err:  migrate.ErrNoNativeEquivalent,
	}
}
