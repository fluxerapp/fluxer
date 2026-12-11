// SPDX-License-Identifier: AGPL-3.0-or-later

package checks

import (
	"context"
	"fmt"
	"net/netip"
	"slices"
	"strings"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/settings"
)

func init() {
	Register(Check{ID: "container-network", Phases: Preinstall | Installed, Run: runContainerNetwork})
}

func (e *Env) networkSettings() map[string]string {
	out := map[string]string{}
	if e.Native && !e.Container {
		return out
	}
	for _, k := range settings.ContainerNetworkKeys {
		out[k] = strings.TrimSpace(e.chosen(k))
	}
	return out
}

func (e *Env) networkEngine() *engine.Engine {
	if e.Engine != nil {
		return e.Engine
	}
	return e.NetworkEngine
}

func (e *Env) ownNetwork() bool {
	return settings.OwnNetwork(e.networkSettings())
}

func (e *Env) ownNames() []string {
	name := e.Name
	if e.Instance != nil {
		name = e.Instance.Project()
	}
	if name == "" {
		return nil
	}
	return []string{name, name + "-fluxer-1"}
}

func runContainerNetwork(ctx context.Context, e *Env) Result {
	s := e.networkSettings()
	name, addr := s[settings.NetworkAttach], s[settings.NetworkAddress]
	if name == "" && addr == "" && s[settings.NetworkDefault] == "" && s[settings.NetworkAliases] == "" {
		return skip("")
	}
	eng := e.networkEngine()
	if msg, fix := NetworkSettingsProblem(ctx, eng, s, e.ownNames()); msg != "" {
		return fail(msg, fix)
	}
	if name == "" || eng == nil {
		return skip("")
	}
	info, _, _ := eng.Network(ctx, name)
	where := name
	if info.Driver != "" {
		where = fmt.Sprintf("%s (%s)", name, info.Driver)
	}
	if e.installed() && e.Instance != nil {
		var c engine.Single
		ok := false
		for _, n := range e.ownNames() {
			if c, ok, _ = eng.Inspect(ctx, n); ok {
				break
			}
		}
		if ok && c.Running() {
			got, on := c.Networks[name]
			switch {
			case !on:
				return fail(fmt.Sprintf("Fluxer's container isn't on the network %s yet.", name), "Run rexctl restart to create it again on that network.")
			case addr != "" && got != "" && got != addr:
				return fail(fmt.Sprintf("Fluxer's container has the address %s on %s, not %s.", got, name, addr), "Run rexctl restart to create it again with that address.")
			}
			if addr == "" {
				addr = got
			}
		}
	}
	msg := "Fluxer's container joins the network " + where
	if e.installed() {
		msg = "Fluxer's container is on the network " + where
	}
	if addr != "" {
		msg += " at " + addr
	}
	if settings.OwnNetwork(s) {
		return pass(msg + ", and it publishes no ports on this machine.")
	}
	return pass(msg + " and on " + e.engineName() + "'s default network.")
}

func NetworkSettingsProblem(ctx context.Context, eng *engine.Engine, s map[string]string, own []string) (msg, fix string) {
	name := strings.TrimSpace(s[settings.NetworkAttach])
	addr := strings.TrimSpace(s[settings.NetworkAddress])
	if name == "" {
		switch {
		case addr != "":
			return "network.address is set, and network.attach is empty.", "Set network.attach to the network the address is on, or clear network.address."
		case settings.KeepDefault(s):
			return "network.keep_default is on, and network.attach is empty.", "Set network.attach to the network for Fluxer's container, or clear network.keep_default."
		case len(settings.Aliases(s)) > 0:
			return "network.aliases is set, and network.attach is empty.", "Set network.attach to the network the names are for, or clear network.aliases."
		}
		return "", ""
	}
	if eng == nil {
		return "", ""
	}
	tool := strings.ToLower(eng.Kind.Name())
	info, ok, err := eng.Network(ctx, name)
	switch {
	case err != nil:
		return fmt.Sprintf("rexctl couldn't look up the network %s in %s.", name, eng.Kind.Name()), "Check that " + eng.Kind.Name() + " runs, then try again."
	case !ok:
		return fmt.Sprintf("%s has no network called %s.", eng.Kind.Name(), name),
			fmt.Sprintf("Create it first, for example with %s network create -d macvlan, or pick one that %s network ls shows.", tool, tool)
	case info.Driver == "host" || info.Driver == "null" || info.Driver == "none":
		return fmt.Sprintf("The network %s has no addresses of its own for containers.", name), "Pick a bridge, macvlan or ipvlan network."
	}
	if addr == "" {
		return "", ""
	}
	ip, err := netip.ParseAddr(addr)
	if err != nil {
		return fmt.Sprintf("network.address %s isn't an IP address.", addr), "Use an IP address, like 192.168.1.50."
	}
	ip = ip.Unmap()
	if len(info.Subnets) > 0 && !info.Holds(ip) {
		return fmt.Sprintf("%s isn't in the subnet of %s, which is %s.", addr, name, strings.Join(info.SubnetList(), " and ")),
			"Pick an address in that subnet, or clear network.address."
	}
	if slices.Contains(info.Gateways, ip) {
		return fmt.Sprintf("%s is the gateway of %s.", addr, name), "Pick another address in that subnet."
	}
	if user := info.Used[ip]; user != "" && !slices.Contains(own, user) {
		return fmt.Sprintf("%s is already in use on %s by the container %s.", addr, name, user), "Pick a free address, or stop that container."
	}
	return "", ""
}
