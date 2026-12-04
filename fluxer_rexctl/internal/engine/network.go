// SPDX-License-Identifier: AGPL-3.0-or-later

package engine

import (
	"context"
	"net/netip"
	"strings"

	cerrdefs "github.com/containerd/errdefs"
	"github.com/moby/moby/api/types/network"
	"github.com/moby/moby/client"
)

type NetworkInfo struct {
	Name     string
	Driver   string
	Subnets  []netip.Prefix
	Gateways []netip.Addr
	Used     map[netip.Addr]string
}

func (n NetworkInfo) Holds(addr netip.Addr) bool {
	for _, p := range n.Subnets {
		if p.Contains(addr) {
			return true
		}
	}
	return false
}

func (n NetworkInfo) SubnetList() []string {
	out := make([]string, len(n.Subnets))
	for i, p := range n.Subnets {
		out[i] = p.String()
	}
	return out
}

func (e *Engine) Network(ctx context.Context, name string) (NetworkInfo, bool, error) {
	c, err := e.api()
	if err != nil {
		return NetworkInfo{}, false, err
	}
	res, err := c.NetworkInspect(ctx, name, client.NetworkInspectOptions{})
	if cerrdefs.IsNotFound(err) {
		return NetworkInfo{}, false, nil
	}
	if err != nil {
		return NetworkInfo{}, false, e.single("network inspect", err)
	}
	n := res.Network
	out := NetworkInfo{Name: n.Name, Driver: n.Driver, Used: map[netip.Addr]string{}}
	for _, cfg := range n.IPAM.Config {
		if cfg.Subnet.IsValid() {
			out.Subnets = append(out.Subnets, cfg.Subnet)
		}
		switch {
		case cfg.Gateway.IsValid():
			out.Gateways = append(out.Gateways, cfg.Gateway)
		case cfg.Subnet.IsValid():
			out.Gateways = append(out.Gateways, cfg.Subnet.Masked().Addr().Next())
		}
	}
	for _, ep := range n.Containers {
		for _, p := range []netip.Prefix{ep.IPv4Address, ep.IPv6Address} {
			if p.IsValid() {
				out.Used[p.Addr()] = strings.TrimPrefix(ep.Name, "/")
			}
		}
	}
	return out, true, nil
}

func endpoint(addr string, priority int, aliases []string) *network.EndpointSettings {
	ep := &network.EndpointSettings{GwPriority: priority, Aliases: aliases}
	a, err := netip.ParseAddr(addr)
	if err != nil {
		return ep
	}
	if a.Is4() {
		ep.IPAMConfig = &network.EndpointIPAMConfig{IPv4Address: a}
	} else {
		ep.IPAMConfig = &network.EndpointIPAMConfig{IPv6Address: a}
	}
	return ep
}

func (e *Engine) connectSecond(ctx context.Context, s SingleSpec) error {
	if s.Network == "" || !s.KeepDefault {
		return nil
	}
	c, err := e.api()
	if err != nil {
		return err
	}
	_, err = c.NetworkConnect(ctx, s.Network, client.NetworkConnectOptions{Container: s.Name, EndpointConfig: endpoint(s.Address, -1, s.Aliases)})
	return e.single("network connect", err)
}
