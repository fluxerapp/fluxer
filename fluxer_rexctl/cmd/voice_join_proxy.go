// SPDX-License-Identifier: AGPL-3.0-or-later

package cmd

import (
	"context"
	"errors"
	"fmt"
	"net"
	"net/netip"
	"net/url"
	"strings"
	"time"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/voice"
)

func checkJoinEndpoint(domain, endpoint string) error {
	u, err := url.Parse(endpoint)
	if endpoint == "" || err != nil {
		return nil
	}
	d, err := url.Parse("https://" + domain)
	if err != nil || !strings.EqualFold(u.Hostname(), d.Hostname()) {
		return nil
	}
	if u.Path != "/livekit" && !strings.HasPrefix(u.Path, "/livekit/") {
		return nil
	}
	return ui.Refused(
		fmt.Sprintf("%s goes to the voice server inside Fluxer on %s, not to this machine.", endpoint, domain),
		"The single container already includes voice, so calls work without another server. To add this machine as a second voice server, use a hostname or path that your proxy sends to this machine, such as wss://voice.example.com.",
	)
}

func warnLoopbackProxy(ctx context.Context, app *App, plan *joinPlan) {
	s := plan.srv
	if s.Edge != voice.EdgeNone || !voice.HTTPBindPrivate(s.HTTPBind) || s.Hostname == "" {
		return
	}
	addrs := endpointAddresses(ctx, s.Hostname)
	own := append(voice.InterfaceAddresses(), plan.reach.PublicIPv4, plan.reach.PublicIPv6)
	if !voice.EndpointElsewhere(addrs, own) {
		return
	}
	where := fmt.Sprintf("%s points at %s, not this machine", s.Hostname, ui.JoinAnd(addrs))
	if _, err := netip.ParseAddr(s.Hostname); err == nil {
		where = fmt.Sprintf("%s isn't an address of this machine", s.Hostname)
	}
	app.UI.Warn(
		fmt.Sprintf("%s, and the port for your proxy listens only on %s.", where, voice.HTTPAddress(s.HTTPBind, s.HTTPPort)),
		"If your proxy runs on that machine, run the same command again with --http-bind and an address of this machine, or 0.0.0.0, so the proxy can connect.",
	)
}

func endpointAddresses(ctx context.Context, hostname string) []string {
	if a, err := netip.ParseAddr(hostname); err == nil {
		return []string{a.String()}
	}
	lctx, cancel := context.WithTimeout(ctx, 5*time.Second)
	defer cancel()
	addrs, err := net.DefaultResolver.LookupHost(lctx, hostname)
	if err != nil {
		return nil
	}
	return addrs
}

func proxyRouteText(srv *instance.VoiceServer) string {
	path := "/"
	if u, err := url.Parse(srv.Endpoint); err == nil && u.Path != "" {
		path = u.Path
	}
	return fmt.Sprintf("It has to send %s to %s on this machine with WebSocket upgrades and a read timeout of at least 120 seconds.", path, voice.ProxyTarget(srv.HTTPBind, srv.HTTPPort))
}

func endpointIsOurs(ctx context.Context, srv *instance.VoiceServer) error {
	_, err := voice.Load(ctx, srv.Engine, voice.HTTPBase(srv.Endpoint), "", srv.Key, srv.Secret, false)
	return err
}

func lowerFirst(s string) string {
	if s == "" {
		return s
	}
	return strings.ToLower(s[:1]) + s[1:]
}

func waitForProxySetup(ctx context.Context, app *App, srv *instance.VoiceServer, undo string) error {
	if srv.Edge != voice.EdgeNone || !app.UI.Interactive() || app.UI.Yes() || endpointIsOurs(ctx, srv) == nil {
		return nil
	}
	app.UI.Info("Set up your proxy for %s now. %s", srv.Endpoint, proxyRouteText(srv))
	ok, err := app.UI.Confirm("Is your proxy ready?", true)
	if err != nil {
		return err
	}
	if !ok {
		return ui.Refused(fmt.Sprintf("rexctl stopped before it checked %s.", srv.Endpoint), "Set up your proxy, then "+lowerFirst(undo))
	}
	return nil
}

func checkEndpointOwner(ctx context.Context, app *App, srv *instance.VoiceServer, undo string) error {
	if srv.Edge != voice.EdgeNone {
		return nil
	}
	msg := fmt.Sprintf("%s goes to another voice server, not the one on this machine.", srv.Endpoint)
	fix := "Check where your proxy sends it. " + proxyRouteText(srv)
	for {
		if !errors.Is(endpointIsOurs(ctx, srv), voice.ErrKeyRejected) {
			return nil
		}
		if !app.UI.Interactive() || app.UI.Yes() {
			return ui.Failed(msg, fix+" Then "+lowerFirst(undo))
		}
		app.UI.Warn(msg, fix)
		again, err := app.UI.Confirm("Check again?", true)
		if err != nil {
			return err
		}
		if !again {
			return ui.Failed(msg, fix+" Then "+lowerFirst(undo))
		}
		if err := waitForPublicEndpoint(ctx, srv.Endpoint, 2*time.Minute); err != nil {
			return ui.Wrap(err, fmt.Sprintf("%s doesn't respond.", srv.Endpoint), fix+" Then "+lowerFirst(undo))
		}
	}
}
