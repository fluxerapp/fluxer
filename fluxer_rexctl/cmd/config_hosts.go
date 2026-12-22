// SPDX-License-Identifier: AGPL-3.0-or-later

package cmd

import (
	"context"
	"fmt"
	"slices"
	"strings"

	"github.com/spf13/cobra"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/deploy"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	rt "github.com/fluxerapp/fluxer/fluxer_rexctl/internal/runtime"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

func newConfigHostsCmd(app *App) *cobra.Command {
	c := &cobra.Command{
		Use:   "hosts",
		Short: "List, add or remove host entries for Fluxer's container",
		Long: "List the host entries of Fluxer's container. A host entry gives a hostname an address inside the container, such as your own database server when DNS doesn't know it. " +
			"Write each one as name:address, with an IPv4 or IPv6 address, or with host-gateway for this machine. rexctl recreates the container when you add or remove one.\n\n" +
			"This works for an instance in one container. Under systemd, add the entries to /etc/hosts instead.",
		Example: `rexctl config hosts
rexctl config hosts add postgres.example.com:192.0.2.10
rexctl config hosts add auth.example.com:host-gateway
rexctl config hosts remove postgres.example.com`,
		Args: noArgs,
	}
	app.jsonFlag(c)
	c.RunE = func(c *cobra.Command, _ []string) error { return listHosts(c.Context(), app) }
	c.AddCommand(newConfigHostsAddCmd(app), newConfigHostsRemoveCmd(app))
	return c
}

func newConfigHostsAddCmd(app *App) *cobra.Command {
	return &cobra.Command{
		Use:     "add <name:address>...",
		Short:   "Add host entries to Fluxer's container",
		Long:    "Add host entries to Fluxer's container, then recreate it. Write each one as name:address, with an IPv4 or IPv6 address, or with host-gateway for this machine.",
		Example: "rexctl config hosts add postgres.example.com:fd00:30::129\nrexctl config hosts add auth.example.com:host-gateway",
		Args:    hostArgs,
		RunE: func(c *cobra.Command, args []string) error {
			var add []string
			for _, a := range args {
				entry, err := rt.HostEntry(a)
				if err != nil {
					return ui.Usage(fmt.Sprintf("rexctl can't read the host entry %s. Write it as name:address, with an IP address or host-gateway.", a))
				}
				if !slices.Contains(add, entry) {
					add = append(add, entry)
				}
			}
			return changeHosts(c.Context(), app, func(hosts []string) []string {
				for _, h := range add {
					if !slices.Contains(hosts, h) {
						hosts = append(hosts, h)
					}
				}
				return hosts
			}, "Fluxer's container already has these host entries. Nothing changed.")
		},
	}
}

func newConfigHostsRemoveCmd(app *App) *cobra.Command {
	return &cobra.Command{
		Use:     "remove <name or name:address>...",
		Short:   "Remove host entries from Fluxer's container",
		Long:    "Remove host entries from Fluxer's container, then recreate it. Pass a hostname to remove every entry for it, or name:address to remove one.",
		Example: "rexctl config hosts remove postgres.example.com\nrexctl config hosts remove postgres.example.com:192.0.2.10",
		Args:    hostArgs,
		RunE: func(c *cobra.Command, args []string) error {
			return changeHosts(c.Context(), app, func(hosts []string) []string {
				return slices.DeleteFunc(hosts, func(h string) bool {
					return slices.ContainsFunc(args, func(a string) bool { return hostMatches(h, a) })
				})
			}, "Fluxer's container has no host entries that match. Nothing changed.")
		},
	}
}

func hostArgs(c *cobra.Command, args []string) error {
	if len(args) == 0 {
		return ui.Usage("Pass at least one host entry, such as postgres.example.com:192.0.2.10.")
	}
	return nil
}

func hostMatches(entry, arg string) bool {
	arg = strings.TrimSpace(arg)
	if !strings.ContainsAny(arg, ":=") {
		return strings.EqualFold(rt.HostOf(entry), arg)
	}
	norm, err := rt.HostEntry(arg)
	return err == nil && norm == entry
}

func hostsRefused(r rt.Runtime) error {
	switch r.Kind() {
	case rt.Compose:
		return ui.Refused("This instance runs on the older Docker Compose layout, where "+instance.CustomCompose+" gives the containers their host entries.", "Add them under extra_hosts with rexctl config edit --compose.")
	case rt.Native:
		return ui.Refused("This instance runs under systemd, so it has no container for host entries.", "Add them to "+etcHosts+" on this machine.")
	}
	return nil
}

func listHosts(ctx context.Context, app *App) error {
	inst, r, ok, err := app.instanceRuntime(ctx, false)
	if err != nil || !ok {
		return err
	}
	if err := hostsRefused(r); err != nil {
		return err
	}
	hosts := slices.Clone(inst.State.ExtraHosts)
	if app.Flags.JSON {
		return app.UI.JSON(map[string][]string{"hosts": append([]string{}, hosts...)})
	}
	if len(hosts) == 0 {
		app.UI.Info("Fluxer's container has no host entries. Add one with rexctl config hosts add name:address.")
		return nil
	}
	for _, h := range hosts {
		app.UI.Result(h)
	}
	return nil
}

func changeHosts(ctx context.Context, app *App, change func([]string) []string, unchanged string) error {
	inst, r, ok, err := app.instanceRuntime(ctx, true)
	if err != nil || !ok {
		return err
	}
	if err := hostsRefused(r); err != nil {
		return err
	}
	return app.LockedWaiting(ctx, inst, func() error {
		if err := app.prepare(inst); err != nil {
			return err
		}
		if inst.State.Upgrade != nil {
			return ui.Refused("An upgrade of this instance hasn't finished.", "Run rexctl upgrade to finish it, then try again.")
		}
		if err := deploy.Changeable(inst); err != nil {
			return err
		}
		before := slices.Clone(inst.State.ExtraHosts)
		after := change(slices.Clone(before))
		if slices.Equal(before, after) {
			app.UI.OK("%s", unchanged)
			return nil
		}
		if running(inst) {
			ok, err := app.UI.ConfirmWith(ui.Question{Text: "Recreate Fluxer's container with these host entries?", Detail: "Fluxer is down until the new container is ready.", Default: true})
			if err != nil {
				return err
			}
			if !ok {
				app.UI.Info("Nothing changed.")
				return nil
			}
		}
		inst.State.ExtraHosts = after
		if len(after) == 0 {
			inst.State.ExtraHosts = nil
		}
		if err := saveInstance(inst); err != nil {
			inst.State.ExtraHosts = before
			return err
		}
		if !running(inst) {
			app.UI.OK("Saved the host entries. Fluxer's container gets them when it starts.")
			return nil
		}
		return app.UI.Step(ctx, "Recreating Fluxer's container", func(ctx context.Context, s *ui.Step) error {
			if err := r.Restart(ctx, s, nil); err != nil {
				return err
			}
			s.Done("Recreated Fluxer's container with the new host entries.")
			return nil
		})
	})
}
