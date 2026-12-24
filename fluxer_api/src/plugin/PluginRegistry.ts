// SPDX-License-Identifier: AGPL-3.0-or-later

import type {HonoApp} from '@app/api/types/HonoEnv';
import type {ApiPlugin, PluginContext, PluginMode} from '@app/plugin/ApiPlugin';
import {installedPlugins} from '@app/plugin/InstalledPlugins';

function routeKey(route: {method: string; path: string}): string {
	return `${route.method} ${route.path}`;
}

class PluginRegistry {
	private loaded: ReadonlyArray<ApiPlugin> | null = null;
	private readonly owners = new Map<string, string>();
	private readonly ownRoutes = new Set<unknown>();
	private readonly started = new Map<PluginMode, Array<ApiPlugin>>();

	constructor(private readonly load: () => ReadonlyArray<ApiPlugin>) {}

	private installed(): ReadonlyArray<ApiPlugin> {
		if (this.loaded) return this.loaded;
		const installed = this.load();
		const names = new Set(installed.map((plugin) => plugin.name));
		if (names.size !== installed.length) throw new Error('Two installed plugins share a name');
		this.loaded = installed;
		return installed;
	}

	routes(app: HonoApp): void {
		this.owners.clear();
		this.ownRoutes.clear();
		for (const plugin of this.installed()) {
			if (!plugin.routes) continue;
			const before = app.routes.length;
			plugin.routes(app);
			for (const route of app.routes.slice(before)) {
				if (route.method === 'ALL') throw new Error(`Plugin ${plugin.name} registers middleware on ${route.path}`);
				const owner = this.owners.get(routeKey(route));
				if (owner && owner !== plugin.name) {
					throw new Error(`Plugins ${owner} and ${plugin.name} both register ${routeKey(route)}`);
				}
				this.owners.set(routeKey(route), plugin.name);
				this.ownRoutes.add(route);
			}
		}
	}

	assertNoOverlap(app: HonoApp): void {
		for (const route of app.routes) {
			if (this.ownRoutes.has(route) || route.method === 'ALL') continue;
			const owner = this.owners.get(routeKey(route));
			if (owner) throw new Error(`Plugin ${owner} shadows the public route ${routeKey(route)}`);
		}
	}

	async start(context: PluginContext): Promise<void> {
		const started: Array<ApiPlugin> = [];
		this.started.set(context.mode, started);
		for (const plugin of this.installed()) {
			await plugin.start?.(context);
			started.push(plugin);
		}
	}

	async stop(mode: PluginMode): Promise<void> {
		const started = this.started.get(mode) ?? [];
		this.started.delete(mode);
		for (const plugin of started.reverse()) {
			await plugin.stop?.(mode);
		}
	}
}

export const plugins = new PluginRegistry(installedPlugins);
