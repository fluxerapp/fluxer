// SPDX-License-Identifier: AGPL-3.0-or-later

import type {HonoApp} from '@app/api/types/HonoEnv';
import type {JetStreamConnectionManager} from '@pkgs/nats/src/JetStreamConnectionManager';

export type PluginMode = 'api' | 'worker';

export interface PluginContext {
	readonly mode: PluginMode;
	readonly nats: JetStreamConnectionManager | null;
}

export interface ApiPlugin {
	readonly name: string;
	routes?(app: HonoApp): void;
	start?(context: PluginContext): Promise<void>;
	stop?(mode: PluginMode): Promise<void>;
}
