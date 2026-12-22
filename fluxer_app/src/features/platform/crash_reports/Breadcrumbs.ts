// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	CRASH_BREADCRUMB_NAME_PATTERN,
	CRASH_REPORT_MAX_BREADCRUMB_AGE_MS,
	CRASH_REPORT_MAX_BREADCRUMBS,
	type CrashBreadcrumb,
	type CrashBreadcrumbType,
} from '@app/features/platform/crash_reports/CrashReportPayload';
import {reaction} from 'mobx';

interface RecordedBreadcrumb {
	readonly type: CrashBreadcrumbType;
	readonly name: string;
	readonly at: number;
}

const recorded: Array<RecordedBreadcrumb> = [];
let listenersInstalled = false;
let voiceInstalled = false;

export function recordCrashBreadcrumb(type: CrashBreadcrumbType, name: string): void {
	if (!CRASH_BREADCRUMB_NAME_PATTERN.test(name)) return;
	const last = recorded[recorded.length - 1];
	if (last !== undefined && last.type === type && last.name === name) return;
	recorded.push({type, name, at: Date.now()});
	if (recorded.length > CRASH_REPORT_MAX_BREADCRUMBS) {
		recorded.shift();
	}
}

export function snapshotCrashBreadcrumbs(crashedAt: number): Array<CrashBreadcrumb> {
	return recorded
		.filter((entry) => entry.at <= crashedAt && crashedAt - entry.at <= CRASH_REPORT_MAX_BREADCRUMB_AGE_MS)
		.map((entry) => ({type: entry.type, name: entry.name, ms_before: crashedAt - entry.at}));
}

export function installCrashBreadcrumbListeners(): void {
	if (listenersInstalled || typeof window === 'undefined') return;
	listenersInstalled = true;
	document.addEventListener('visibilitychange', () => {
		recordCrashBreadcrumb('visibility', document.visibilityState === 'hidden' ? 'hidden' : 'visible');
	});
	window.addEventListener('online', () => recordCrashBreadcrumb('network', 'online'));
	window.addEventListener('offline', () => recordCrashBreadcrumb('network', 'offline'));
}

export async function installVoiceCrashBreadcrumbs(): Promise<void> {
	if (voiceInstalled) return;
	voiceInstalled = true;
	const {default: MediaEngine} = await import('@app/features/voice/engine/MediaEngineFacade');
	reaction(
		() => {
			if (MediaEngine.connected) return 'connected';
			if (MediaEngine.reconnecting) return 'reconnecting';
			if (MediaEngine.connecting) return 'connecting';
			return 'disconnected';
		},
		(state) => recordCrashBreadcrumb('voice', state),
	);
}
