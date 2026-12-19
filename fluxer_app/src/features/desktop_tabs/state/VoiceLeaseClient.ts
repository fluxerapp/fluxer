// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import {getDesktopTabsBridge, isDesktopTabsActive} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import {Logger} from '@app/features/platform/utils/AppLogger';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {observable, reaction, runInAction} from 'mobx';

const logger = new Logger('VoiceLeaseClient');

type LeaseState = {readonly kind: 'none'} | {readonly kind: 'held'; readonly gen: number; readonly since: number};

const leaseBox = observable.box<LeaseState>({kind: 'none'}, {deep: false});
let leaveCurrentCall: (() => Promise<void>) | null = null;
let keepDepth = 0;
let acquiring = 0;
let yielding = 0;

export interface DesktopVoiceLease {
	readonly held: () => boolean;
}

const UNMANAGED_LEASE: DesktopVoiceLease = {held: () => true};

function setLease(next: LeaseState): void {
	runInAction(() => leaseBox.set(next));
}

export function desktopVoiceCallSince(): number | null {
	const current = leaseBox.get();
	return current.kind === 'held' ? current.since : null;
}

function voiceActive(): boolean {
	return VoiceRuntime.connected || VoiceRuntime.connecting || VoiceRuntime.channelId !== null;
}

export async function acquireDesktopVoiceLease(channelName: string): Promise<DesktopVoiceLease | null> {
	const bridge = getDesktopTabsBridge();
	if (bridge === null || !isDesktopTabsActive()) return UNMANAGED_LEASE;
	acquiring += 1;
	let result: Awaited<ReturnType<typeof bridge.voice.acquire>>;
	try {
		result = await bridge.voice.acquire({channel: channelName});
	} catch (error) {
		logger.warn('The shell refused the call lease', error);
		return null;
	} finally {
		acquiring -= 1;
	}
	if (!result.granted) {
		logger.info('Another account kept its call');
		return null;
	}
	const gen = result.gen;
	setLease({kind: 'held', gen, since: result.since});
	return {
		held: () => {
			const current = leaseBox.get();
			return current.kind === 'held' && current.gen === gen;
		},
	};
}

export async function keepDesktopVoiceLeaseDuring<T>(run: () => Promise<T>): Promise<T> {
	keepDepth += 1;
	try {
		return await run();
	} finally {
		keepDepth -= 1;
		settleDesktopVoiceLease();
	}
}

function settleDesktopVoiceLease(): void {
	if (keepDepth !== 0) return;
	if (voiceActive()) claimLeaseIfUnleased();
	else releaseDesktopVoiceLease();
}

function releaseDesktopVoiceLease(): void {
	const current = leaseBox.get();
	if (current.kind !== 'held') return;
	setLease({kind: 'none'});
	getDesktopTabsBridge()?.voice.release(current.gen);
}

function claimLeaseIfUnleased(): void {
	const leaveCall = leaveCurrentCall;
	if (leaveCall === null || keepDepth > 0 || acquiring > 0 || yielding > 0) return;
	if (leaseBox.get().kind !== 'none') return;
	void claimLeaseForUnleasedCall(leaveCall);
}

async function claimLeaseForUnleasedCall(leaveCall: () => Promise<void>): Promise<void> {
	const channelId = VoiceRuntime.channelId;
	const lease = await acquireDesktopVoiceLease(channelId === null ? '' : (Channels.getChannel(channelId)?.name ?? ''));
	if (lease !== null) {
		settleDesktopVoiceLease();
		return;
	}
	logger.info('Leaving a call that started without the call lease');
	await leaveCall().catch((error: unknown) => logger.warn('Failed to leave a call that has no call lease', error));
}

export function installDesktopVoiceLease(leaveCall: () => Promise<void>): void {
	const bridge = getDesktopTabsBridge();
	if (leaveCurrentCall !== null || bridge === null || !isDesktopTabsActive()) return;
	leaveCurrentCall = leaveCall;
	reaction(voiceActive, (active) => {
		if (active) claimLeaseIfUnleased();
		else settleDesktopVoiceLease();
	});
	bridge.voice.onRevoked((gen) => {
		yielding += 1;
		setLease({kind: 'none'});
		leaveCall()
			.then(
				() => {
					if (voiceActive()) {
						logger.warn('Still in the call after another account took it, leaving it to the shell to end');
						return;
					}
					bridge.voice.ack(gen);
				},
				(error: unknown) => logger.warn('Failed to leave the call after another account took it', error),
			)
			.finally(() => {
				yielding -= 1;
			});
	});
}
