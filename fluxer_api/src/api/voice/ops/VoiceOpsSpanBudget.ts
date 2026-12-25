// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	VOICE_MIGRATE_LINK_CAPABILITY_PREFIX,
	VOICE_MIGRATE_SPAN_SATELLITES_ENVELOPE,
	VOICE_MIGRATE_SPAN_SATELLITES_LEGACY,
	VOICE_MIGRATE_WIDE_SPAN_LINK_MINOR,
} from '@fluxer/constants/src/VoiceOpsConstants';
import {ROOM_CONNECTIONS_CEILING} from '@fluxer/schema/src/domains/admin/FluxerVoiceSchemas';

export interface VoiceSpanMemberLoad {
	egressBudgetBps: number | null;
	linkBps: number | null;
	roomHardMax: number | null;
	linkMinor: number | null;
}

export interface VoiceRoomTopologyLimits {
	satellites: number;
	ownersHint: number;
}

export const VOICE_ROOM_TOPOLOGY_PROTOCOL_LIMITS: VoiceRoomTopologyLimits = {
	satellites: VOICE_MIGRATE_SPAN_SATELLITES_LEGACY,
	ownersHint: ROOM_CONNECTIONS_CEILING,
};

export function voiceSpanLinkMinor(capabilities: ReadonlyArray<string>): number | null {
	let minor: number | null = null;
	for (const capability of capabilities) {
		if (!capability.startsWith(VOICE_MIGRATE_LINK_CAPABILITY_PREFIX)) continue;
		const digits = capability.slice(VOICE_MIGRATE_LINK_CAPABILITY_PREFIX.length);
		if (!/^(0|[1-9][0-9]{0,4})$/.test(digits)) continue;
		minor = Math.max(minor ?? 0, Number(digits));
	}
	return minor;
}

function voiceSpanSatellitesProtocolMax(members: ReadonlyArray<VoiceSpanMemberLoad>): number {
	const wide =
		members.length > 0 &&
		members.every((member) => member.linkMinor !== null && member.linkMinor >= VOICE_MIGRATE_WIDE_SPAN_LINK_MINOR);
	return wide ? VOICE_MIGRATE_SPAN_SATELLITES_ENVELOPE : VOICE_MIGRATE_SPAN_SATELLITES_LEGACY;
}

function voiceSpanSatellitesMax(members: ReadonlyArray<VoiceSpanMemberLoad>, linkShare: number): number {
	let bound = voiceSpanSatellitesProtocolMax(members);
	for (const member of members) {
		const {egressBudgetBps, linkBps} = member;
		if (egressBudgetBps === null || egressBudgetBps <= 0 || linkBps === null || linkBps <= 0) continue;
		bound = Math.min(bound, Math.floor((egressBudgetBps * linkShare) / linkBps));
	}
	return Math.max(0, bound);
}

function voiceSpanOwnersHintMax(satellites: ReadonlyArray<VoiceSpanMemberLoad>): number {
	let total = 0;
	for (const satellite of satellites) {
		if (satellite.roomHardMax === null) return ROOM_CONNECTIONS_CEILING;
		total += satellite.roomHardMax;
	}
	return total;
}

export function voiceRoomTopologyLimits(
	members: ReadonlyArray<VoiceSpanMemberLoad>,
	linkShare: number,
): VoiceRoomTopologyLimits {
	return {
		satellites: voiceSpanSatellitesMax(members, linkShare),
		ownersHint: voiceSpanOwnersHintMax(members.slice(1)),
	};
}
