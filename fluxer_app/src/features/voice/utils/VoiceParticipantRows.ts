// SPDX-License-Identifier: AGPL-3.0-or-later

interface VoiceParticipantRowMember {
	readonly key: string;
	readonly userId: string;
	readonly isSelf: boolean;
}

export interface VoiceParticipantRowGroup<T> {
	readonly key: string;
	readonly members: Array<T>;
}

export function voiceParticipantRowKey(member: VoiceParticipantRowMember): string {
	return member.isSelf ? member.key : member.userId;
}

export function groupVoiceParticipantRows<T>(
	members: Iterable<T>,
	describe: (member: T) => VoiceParticipantRowMember,
): Array<VoiceParticipantRowGroup<T>> {
	const rows = new Map<string, VoiceParticipantRowGroup<T>>();
	for (const member of members) {
		const key = voiceParticipantRowKey(describe(member));
		const row = rows.get(key);
		if (row) row.members.push(member);
		else rows.set(key, {key, members: [member]});
	}
	return Array.from(rows.values());
}
