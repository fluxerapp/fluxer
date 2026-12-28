// SPDX-License-Identifier: AGPL-3.0-or-later

export interface VoiceParticipantRowGroup<T> {
	readonly key: string;
	readonly members: Array<T>;
}

export function groupVoiceParticipantRows<T>(
	members: Iterable<T>,
	userIdOf: (member: T) => string,
): Array<VoiceParticipantRowGroup<T>> {
	const rows = new Map<string, VoiceParticipantRowGroup<T>>();
	for (const member of members) {
		const key = userIdOf(member);
		const row = rows.get(key);
		if (row) row.members.push(member);
		else rows.set(key, {key, members: [member]});
	}
	return Array.from(rows.values());
}
