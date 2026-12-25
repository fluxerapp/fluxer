// SPDX-License-Identifier: AGPL-3.0-or-later

export interface LiveStageCardCandidate {
	readonly channelId: string;
	readonly audience: number;
	readonly position: number;
}

function rank(channelId: string, connectedId: string | null, selectedId: string | null): number {
	if (channelId === connectedId) return 0;
	if (channelId === selectedId) return 1;
	return 2;
}

export function pickLiveStageCard<T extends LiveStageCardCandidate>(
	candidates: ReadonlyArray<T>,
	connectedId: string | null,
	selectedId: string | null,
): T | null {
	const ranked = [...candidates].sort(
		(a, b) =>
			rank(a.channelId, connectedId, selectedId) - rank(b.channelId, connectedId, selectedId) ||
			b.audience - a.audience ||
			a.position - b.position,
	);
	return ranked[0] ?? null;
}
