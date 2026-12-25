// SPDX-License-Identifier: AGPL-3.0-or-later

interface StageAudienceOrderRow {
	readonly connectionId: string;
	readonly moderator: boolean;
}

interface Joined {
	readonly channelId: string;
	readonly at: number;
}

export class StageJoinOrder {
	private readonly joined = new Map<string, Joined>();
	private next = 0;

	at(channelId: string, connectionId: string): number {
		const found = this.joined.get(connectionId);
		if (found?.channelId === channelId) return found.at;
		const at = this.next++;
		this.joined.set(connectionId, {channelId, at});
		return at;
	}

	forget(connectionId: string): void {
		this.joined.delete(connectionId);
	}

	clear(): void {
		this.joined.clear();
	}
}

export function sortStageAudience<T extends StageAudienceOrderRow>(
	channelId: string,
	rows: Array<T>,
	order: StageJoinOrder,
): Array<T> {
	const at = new Map(rows.map((row) => [row.connectionId, order.at(channelId, row.connectionId)]));
	return rows.sort((left, right) => {
		if (left.moderator !== right.moderator) return left.moderator ? -1 : 1;
		return (at.get(left.connectionId) ?? 0) - (at.get(right.connectionId) ?? 0);
	});
}
