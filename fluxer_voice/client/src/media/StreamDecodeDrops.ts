// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ParticipantKey} from '../protocol/MediaEngineTypes';
import type {PumpStreamDecodeDrops, PumpStreamSource} from './MediaPumpProtocol';

function streamId(key: ParticipantKey, source: PumpStreamSource): string {
	return `${key.userId}:${key.sessionId}:${source}`;
}

export class StreamDecodeDrops {
	private readonly drops = new Map<string, PumpStreamDecodeDrops>();

	add(key: ParticipantKey, source: PumpStreamSource): void {
		const id = streamId(key, source);
		const previous = this.drops.get(id);
		this.drops.set(id, {
			key: {userId: key.userId, sessionId: key.sessionId},
			source,
			drops: (previous?.drops ?? 0) + 1,
		});
	}

	forgetParticipant(key: ParticipantKey): void {
		for (const [id, entry] of this.drops) {
			if (entry.key.userId === key.userId && entry.key.sessionId === key.sessionId) {
				this.drops.delete(id);
			}
		}
	}

	clear(): void {
		this.drops.clear();
	}

	snapshot(): Array<PumpStreamDecodeDrops> {
		return [...this.drops.values()];
	}
}
