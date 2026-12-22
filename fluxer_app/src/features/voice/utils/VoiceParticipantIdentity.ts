// SPDX-License-Identifier: AGPL-3.0-or-later

export interface ParsedVoiceParticipantIdentity {
	userId: string;
	connectionId: string;
}

type MirrorConnectionResolver = (userId: string) => string | null;

let mirrorConnectionResolver: MirrorConnectionResolver | null = null;

export function setStageMirrorConnectionResolver(resolver: MirrorConnectionResolver | null): void {
	mirrorConnectionResolver = resolver;
}

export function parseVoiceParticipantIdentity(identity: string): ParsedVoiceParticipantIdentity {
	const mirror = identity.match(/^m:(\d+)(?::(.+))?$/);
	if (mirror) {
		const userId = mirror[1] ?? '';
		const connectionId = mirror[2] ?? mirrorConnectionResolver?.(userId) ?? '';
		return {userId, connectionId};
	}
	const match = identity.match(/^user_(\d+)_(.+)$/);
	return {userId: match?.[1] ?? '', connectionId: match?.[2] ?? ''};
}

export function buildVoiceParticipantIdentity(userId: string, connectionId: string): string {
	return `user_${userId}_${connectionId}`;
}
