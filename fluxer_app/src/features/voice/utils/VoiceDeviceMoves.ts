// SPDX-License-Identifier: AGPL-3.0-or-later

interface VoiceDeviceMoveTarget {
	readonly isSelf: boolean;
	readonly connectionId: string | null;
	readonly connectionIds: ReadonlyArray<string>;
	readonly localConnectionId: string | null;
}

interface VoiceMemberMove {
	readonly channel_id: string | null;
	readonly connection_id?: string;
}

interface VoiceDeviceMoveActions {
	joinHere(channelId: string): Promise<void>;
	moveOwnDevices(connectionIds: ReadonlyArray<string>, channelId: string): Promise<void>;
	moveMember(move: VoiceMemberMove): Promise<void>;
}

export async function moveVoiceDevices(
	target: VoiceDeviceMoveTarget,
	channelId: string,
	actions: VoiceDeviceMoveActions,
): Promise<void> {
	if (target.connectionIds.length > 0) {
		if (target.isSelf) {
			await actions.moveOwnDevices(target.connectionIds, channelId);
			return;
		}
		for (const connectionId of target.connectionIds) {
			await actions.moveMember({channel_id: channelId, connection_id: connectionId});
		}
		return;
	}
	if (target.isSelf) {
		if (target.connectionId !== null && target.connectionId !== target.localConnectionId) {
			await actions.moveOwnDevices([target.connectionId], channelId);
			return;
		}
		await actions.joinHere(channelId);
		return;
	}
	await actions.moveMember(
		target.connectionId === null
			? {channel_id: channelId}
			: {channel_id: channelId, connection_id: target.connectionId},
	);
}

export function disconnectAllMemberDevices(moveMember: VoiceDeviceMoveActions['moveMember']): Promise<void> {
	return moveMember({channel_id: null});
}
