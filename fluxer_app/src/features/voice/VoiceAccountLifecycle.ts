// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/features/platform/utils/AppLogger';
import {protectedDAVEIdentityDatabase} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import MediaEngine from '@app/features/voice/engine/MediaEngineFacade';
import {mayHoldSavedVoiceIdentity} from '@app/features/voice/state/VoiceSavedIdentity';
import VoiceSessionRestore, {type VoiceSessionRestoreSnapshot} from '@app/features/voice/state/VoiceSessionRestore';
import {
	VoiceAccountExitReason,
	type VoiceAccountExitRequest,
	type VoiceAccountIdentity,
} from '@app/features/voice/VoiceAccountLifecyclePort';

const logger = new Logger('VoiceAccountLifecycle');

function snapshotToRestoreAfterExit(
	request: VoiceAccountExitRequest,
): Omit<VoiceSessionRestoreSnapshot, 'updatedAt'> | null {
	if (request.reason !== VoiceAccountExitReason.ACCOUNT_SWITCH) {
		return null;
	}
	const snapshot = VoiceSessionRestore.getSnapshotForUser(request.userId);
	if (snapshot === null) {
		return null;
	}
	return {
		userId: snapshot.userId,
		guildId: snapshot.guildId,
		channelId: snapshot.channelId,
		selfVideo: snapshot.selfVideo,
		selfStream: snapshot.selfStream,
	};
}

export async function leaveVoiceChannelForAccountExit(request: VoiceAccountExitRequest): Promise<void> {
	const retained = snapshotToRestoreAfterExit(request);
	await MediaEngine.disconnectFromVoiceChannel('user');
	MediaEngine.dismissFailedVoiceConnection();
	if (retained !== null) {
		VoiceSessionRestore.saveSnapshot(retained);
	}
	if (request.reason !== VoiceAccountExitReason.ACCOUNT_SWITCH) {
		await deleteSavedVoiceIdentity(request.accountKey);
	}
}

export async function deleteSavedVoiceIdentity(accountKey: string): Promise<void> {
	if (!mayHoldSavedVoiceIdentity()) return;
	try {
		const {deleteDAVEIdentityAccountData} = await import(
			/* webpackChunkName: "fluxer-voice-identity" */ '@fluxer/voice_client/e2ee'
		);
		await deleteDAVEIdentityAccountData(accountKey, protectedDAVEIdentityDatabase);
	} catch (error) {
		logger.warn('Failed to delete the saved voice identity of an account', error);
	}
}

export async function suspendVoiceForAccountRestriction(_account: VoiceAccountIdentity): Promise<void> {
	await MediaEngine.disconnectFromVoiceChannel('server');
}
