// SPDX-License-Identifier: AGPL-3.0-or-later

import type {
	CreatedRoom,
	GetParticipantResult,
	ILiveKitService,
	ListParticipantsResult,
	ListRoomsResult,
	UpdateParticipantOutcome,
} from '@app/api/infrastructure/ILiveKitService';
import type {VoiceRegionMetadata, VoiceServerRecord} from '@app/api/voice/VoiceModel';

export class DisabledLiveKitService implements ILiveKitService {
	async createToken(): Promise<{
		token: string;
		endpoint: string;
	}> {
		throw new Error('Voice is disabled');
	}

	async updateParticipant(): Promise<void> {}

	async updateParticipantOutcome(): Promise<UpdateParticipantOutcome> {
		return 'not_found';
	}

	isFluxerVoiceServer(): boolean {
		return false;
	}

	async muteMicrophoneTrack(): Promise<void> {}

	async disconnectParticipant(): Promise<void> {}

	async removeParticipant(): Promise<void> {}

	async getParticipant(): Promise<GetParticipantResult> {
		return {status: 'ok', participant: null};
	}

	async setParticipantPermission(): Promise<void> {}

	async createRoom(): Promise<CreatedRoom | null> {
		return null;
	}

	async deleteRoom(): Promise<void> {}

	async listRooms(): Promise<ListRoomsResult> {
		return {status: 'ok', rooms: [], unlisted: 0};
	}

	async listParticipants(): Promise<ListParticipantsResult> {
		return {status: 'ok', participants: []};
	}

	listServers(): Array<{regionId: string; serverId: string}> {
		return [];
	}

	listLiveKitServers(): Array<{regionId: string; serverId: string}> {
		return [];
	}

	getDefaultRegionId(): string | null {
		return null;
	}

	getRegionMetadata(): Array<VoiceRegionMetadata> {
		return [];
	}

	getServer(): VoiceServerRecord | null {
		return null;
	}
}
