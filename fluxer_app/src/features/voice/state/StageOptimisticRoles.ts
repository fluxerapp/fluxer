// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import type {VoiceState} from '@app/features/gateway/types/GatewayVoiceTypes';
import {resolveStageRole, type StageRole} from '@app/features/voice/utils/StageUtils';
import {makeAutoObservable, observable} from 'mobx';

const CONFIRM_TIMEOUT_MS = 5000;

type StageRoleFields = Pick<VoiceState, 'channel_id' | 'suppress' | 'request_to_speak_timestamp'> & {
	readonly connection_id?: string | null;
};

export interface StageRoleMove {
	readonly token: number;
	readonly channelId: string;
	readonly connectionId: string;
	readonly userId: string;
	readonly role: StageRole;
}

class StageOptimisticRoles {
	revision = 0;
	private readonly moves = observable.map<string, StageRoleMove>(undefined, {deep: false});
	private readonly timers = new Map<string, ReturnType<typeof setTimeout>>();
	private lastToken = 0;

	constructor() {
		makeAutoObservable<StageOptimisticRoles, 'moves' | 'timers' | 'lastToken'>(
			this,
			{moves: false, timers: false, lastToken: false},
			{autoBind: true},
		);
	}

	begin(channelId: string, connectionId: string, userId: string, role: StageRole): number {
		this.lastToken += 1;
		const token = this.lastToken;
		this.clearTimer(connectionId);
		this.moves.set(connectionId, {token, channelId, connectionId, userId, role});
		this.revision += 1;
		this.timers.set(
			connectionId,
			setTimeout(() => this.release(token), CONFIRM_TIMEOUT_MS),
		);
		return token;
	}

	release(token: number): void {
		for (const [connectionId, move] of this.moves) {
			if (move.token === token) this.drop(connectionId);
		}
	}

	settleIfMatched(token: number, voiceState: StageRoleFields | null | undefined): void {
		for (const move of this.moves.values()) {
			if (move.token !== token) continue;
			if (voiceState?.channel_id === move.channelId && resolveStageRole(voiceState) === move.role) {
				this.drop(move.connectionId);
			}
			return;
		}
	}

	observe(voiceState: StageRoleFields): void {
		const connectionId = voiceState.connection_id;
		if (!connectionId) return;
		const move = this.moves.get(connectionId);
		if (!move) return;
		if (voiceState.channel_id !== move.channelId || resolveStageRole(voiceState) === move.role) {
			this.drop(connectionId);
		}
	}

	get(connectionId: string | null | undefined): StageRoleMove | null {
		if (!connectionId) return null;
		return this.moves.get(connectionId) ?? null;
	}

	inChannel(channelId: string): Array<StageRoleMove> {
		return [...this.moves.values()].filter((move) => move.channelId === channelId);
	}

	roleOf(voiceState: StageRoleFields | null | undefined): StageRole {
		const move = this.get(voiceState?.connection_id);
		if (move && voiceState?.channel_id === move.channelId) return move.role;
		return resolveStageRole(voiceState);
	}

	isSpeaker(voiceState: StageRoleFields | null | undefined): boolean {
		return this.roleOf(voiceState) === 'speaker';
	}

	reset(): void {
		for (const timer of this.timers.values()) clearTimeout(timer);
		this.timers.clear();
		this.moves.clear();
		this.revision += 1;
	}

	private drop(connectionId: string): void {
		this.clearTimer(connectionId);
		if (this.moves.delete(connectionId)) this.revision += 1;
	}

	private clearTimer(connectionId: string): void {
		const timer = this.timers.get(connectionId);
		if (timer === undefined) return;
		clearTimeout(timer);
		this.timers.delete(connectionId);
	}
}

const stageOptimisticRoles = new StageOptimisticRoles();

ResettableStates.register(stageOptimisticRoles, () => stageOptimisticRoles.reset());

export default stageOptimisticRoles;
