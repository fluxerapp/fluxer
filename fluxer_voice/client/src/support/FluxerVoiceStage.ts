// SPDX-License-Identifier: AGPL-3.0-or-later

export const FluxerVoiceStageRole = Object.freeze({
	SPEAKER: 'speaker',
	AUDIENCE: 'audience',
} as const);

export type FluxerVoiceStageRole = (typeof FluxerVoiceStageRole)[keyof typeof FluxerVoiceStageRole];

export interface FluxerVoiceStageJoin {
	readonly role: FluxerVoiceStageRole;
	readonly receiveOnly: boolean;
}

export function fluxerVoiceStageJoin(
	stageChannel: boolean,
	stageRole: FluxerVoiceStageRole | null,
): FluxerVoiceStageJoin | null {
	if (!stageChannel || stageRole === null) return null;
	return {role: stageRole, receiveOnly: stageRole === FluxerVoiceStageRole.AUDIENCE};
}

export interface FluxerVoiceStageVoiceState {
	readonly connection_id?: string | null;
	readonly channel_id?: string | null;
	readonly suppress?: boolean;
	readonly request_to_speak_timestamp?: string | null;
	readonly version?: number;
}

export interface FluxerVoiceStagePromotion {
	readonly generation: number;
	current(): boolean;
}

export interface FluxerVoiceStagePorts {
	setReceiveOnly(receiveOnly: boolean): void;
	promoted(promotion: FluxerVoiceStagePromotion): void;
	demoted(): void;
}

function isFluxerVoiceStageSpeaker(state: FluxerVoiceStageVoiceState): boolean {
	return state.suppress === false && state.request_to_speak_timestamp == null;
}

export function fluxerVoiceStageRoleOf(state: FluxerVoiceStageVoiceState | null): FluxerVoiceStageRole {
	return state !== null && isFluxerVoiceStageSpeaker(state)
		? FluxerVoiceStageRole.SPEAKER
		: FluxerVoiceStageRole.AUDIENCE;
}

export class FluxerVoiceStagePublishGate {
	private receiveOnlyValue: boolean;
	private roleValue: FluxerVoiceStageRole;
	private generationValue = 0;
	private lastVersion = Number.NEGATIVE_INFINITY;
	private disposed = false;

	constructor(
		join: FluxerVoiceStageJoin,
		private readonly connectionId: string,
		private readonly ports: FluxerVoiceStagePorts,
	) {
		this.receiveOnlyValue = join.receiveOnly;
		this.roleValue = join.role;
	}

	get receiveOnly(): boolean {
		return this.receiveOnlyValue;
	}

	get role(): FluxerVoiceStageRole {
		return this.roleValue;
	}

	get generation(): number {
		return this.generationValue;
	}

	observe(state: FluxerVoiceStageVoiceState | null): void {
		if (this.disposed || state === null) return;
		if (state.connection_id !== this.connectionId || state.channel_id == null) return;
		const version = state.version ?? 0;
		if (version < this.lastVersion) return;
		this.lastVersion = version;
		const speaker = isFluxerVoiceStageSpeaker(state);
		if (speaker && this.receiveOnlyValue) {
			this.promote();
		} else if (!speaker && !this.receiveOnlyValue) {
			this.demote();
		}
	}

	dispose(): void {
		this.disposed = true;
		this.generationValue += 1;
	}

	private promote(): void {
		this.generationValue += 1;
		const generation = this.generationValue;
		this.receiveOnlyValue = false;
		this.roleValue = FluxerVoiceStageRole.SPEAKER;
		this.ports.setReceiveOnly(false);
		this.ports.promoted({
			generation,
			current: () => !this.disposed && this.generationValue === generation && !this.receiveOnlyValue,
		});
	}

	private demote(): void {
		this.generationValue += 1;
		this.receiveOnlyValue = true;
		this.roleValue = FluxerVoiceStageRole.AUDIENCE;
		this.ports.setReceiveOnly(true);
		this.ports.demoted();
	}
}

export interface FluxerVoiceStageListenerUpdate {
	readonly stageChannel: boolean;
	readonly sameChannel: boolean;
	readonly currentRole: FluxerVoiceStageRole | null;
	readonly currentConnectionId: string | null;
	readonly role: FluxerVoiceStageRole | null;
	readonly connectionId: string;
}

export function isFluxerVoiceStageListenerSwitch(update: FluxerVoiceStageListenerUpdate): boolean {
	return (
		update.stageChannel &&
		update.sameChannel &&
		update.currentRole === FluxerVoiceStageRole.AUDIENCE &&
		update.role === FluxerVoiceStageRole.AUDIENCE &&
		update.currentConnectionId !== null &&
		update.connectionId !== update.currentConnectionId
	);
}

export const FLUXER_VOICE_STAGE_SWITCH_CONNECT_WAIT_MS = 10_000;
export const FLUXER_VOICE_STAGE_SWITCH_AUDIO_WAIT_MS = 1_000;

export const FluxerVoiceStageSwitchEnd = Object.freeze({
	FAILED: 'failed',
	TIMED_OUT: 'timedOut',
	CANCELLED: 'cancelled',
} as const);

export type FluxerVoiceStageSwitchEnd = (typeof FluxerVoiceStageSwitchEnd)[keyof typeof FluxerVoiceStageSwitchEnd];

export interface FluxerVoiceStageSwitchPorts<Room> {
	open(): Promise<Room>;
	admit(room: Room): boolean;
	connect(room: Room): Promise<void>;
	current(room: Room): boolean;
	releaseNextPlayout(room: Room): void;
	holdPreviousPlayout(): void;
	switched(room: Room): void;
	abandoned(end: FluxerVoiceStageSwitchEnd, error: unknown, room: Room | null): void;
	dispose(room: Room): void;
	promoted(room: Room, promotion: FluxerVoiceStagePromotion): void;
	demoted(room: Room): void;
	schedule(delayMs: number, run: () => void): () => void;
}

const SwitchPhase = Object.freeze({
	OPENING: 'opening',
	CONNECTING: 'connecting',
	CONNECTED: 'connected',
	DONE: 'done',
} as const);

type SwitchPhase = (typeof SwitchPhase)[keyof typeof SwitchPhase];

export class FluxerVoiceStageListenerSwitch<Room> {
	private phase: SwitchPhase = SwitchPhase.OPENING;
	private next: Room | null = null;
	private switchedTo: Room | null = null;
	private audioDecoded = false;
	private promotion: FluxerVoiceStagePromotion | null = null;
	private previousLoss: (() => void) | null = null;
	private cancelTimer: () => void;

	constructor(private readonly ports: FluxerVoiceStageSwitchPorts<Room>) {
		this.cancelTimer = ports.schedule(FLUXER_VOICE_STAGE_SWITCH_CONNECT_WAIT_MS, () =>
			this.abandon(FluxerVoiceStageSwitchEnd.TIMED_OUT, null),
		);
	}

	get pending(): boolean {
		return this.phase !== SwitchPhase.DONE;
	}

	get nextRoom(): Room | null {
		return this.next;
	}

	get switchedRoom(): Room | null {
		return this.switchedTo;
	}

	async start(): Promise<void> {
		let room: Room;
		try {
			room = await this.ports.open();
		} catch (error) {
			this.failed(error);
			return;
		}
		this.opened(room);
	}

	connected(): void {
		if (this.phase !== SwitchPhase.CONNECTING) return;
		this.phase = SwitchPhase.CONNECTED;
		this.cancelTimer();
		if (this.audioDecoded || this.previousLoss !== null) {
			this.switchNow();
			return;
		}
		this.cancelTimer = this.ports.schedule(FLUXER_VOICE_STAGE_SWITCH_AUDIO_WAIT_MS, () => this.switchNow());
	}

	firstAudioDecoded(): void {
		if (this.phase === SwitchPhase.DONE) return;
		this.audioDecoded = true;
		if (this.phase === SwitchPhase.CONNECTED) this.switchNow();
	}

	failed(error: unknown): void {
		this.abandon(FluxerVoiceStageSwitchEnd.FAILED, error);
	}

	cancel(): void {
		this.abandon(FluxerVoiceStageSwitchEnd.CANCELLED, null);
	}

	previousLost(loss: () => void): boolean {
		if (this.phase === SwitchPhase.DONE) return false;
		if (this.phase === SwitchPhase.CONNECTED) return this.switchNow();
		this.previousLoss = loss;
		return true;
	}

	handOverPreviousLoss(): (() => void) | null {
		const loss = this.previousLoss;
		this.previousLoss = null;
		return loss;
	}

	promoted(room: Room, promotion: FluxerVoiceStagePromotion): void {
		if (this.phase === SwitchPhase.DONE) {
			if (room === this.switchedTo) this.ports.promoted(room, promotion);
			return;
		}
		if (this.next === null || room === this.next) this.promotion = promotion;
	}

	demoted(room: Room): void {
		if (this.phase === SwitchPhase.DONE) {
			if (room === this.switchedTo) this.ports.demoted(room);
			return;
		}
		if (this.next === null || room === this.next) this.promotion = null;
	}

	private opened(room: Room): void {
		if (this.phase === SwitchPhase.DONE) {
			this.ports.dispose(room);
			return;
		}
		this.next = room;
		if (!this.ports.admit(room)) {
			this.abandon(FluxerVoiceStageSwitchEnd.CANCELLED, null);
			return;
		}
		this.phase = SwitchPhase.CONNECTING;
		this.ports.connect(room).then(
			() => {
				if (this.next === room) this.connected();
			},
			(error: unknown) => {
				if (this.next === room) this.failed(error);
			},
		);
	}

	private switchNow(): boolean {
		const room = this.next;
		if (this.phase !== SwitchPhase.CONNECTED || room === null) return false;
		if (!this.ports.current(room)) {
			this.abandon(FluxerVoiceStageSwitchEnd.CANCELLED, null);
			return false;
		}
		this.phase = SwitchPhase.DONE;
		this.cancelTimer();
		this.next = null;
		this.previousLoss = null;
		this.switchedTo = room;
		this.ports.releaseNextPlayout(room);
		this.ports.holdPreviousPlayout();
		this.ports.switched(room);
		const promotion = this.promotion;
		this.promotion = null;
		if (promotion?.current() === true) this.ports.promoted(room, promotion);
		return true;
	}

	private abandon(end: FluxerVoiceStageSwitchEnd, error: unknown): void {
		if (this.phase === SwitchPhase.DONE) return;
		this.phase = SwitchPhase.DONE;
		this.cancelTimer();
		this.promotion = null;
		const loss =
			end === FluxerVoiceStageSwitchEnd.FAILED || end === FluxerVoiceStageSwitchEnd.TIMED_OUT
				? this.previousLoss
				: null;
		this.previousLoss = null;
		const room = this.next;
		this.next = null;
		this.ports.abandoned(end, error, room);
		if (room !== null) this.ports.dispose(room);
		loss?.();
	}
}
