// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	ALL_SPECIES,
	coversGarden,
	createGarden,
	createSeed,
	decodeGarden,
	encodeGarden,
	type Garden,
	getSpecies,
	mergeGardens,
	pickPlot,
	type Species,
	shooBug,
	waterPlot,
} from '@app/features/mods/garden/GardenModel';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {isNonSfuRoom} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoom';
import MediaEngine from '@app/features/voice/engine/MediaEngineFacade';
import {isRecord} from '@fluxer/record_utils/src/RecordGuards';
import {type Room, RoomEvent} from 'livekit-client';
import {makeAutoObservable, runInAction} from 'mobx';

const logger = new Logger('CallGarden');
const TOPIC = 'fluxer.mods.garden.v1';
const GARDEN_KEY = 'fluxer:mods:garden';
const COLLECTION_KEY = 'fluxer:mods:garden-collection';
/** Leaving and coming back within this time keeps the garden, so a dropped connection does not lose it. */
const RESUME_WINDOW_MS = 5 * 60 * 1000;
const SAVE_INTERVAL_MS = 30_000;
const HELLO_DELAY_MS = 2500;
const REPLY_DELAY_MIN_MS = 200;
const REPLY_DELAY_SPREAD_MS = 1500;
const TEXT_ENCODER = new TextEncoder();
const TEXT_DECODER = new TextDecoder();

type Collection = Partial<Record<Species, number>>;

function readStored(key: string): Record<string, unknown> | null {
	try {
		const parsed: unknown = JSON.parse(AppStorage.getItem(key) ?? 'null');
		return isRecord(parsed) ? parsed : null;
	} catch {
		return null;
	}
}

function readCollection(): Collection {
	const stored = readStored(COLLECTION_KEY) ?? {};
	const collection: Collection = {};
	for (const species of ALL_SPECIES) {
		const count = stored[species];
		if (typeof count === 'number' && Number.isSafeInteger(count) && count > 0) collection[species] = count;
	}
	return collection;
}

function readSavedGarden(channelId: string, now: number): Garden | null {
	const stored = readStored(GARDEN_KEY);
	if (!stored || typeof stored.savedAt !== 'number' || typeof stored.garden !== 'string') return null;
	const awayFor = now - stored.savedAt;
	if (awayFor < 0 || awayFor > RESUME_WINDOW_MS) return null;
	return decodeGarden(stored.garden, channelId, stored.savedAt);
}

class CallGarden {
	garden: Garden | null = null;
	collection: Collection = {};
	/** Whether this call can carry messages between its members, so that they all tend one garden. */
	shared = false;
	private room: Room | null = null;
	private unbindRoom: (() => void) | null = null;
	private saveTimer: ReturnType<typeof setInterval> | null = null;
	private sendTimer: ReturnType<typeof setTimeout> | null = null;

	constructor() {
		makeAutoObservable<this, 'room' | 'unbindRoom' | 'saveTimer' | 'sendTimer'>(
			this,
			{room: false, unbindRoom: false, saveTimer: false, sendTimer: false},
			{autoBind: true},
		);
	}

	start(): () => void {
		const unsubscribe = MediaEngine.subscribe(this.followCall);
		this.followCall();
		return () => {
			unsubscribe();
			this.leave();
		};
	}

	water(index: number): void {
		if (this.garden) this.applyLocal(waterPlot(this.garden, index, Date.now()));
	}

	shoo(index: number): void {
		if (this.garden) this.applyLocal(shooBug(this.garden, index, Date.now()));
	}

	pick(index: number): Species | null {
		const {garden} = this;
		const plot = garden?.plots[index];
		if (!garden || !plot) return null;
		const next = pickPlot(garden, index, Date.now());
		if (next === garden) return null;
		const species = getSpecies(garden.seed, index, plot.generation);
		// Read again first: another window may have added to the collection since.
		const collection = readCollection();
		this.collection = {...collection, [species]: (collection[species] ?? 0) + 1};
		AppStorage.setItem(COLLECTION_KEY, JSON.stringify(this.collection));
		this.applyLocal(next);
		return species;
	}

	private followCall(): void {
		const channelId = MediaEngine.connected ? MediaEngine.channelId : null;
		if (channelId === null) {
			// A brief reconnect keeps the channel, and should keep the garden on screen too.
			if (!MediaEngine.reconnecting) this.leave();
			return;
		}
		if (this.garden?.channelId !== channelId) this.enter(channelId);
		if (this.room !== MediaEngine.room) this.bindRoom(MediaEngine.room);
	}

	private enter(channelId: string): void {
		this.leave();
		const now = Date.now();
		this.garden = readSavedGarden(channelId, now) ?? createGarden(channelId, now, createSeed());
		this.collection = readCollection();
		this.saveTimer = setInterval(this.save, SAVE_INTERVAL_MS);
		this.save();
	}

	private leave(): void {
		this.bindRoom(null);
		if (!this.garden) return;
		this.save();
		if (this.saveTimer !== null) clearInterval(this.saveTimer);
		this.saveTimer = null;
		this.garden = null;
	}

	private save(): void {
		if (!this.garden) return;
		const savedAt = Date.now();
		AppStorage.setItem(GARDEN_KEY, JSON.stringify({savedAt, garden: encodeGarden(this.garden, savedAt)}));
	}

	private bindRoom(room: Room | null): void {
		this.unbindRoom?.();
		this.unbindRoom = null;
		this.cancelSend();
		this.room = room;
		this.shared = room !== null && !isNonSfuRoom(room);
		if (!room || !this.shared) return;
		const onData = (payload: Uint8Array, _participant?: unknown, _kind?: unknown, topic?: string): void => {
			if (topic === TOPIC) this.receive(TEXT_DECODER.decode(payload));
		};
		const onReconnected = (): void => this.scheduleSend(HELLO_DELAY_MS);
		room.on(RoomEvent.DataReceived, onData);
		room.on(RoomEvent.Reconnected, onReconnected);
		this.unbindRoom = () => {
			room.off(RoomEvent.DataReceived, onData);
			room.off(RoomEvent.Reconnected, onReconnected);
		};
		this.scheduleSend(HELLO_DELAY_MS);
	}

	private receive(text: string): void {
		const {garden} = this;
		if (!garden) return;
		const now = Date.now();
		const theirs = decodeGarden(text, garden.channelId, now);
		if (!theirs) return;
		runInAction(() => {
			this.garden = mergeGardens(garden, theirs, now);
		});
		if (coversGarden(theirs, garden)) {
			// Someone else has just told the call everything this client would have.
			this.cancelSend();
		} else {
			this.scheduleSend(REPLY_DELAY_MIN_MS + Math.random() * REPLY_DELAY_SPREAD_MS);
		}
	}

	private applyLocal(next: Garden): void {
		if (next === this.garden) return;
		this.garden = next;
		this.save();
		this.scheduleSend(0);
	}

	private scheduleSend(delayMs: number): void {
		if (!this.shared) return;
		this.cancelSend();
		this.sendTimer = setTimeout(() => {
			this.sendTimer = null;
			void this.send();
		}, delayMs);
	}

	private cancelSend(): void {
		if (this.sendTimer !== null) clearTimeout(this.sendTimer);
		this.sendTimer = null;
	}

	private async send(): Promise<void> {
		const {garden, room} = this;
		if (!garden || !room) return;
		try {
			await room.localParticipant.publishData(TEXT_ENCODER.encode(encodeGarden(garden, Date.now())), {
				reliable: true,
				topic: TOPIC,
			});
		} catch (error) {
			logger.debug('Failed to share the garden', {error});
		}
	}
}

export default new CallGarden();
