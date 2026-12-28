// SPDX-License-Identifier: AGPL-3.0-or-later

import {type Cross, clamp, KIND_INFO, type PlantKind, randomSeed} from '@app/features/mods/garden/GardenGenes';
import {
	createGarden,
	DECOR_LIMIT,
	type Decor,
	type DecorKind,
	decodePart,
	digestGarden,
	encodePart,
	feedPlant,
	type Garden,
	type GardenPart,
	getGrowth,
	mergeGarden,
	PLANT_LIMIT,
	type Plant,
	parseMessage,
	splitGarden,
	toPosition,
	WORLD_WIDTH,
	waterPlant,
} from '@app/features/mods/garden/GardenModel';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {isNonSfuRoom} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoom';
import MediaEngine from '@app/features/voice/engine/MediaEngineFacade';
import {parseVoiceParticipantIdentity} from '@app/features/voice/utils/VoiceParticipantIdentity';
import {isRecord} from '@fluxer/record_utils/src/RecordGuards';
import {type Room, RoomEvent} from 'livekit-client';
import {makeAutoObservable, observableRef} from 'mobx';

const logger = new Logger('CallGarden');
const TOPIC = 'fluxer.mods.garden.v2';
const GARDENS_KEY = 'fluxer:mods:gardens';
/** Each voice channel has a garden of its own. The ones left alone the longest make room for new ones. */
const SAVED_GARDENS = 12;
const SAVE_INTERVAL_MS = 30_000;
const HELLO_DELAY_MS = 2500;
const REPLY_DELAY_MIN_MS = 200;
const REPLY_DELAY_SPREAD_MS = 1500;
/** Full copies are never sent more often than this, whatever the others in the call send. */
const FULL_COPY_INTERVAL_MS = 5000;
/** Watering changes many plants many times a second, so the changes are gathered up before they are sent. */
const CHANGES_DELAY_MS = 1200;
const PEER_TIMEOUT_MS = 9000;
const RAIN_MS = 22_000;
const ID_LENGTH = 8;
const TEXT_ENCODER = new TextEncoder();
const TEXT_DECODER = new TextDecoder();

/** Where someone in the call is standing in the garden, and what they are up to. */
export interface GardenerPose {
	x: number;
	z: number;
	facing: 1 | -1;
	watering: boolean;
	/** Counts up with every jump, so that a lost message never leaves anyone hanging in the air. */
	jumps: number;
}

export interface GardenPeer extends GardenerPose {
	seenAt: number;
}

export interface MothFlight {
	first: string;
	second: string;
}

type GardenListener = (flight: MothFlight) => void;

function createId(): string {
	return Array.from({length: ID_LENGTH}, () => Math.floor(Math.random() * 36).toString(36)).join('');
}

function readSavedGardens(): Record<string, unknown> {
	try {
		const parsed: unknown = JSON.parse(AppStorage.getItem(GARDENS_KEY) ?? '{}');
		return isRecord(parsed) ? parsed : {};
	} catch {
		return {};
	}
}

function savedAtOf(entry: unknown): number {
	return isRecord(entry) && typeof entry.savedAt === 'number' ? entry.savedAt : 0;
}

function openGarden(channelId: string, now: number): Garden {
	const entry = readSavedGardens()[channelId];
	const savedAt = Math.min(now, savedAtOf(entry));
	const part = isRecord(entry) ? decodePart(entry.garden, savedAt) : null;
	if (!part) return createGarden(channelId, 0, now);
	const empty: Garden = {channelId, epoch: part.epoch, plants: new Map(), decor: new Map(), removed: new Set()};
	return mergeGarden(empty, part, now);
}

function saveGarden(garden: Garden, savedAt: number): void {
	const part: GardenPart = {
		epoch: garden.epoch,
		plants: [...garden.plants.values()],
		decor: [...garden.decor.values()],
		removed: [...garden.removed],
		digest: null,
	};
	const saved = {...readSavedGardens(), [garden.channelId]: {savedAt, garden: encodePart(part, savedAt)}};
	const newest = Object.entries(saved)
		.sort(([, a], [, b]) => savedAtOf(b) - savedAtOf(a))
		.slice(0, SAVED_GARDENS);
	AppStorage.setItem(GARDENS_KEY, JSON.stringify(Object.fromEntries(newest)));
}

function decodePose(message: Record<string, unknown>): GardenerPose | null {
	const {x, z, f, w, j} = message;
	if (typeof x !== 'number' || typeof z !== 'number' || typeof j !== 'number') return null;
	if (!Number.isFinite(x) || !Number.isFinite(z) || !Number.isFinite(j)) return null;
	return {x: clamp(x, 0, WORLD_WIDTH), z: clamp(z), facing: f === -1 ? -1 : 1, watering: w === 1, jumps: j};
}

class CallGarden {
	/** Replaced as a whole with every change, so anything that draws it can read it at any time. */
	garden: Garden | null = null;
	/** Whether this call can carry messages between its members, so that they all tend one garden. */
	shared = false;
	rainUntil = 0;
	readonly peers = new Map<string, GardenPeer>();
	private readonly listeners = new Set<GardenListener>();
	private readonly changed = new Set<string>();
	private room: Room | null = null;
	private unbindRoom: (() => void) | null = null;
	private saveTimer: ReturnType<typeof setInterval> | null = null;
	private copyTimer: ReturnType<typeof setTimeout> | null = null;
	private helloTimer: ReturnType<typeof setTimeout> | null = null;
	private changesTimer: ReturnType<typeof setTimeout> | null = null;
	private lastCopyAt = 0;

	constructor() {
		makeAutoObservable<
			this,
			| 'listeners'
			| 'changed'
			| 'room'
			| 'unbindRoom'
			| 'saveTimer'
			| 'copyTimer'
			| 'helloTimer'
			| 'changesTimer'
			| 'lastCopyAt'
		>(
			this,
			{
				garden: observableRef,
				rainUntil: false,
				peers: false,
				listeners: false,
				changed: false,
				room: false,
				unbindRoom: false,
				saveTimer: false,
				copyTimer: false,
				helloTimer: false,
				changesTimer: false,
				lastCopyAt: false,
			},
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

	/** Calls back when moths set off for a crossing that someone else's garden is looking after. */
	onMoths(listener: GardenListener): () => void {
		this.listeners.add(listener);
		return () => this.listeners.delete(listener);
	}

	addPlant(kind: PlantKind, x: number, z: number, by: string, cross: Cross | null = null): Plant | null {
		if (!this.garden || this.garden.plants.size >= PLANT_LIMIT) return null;
		const plant: Plant = {
			id: createId(),
			kind,
			seed: randomSeed(),
			...toPosition(x, z),
			revision: 0,
			by,
			plantedAt: Date.now(),
			bonusMs: 0,
			wetUntil: 0,
			cross,
		};
		this.putPlant(plant);
		this.sendChanges();
		return plant;
	}

	addDecor(kind: DecorKind, x: number, z: number, by: string): Decor | null {
		const {garden} = this;
		if (!garden || garden.decor.size >= DECOR_LIMIT) return null;
		const item: Decor = {id: createId(), kind, ...toPosition(x, z), revision: 0, by};
		this.garden = {...garden, decor: new Map(garden.decor).set(item.id, item)};
		this.changed.add(item.id);
		this.sendChanges();
		return item;
	}

	move(id: string, x: number, z: number): void {
		const {garden} = this;
		const plant = garden?.plants.get(id);
		const item = garden?.decor.get(id);
		if (plant) {
			this.putPlant({...plant, ...toPosition(x, z), revision: plant.revision + 1});
		} else if (garden && item) {
			const moved = {...item, ...toPosition(x, z), revision: item.revision + 1};
			this.garden = {...garden, decor: new Map(garden.decor).set(id, moved)};
			this.changed.add(id);
		}
		this.sendChanges();
	}

	remove(id: string): void {
		const {garden} = this;
		if (!garden) return;
		const part: GardenPart = {epoch: garden.epoch, plants: [], decor: [], removed: [id], digest: null};
		this.garden = mergeGarden(garden, part, Date.now());
		this.sendPart(part);
	}

	water(id: string, addedMs: number): void {
		const plant = this.garden?.plants.get(id);
		const now = Date.now();
		if (!plant || getGrowth(plant, now) >= 1) return;
		this.putPlant(waterPlant(plant, addedMs, now));
		this.scheduleChanges();
	}

	feed(id: string, addedMs: number): void {
		const plant = this.garden?.plants.get(id);
		if (!plant || getGrowth(plant, Date.now()) >= 1) return;
		this.putPlant(feedPlant(plant, addedMs));
		this.scheduleChanges();
	}

	makeRain(): void {
		if (this.startRain()) this.publish({t: 'rain'}, true);
	}

	sendMoths(flight: MothFlight): void {
		this.publish({t: 'moth', a: flight.first, b: flight.second}, true);
	}

	sendPose({x, z, facing, watering, jumps}: GardenerPose): void {
		this.publish(
			{t: 'pose', x: Math.round(x), z: Number(z.toFixed(3)), f: facing, w: watering ? 1 : 0, j: jumps},
			false,
		);
	}

	/** Clears the garden for everyone in the call. */
	startOver(): void {
		const {garden} = this;
		if (!garden) return;
		this.changed.clear();
		this.garden = createGarden(garden.channelId, garden.epoch + 1, Date.now());
		this.save();
		this.lastCopyAt = 0;
		this.scheduleCopy(0);
	}

	private putPlant(plant: Plant): void {
		const {garden} = this;
		if (!garden) return;
		// Every client would grow this without end while it rains, so what is stored stops where growing does.
		const bonusMs = Math.min(plant.bonusMs, KIND_INFO[plant.kind].growMs * 2);
		this.garden = {...garden, plants: new Map(garden.plants).set(plant.id, {...plant, bonusMs})};
		this.changed.add(plant.id);
	}

	private startRain(): boolean {
		const now = Date.now();
		if (!this.garden || now < this.rainUntil) return false;
		this.rainUntil = now + RAIN_MS;
		return true;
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
		this.garden = openGarden(channelId, Date.now());
		this.saveTimer = setInterval(this.save, SAVE_INTERVAL_MS);
	}

	private leave(): void {
		this.sendChanges();
		this.bindRoom(null);
		if (!this.garden) return;
		this.save();
		if (this.saveTimer !== null) clearInterval(this.saveTimer);
		this.saveTimer = null;
		this.changed.clear();
		this.rainUntil = 0;
		this.garden = null;
	}

	private save(): void {
		if (this.garden) saveGarden(this.garden, Date.now());
	}

	private bindRoom(room: Room | null): void {
		this.unbindRoom?.();
		this.unbindRoom = null;
		this.cancelCopy();
		if (this.helloTimer !== null) clearTimeout(this.helloTimer);
		this.helloTimer = null;
		this.peers.clear();
		this.room = room;
		this.shared = room !== null && !isNonSfuRoom(room);
		if (!room || !this.shared) return;
		const onData = (payload: Uint8Array, participant?: {identity: string}, _kind?: unknown, topic?: string): void => {
			if (topic !== TOPIC) return;
			const {userId} = parseVoiceParticipantIdentity(participant?.identity ?? '');
			this.receive(TEXT_DECODER.decode(payload), userId);
		};
		room.on(RoomEvent.DataReceived, onData);
		room.on(RoomEvent.Reconnected, this.scheduleHello);
		this.unbindRoom = () => {
			room.off(RoomEvent.DataReceived, onData);
			room.off(RoomEvent.Reconnected, this.scheduleHello);
		};
		this.scheduleHello();
	}

	private scheduleHello(): void {
		if (this.helloTimer !== null) clearTimeout(this.helloTimer);
		this.helloTimer = setTimeout(() => {
			this.helloTimer = null;
			if (this.garden) this.publish({t: 'hello', e: this.garden.epoch, h: digestGarden(this.garden)}, true);
		}, HELLO_DELAY_MS);
	}

	private receive(text: string, senderId: string): void {
		const {garden} = this;
		const message = parseMessage(text);
		if (!garden || !message || message.c !== garden.channelId) return;
		switch (message.t) {
			case 'hello':
				if (message.h !== digestGarden(garden) || message.e !== garden.epoch) this.scheduleReply();
				return;
			case 'part':
				this.receivePart(garden, message);
				return;
			case 'pose': {
				const pose = decodePose(message);
				if (pose && senderId) this.peers.set(senderId, {...pose, seenAt: Date.now()});
				return;
			}
			case 'rain':
				this.startRain();
				return;
			case 'moth':
				if (typeof message.a !== 'string' || typeof message.b !== 'string') return;
				for (const listener of this.listeners) listener({first: message.a, second: message.b});
		}
	}

	private receivePart(garden: Garden, message: Record<string, unknown>): void {
		const now = Date.now();
		const part = decodePart(message, now);
		if (!part) return;
		if (part.epoch < garden.epoch) {
			// Someone who was away when the garden was started over.
			this.scheduleReply();
			return;
		}
		const merged = mergeGarden(garden, part, now);
		this.garden = merged;
		if (part.digest === null) return;
		if (part.digest === digestGarden(merged)) {
			// Someone else has just told the call everything this client would have.
			this.cancelCopy();
		} else {
			this.scheduleReply();
		}
	}

	/** Removes anyone whose garden has gone quiet, and tells who is left. */
	getPeers(): ReadonlyMap<string, GardenPeer> {
		const oldest = Date.now() - PEER_TIMEOUT_MS;
		for (const [userId, peer] of this.peers) {
			if (peer.seenAt < oldest) this.peers.delete(userId);
		}
		return this.peers;
	}

	private scheduleReply(): void {
		if (this.copyTimer !== null) return;
		this.scheduleCopy(REPLY_DELAY_MIN_MS + Math.random() * REPLY_DELAY_SPREAD_MS);
	}

	private scheduleCopy(delayMs: number): void {
		if (!this.shared) return;
		this.cancelCopy();
		const wait = Math.max(delayMs, this.lastCopyAt + FULL_COPY_INTERVAL_MS - Date.now());
		this.copyTimer = setTimeout(() => {
			this.copyTimer = null;
			this.lastCopyAt = Date.now();
			if (this.garden) for (const part of splitGarden(this.garden)) this.sendPart(part);
		}, wait);
	}

	private cancelCopy(): void {
		if (this.copyTimer !== null) clearTimeout(this.copyTimer);
		this.copyTimer = null;
	}

	private scheduleChanges(): void {
		this.changesTimer ??= setTimeout(this.sendChanges, CHANGES_DELAY_MS);
	}

	private sendChanges(): void {
		if (this.changesTimer !== null) clearTimeout(this.changesTimer);
		this.changesTimer = null;
		const {garden, changed} = this;
		if (!garden || changed.size === 0) return;
		const plants = [...garden.plants].filter(([id]) => changed.has(id));
		const decor = [...garden.decor].filter(([id]) => changed.has(id));
		changed.clear();
		const parts = splitGarden({...garden, plants: new Map(plants), decor: new Map(decor), removed: new Set()});
		for (const part of parts) {
			if (part.plants.length + part.decor.length > 0) this.sendPart({...part, digest: null});
		}
	}

	private sendPart(part: GardenPart): void {
		this.publish({t: 'part', ...encodePart(part, Date.now())}, true);
	}

	private publish(message: Record<string, unknown>, reliable: boolean): void {
		const {garden, room} = this;
		if (!garden || !room || !this.shared) return;
		const payload = TEXT_ENCODER.encode(JSON.stringify({...message, c: garden.channelId}));
		room.localParticipant.publishData(payload, {reliable, topic: TOPIC}).catch((error: unknown) => {
			logger.debug('Failed to share the garden', {error});
		});
	}
}

export default new CallGarden();
