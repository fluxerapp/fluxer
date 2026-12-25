// SPDX-License-Identifier: AGPL-3.0-or-later

import {FLUXER_VOICE_MOVE_RECORDS_MAX, type FluxerVoiceMoveRecord, type FluxerVoiceOwner} from './FluxerVoiceMove';

export interface FluxerVoiceMigrationSession {
	readonly migrateNegotiated: boolean;
	readonly owner: FluxerVoiceOwner;
	servesEndpoint(endpoint: string): boolean;
	on(event: 'ownerChanged', listener: (owner: FluxerVoiceOwner) => void): unknown;
	on(event: 'moveRecorded', listener: (record: FluxerVoiceMoveRecord) => void): unknown;
	on(event: 'migrateNegotiated', listener: (negotiated: boolean) => void): unknown;
	on(event: 'closed', listener: () => void): unknown;
}

export interface FluxerVoiceServerUpdateTarget {
	readonly connectionId: string;
	readonly endpoint: string;
}

export class FluxerVoiceMigration {
	private session: FluxerVoiceMigrationSession | null = null;
	private ownerValue: FluxerVoiceOwner | null = null;
	private negotiatedValue = false;
	private readonly records: Array<FluxerVoiceMoveRecord> = [];
	private readonly listeners = new Set<() => void>();

	constructor(private readonly connectionId: string) {}

	get owner(): FluxerVoiceOwner | null {
		return this.ownerValue;
	}

	get negotiated(): boolean {
		return this.negotiatedValue;
	}

	get moves(): ReadonlyArray<FluxerVoiceMoveRecord> {
		return this.records;
	}

	attach(session: FluxerVoiceMigrationSession): void {
		this.session = session;
		this.ownerValue = session.owner;
		this.negotiatedValue = session.migrateNegotiated;
		this.notify();
		session.on('ownerChanged', (owner) => {
			if (this.session === session) {
				this.ownerValue = owner;
				this.notify();
			}
		});
		session.on('migrateNegotiated', (negotiated) => {
			if (this.session === session) {
				this.negotiatedValue = negotiated;
				this.notify();
			}
		});
		session.on('moveRecorded', (record) => {
			if (this.session !== session) {
				return;
			}
			this.records.push(record);
			if (this.records.length > FLUXER_VOICE_MOVE_RECORDS_MAX) {
				this.records.splice(0, this.records.length - FLUXER_VOICE_MOVE_RECORDS_MAX);
			}
			this.notify();
		});
		session.on('closed', () => {
			if (this.session === session) {
				this.session = null;
				this.negotiatedValue = false;
				this.notify();
			}
		});
	}

	ignoresServerUpdate(update: FluxerVoiceServerUpdateTarget): boolean {
		const session = this.session;
		return (
			session?.migrateNegotiated === true &&
			update.connectionId === this.connectionId &&
			session.servesEndpoint(update.endpoint)
		);
	}

	subscribe(listener: () => void): () => void {
		this.listeners.add(listener);
		return () => {
			this.listeners.delete(listener);
		};
	}

	private notify(): void {
		for (const listener of this.listeners) {
			listener();
		}
	}
}
