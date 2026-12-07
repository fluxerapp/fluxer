// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import {makeAutoObservable, observable} from 'mobx';

const ECHO_GRACE_MS = 5000;

export type MemberEditField = 'mute' | 'deaf' | `role:${string}`;

interface QueuedEdit {
	readonly value: boolean;
	readonly send: (value: boolean) => Promise<unknown>;
	readonly onFailure: (error: unknown) => void;
}

interface MemberEditSession {
	readonly queue: Map<MemberEditField, QueuedEdit>;
	readonly fields: Set<MemberEditField>;
	readonly accepted: Map<MemberEditField, boolean>;
	running: boolean;
	confirmed: number;
	echoes: number;
	graceTimer: ReturnType<typeof setTimeout> | null;
}

function memberKey(guildId: string, userId: string): string {
	return `${guildId}:${userId}`;
}

function fieldKey(member: string, field: MemberEditField): string {
	return `${member}:${field}`;
}

class MemberPendingEdits {
	private readonly desired = observable.map<string, boolean>();
	private readonly sessions = new Map<string, MemberEditSession>();

	constructor() {
		makeAutoObservable<MemberPendingEdits, 'desired' | 'sessions' | 'drain'>(
			this,
			{desired: false, sessions: false, drain: false},
			{autoBind: true},
		);
	}

	value(guildId: string, userId: string, field: MemberEditField, confirmed: boolean): boolean {
		return this.desired.get(fieldKey(memberKey(guildId, userId), field)) ?? confirmed;
	}

	submit(
		guildId: string,
		userId: string,
		field: MemberEditField,
		value: boolean,
		send: (value: boolean) => Promise<unknown>,
		onFailure: (error: unknown) => void,
	): void {
		const key = memberKey(guildId, userId);
		let session = this.sessions.get(key);
		if (!session) {
			session = {
				queue: new Map(),
				fields: new Set(),
				accepted: new Map(),
				running: false,
				confirmed: 0,
				echoes: 0,
				graceTimer: null,
			};
			this.sessions.set(key, session);
		}
		this.clearGrace(session);
		session.fields.add(field);
		session.queue.set(field, {value, send, onFailure});
		this.desired.set(fieldKey(key, field), value);
		if (!session.running) void this.drain(key, session);
	}

	observeEcho(guildId: string, userId: string): void {
		const key = memberKey(guildId, userId);
		const session = this.sessions.get(key);
		if (!session) return;
		session.echoes += 1;
		this.settleIfIdle(key, session);
	}

	reset(): void {
		for (const session of this.sessions.values()) this.clearGrace(session);
		this.sessions.clear();
		this.desired.clear();
	}

	private async drain(key: string, session: MemberEditSession): Promise<void> {
		session.running = true;
		for (let next = session.queue.entries().next(); !next.done; next = session.queue.entries().next()) {
			const [field, edit] = next.value;
			session.queue.delete(field);
			try {
				await edit.send(edit.value);
			} catch (error) {
				if (this.sessions.get(key) !== session) return;
				this.reject(key, session, field);
				edit.onFailure(error);
				continue;
			}
			if (this.sessions.get(key) !== session) return;
			session.confirmed += 1;
			session.accepted.set(field, edit.value);
		}
		session.running = false;
		this.settleIfIdle(key, session);
	}

	private reject(key: string, session: MemberEditSession, field: MemberEditField): void {
		if (session.queue.has(field)) return;
		const accepted = session.accepted.get(field);
		if (accepted === undefined) this.desired.delete(fieldKey(key, field));
		else this.desired.set(fieldKey(key, field), accepted);
	}

	private settleIfIdle(key: string, session: MemberEditSession): void {
		if (session.running || session.queue.size > 0) return;
		this.clearGrace(session);
		if (session.echoes >= session.confirmed) {
			this.finish(key, session);
			return;
		}
		session.graceTimer = setTimeout(() => this.finish(key, session), ECHO_GRACE_MS);
	}

	private finish(key: string, session: MemberEditSession): void {
		if (this.sessions.get(key) !== session) return;
		this.clearGrace(session);
		this.sessions.delete(key);
		for (const field of session.fields) this.desired.delete(fieldKey(key, field));
	}

	private clearGrace(session: MemberEditSession): void {
		if (session.graceTimer === null) return;
		clearTimeout(session.graceTimer);
		session.graceTimer = null;
	}
}

const memberPendingEdits = new MemberPendingEdits();

ResettableStates.register(memberPendingEdits, () => memberPendingEdits.reset());

export default memberPendingEdits;
