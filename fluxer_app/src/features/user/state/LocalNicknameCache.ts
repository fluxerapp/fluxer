// SPDX-License-Identifier: AGPL-3.0-or-later

import {makeAutoObservable, runInAction} from 'mobx';

export interface LocalNicknameStorage {
	read(guildId: string): Promise<Record<string, string>>;
	write(guildId: string, userId: string, nickname: string | null): Promise<Record<string, string>>;
}

export class LocalNicknameCache {
	private activeGuildId: string | null = null;
	private loadGeneration = 0;
	private nicknames = new Map<string, string>();

	public constructor(private readonly storage: LocalNicknameStorage | null) {
		makeAutoObservable<this, 'storage'>(this, {storage: false}, {autoBind: true});
	}

	public async loadGuild(guildId: string | null): Promise<void> {
		const generation = ++this.loadGeneration;
		runInAction(() => {
			this.activeGuildId = guildId;
			this.nicknames.clear();
		});
		if (guildId === null || this.storage === null) return;
		const loaded = await this.storage.read(guildId);
		if (generation !== this.loadGeneration || guildId !== this.activeGuildId) return;
		runInAction(() => {
			this.nicknames = new Map(Object.entries(loaded));
		});
	}

	public get(userId: string, guildId: string | null | undefined): string | null {
		if (guildId == null || guildId !== this.activeGuildId) return null;
		return this.nicknames.get(userId) ?? null;
	}

	public async set(guildId: string, userId: string, nickname: string | null): Promise<void> {
		if (this.storage === null) return;
		const updated = await this.storage.write(guildId, userId, nickname);
		if (guildId !== this.activeGuildId) return;
		runInAction(() => {
			this.nicknames = new Map(Object.entries(updated));
		});
	}
}

