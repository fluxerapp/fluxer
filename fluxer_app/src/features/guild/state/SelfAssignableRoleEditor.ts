// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildSelfAssignableRole} from '@app/features/guild/models/Guild';
import {makeAutoObservable} from 'mobx';

export interface SelfAssignableRoleDraftSection {
	readonly key: string;
	readonly id: string | null;
	readonly content: string;
	readonly roles: ReadonlyArray<GuildSelfAssignableRole>;
	readonly maxRoles: number | null;
	readonly requiredRoleIds: ReadonlyArray<string>;
}

interface SelfAssignableRoleDraft {
	readonly initial: ReadonlyArray<SelfAssignableRoleDraftSection>;
	readonly sections: ReadonlyArray<SelfAssignableRoleDraftSection>;
	readonly nextKey: number;
}

class SelfAssignableRoleEditor {
	private drafts = new Map<string, SelfAssignableRoleDraft>();
	openRequests: ReadonlySet<string> = new Set();

	constructor() {
		makeAutoObservable<SelfAssignableRoleEditor, 'drafts'>(this, {drafts: false}, {autoBind: true});
	}

	getDraft(guildId: string): SelfAssignableRoleDraft | null {
		return this.drafts.get(guildId) ?? null;
	}

	keepDraft(guildId: string, draft: SelfAssignableRoleDraft): void {
		this.drafts.set(guildId, draft);
	}

	discardDraft(guildId: string): void {
		this.drafts.delete(guildId);
	}

	requestOpen(guildId: string): void {
		this.openRequests = new Set([...this.openRequests, guildId]);
	}

	takeOpenRequest(guildId: string): boolean {
		if (!this.openRequests.has(guildId)) return false;
		const next = new Set(this.openRequests);
		next.delete(guildId);
		this.openRequests = next;
		return true;
	}
}

export default new SelfAssignableRoleEditor();
