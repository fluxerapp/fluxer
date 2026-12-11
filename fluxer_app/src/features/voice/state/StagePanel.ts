// SPDX-License-Identifier: AGPL-3.0-or-later

import {makeAutoObservable, observable} from 'mobx';

export type StagePanelKind = 'chat' | 'requests';

export type StageSectionKind = 'speakers' | 'audience';

class StagePanel {
	channelId: string | null = null;
	kind: StagePanelKind | null = null;
	private readonly collapsed = observable.set<string>();

	constructor() {
		makeAutoObservable<StagePanel, 'collapsed'>(this, {collapsed: false}, {autoBind: true});
	}

	get(channelId: string): StagePanelKind | null {
		return this.channelId === channelId ? this.kind : null;
	}

	toggle(channelId: string, kind: StagePanelKind): void {
		if (this.channelId === channelId && this.kind === kind) {
			this.close();
			return;
		}
		this.open(channelId, kind);
	}

	open(channelId: string, kind: StagePanelKind): void {
		this.channelId = channelId;
		this.kind = kind;
	}

	close(): void {
		this.channelId = null;
		this.kind = null;
	}

	isCollapsed(channelId: string, section: StageSectionKind): boolean {
		return this.collapsed.has(`${channelId}:${section}`);
	}

	toggleSection(channelId: string, section: StageSectionKind): void {
		const key = `${channelId}:${section}`;
		if (this.collapsed.has(key)) {
			this.collapsed.delete(key);
		} else {
			this.collapsed.add(key);
		}
	}
}

export default new StagePanel();
