// SPDX-License-Identifier: AGPL-3.0-or-later

interface GatewayGuildSubscription {
	active?: boolean;
	member_list_channels?: Record<string, Array<[number, number]>>;
	member_list_ops?: number;
	typing?: boolean;
	members?: Array<string>;
	sync?: boolean;
	sync_nonce?: number;
	threads?: boolean;
	thread_member_lists?: Array<string>;
	focused_channel_id?: string | Array<string> | null;
	stage_audience?: Record<string, Array<[number, number]>>;
	stage_watch?: Array<string>;
}

export type GatewayGuildSubscriptions = Record<string, GatewayGuildSubscription>;

interface GatewayGuildSubscriptionRelease {
	member_list_channels?: Record<string, []>;
	members?: [];
	threads?: false;
	thread_member_lists?: [];
	focused_channel_id?: null;
	stage_audience?: Record<string, []>;
	stage_watch?: [];
}

export type GatewaySubscriptionRelease = Record<string, GatewayGuildSubscriptionRelease>;

interface MemberListSubscription {
	readonly guildId: string;
	readonly channelId: string;
}

export class GatewaySubscriptionLedger {
	private memberList: MemberListSubscription | null = null;
	private stageAudience: MemberListSubscription | null = null;
	private readonly memberGuilds = new Set<string>();
	private readonly threadGuilds = new Set<string>();
	private readonly focusedGuilds = new Set<string>();
	private readonly stageWatchGuilds = new Set<string>();

	record(subscriptions: GatewayGuildSubscriptions): void {
		for (const [guildId, subscription] of Object.entries(subscriptions)) {
			for (const [channelId, ranges] of Object.entries(subscription.member_list_channels ?? {})) {
				if (ranges.length > 0) {
					this.memberList = {guildId, channelId};
				} else if (this.memberList?.guildId === guildId && this.memberList.channelId === channelId) {
					this.memberList = null;
				}
			}
			for (const [channelId, ranges] of Object.entries(subscription.stage_audience ?? {})) {
				if (ranges.length > 0) {
					this.stageAudience = {guildId, channelId};
				} else if (this.stageAudience?.guildId === guildId && this.stageAudience.channelId === channelId) {
					this.stageAudience = null;
				}
			}
			if (subscription.members !== undefined) {
				toggle(this.memberGuilds, guildId, subscription.members.length > 0);
			}
			if (subscription.threads === false) {
				this.threadGuilds.delete(guildId);
			} else if (subscription.threads === true || (subscription.thread_member_lists?.length ?? 0) > 0) {
				this.threadGuilds.add(guildId);
			}
			if (subscription.focused_channel_id !== undefined) {
				toggle(this.focusedGuilds, guildId, subscription.focused_channel_id !== null);
			}
			if (subscription.stage_watch !== undefined) {
				toggle(this.stageWatchGuilds, guildId, subscription.stage_watch.length > 0);
			}
		}
	}

	release(): GatewaySubscriptionRelease | null {
		const release: GatewaySubscriptionRelease = {};
		const entry = (guildId: string): GatewayGuildSubscriptionRelease => {
			release[guildId] ??= {};
			return release[guildId];
		};
		if (this.memberList !== null) {
			entry(this.memberList.guildId).member_list_channels = {[this.memberList.channelId]: []};
		}
		if (this.stageAudience !== null) {
			entry(this.stageAudience.guildId).stage_audience = {[this.stageAudience.channelId]: []};
		}
		for (const guildId of this.memberGuilds) {
			entry(guildId).members = [];
		}
		for (const guildId of this.threadGuilds) {
			Object.assign(entry(guildId), {threads: false, thread_member_lists: []});
		}
		for (const guildId of this.focusedGuilds) {
			entry(guildId).focused_channel_id = null;
		}
		for (const guildId of this.stageWatchGuilds) {
			entry(guildId).stage_watch = [];
		}
		return Object.keys(release).length === 0 ? null : release;
	}

	clear(): void {
		this.memberList = null;
		this.stageAudience = null;
		this.memberGuilds.clear();
		this.threadGuilds.clear();
		this.focusedGuilds.clear();
		this.stageWatchGuilds.clear();
	}
}

function toggle(set: Set<string>, value: string, present: boolean): void {
	if (present) {
		set.add(value);
	} else {
		set.delete(value);
	}
}
