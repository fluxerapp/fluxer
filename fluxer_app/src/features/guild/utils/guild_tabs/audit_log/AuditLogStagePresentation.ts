// SPDX-License-Identifier: AGPL-3.0-or-later

import type {
	AuditLogDetailRow,
	AuditLogDomainResult,
} from '@app/features/guild/utils/guild_tabs/audit_log/AuditLogPresentationTypes';
import {
	actorPlaceholder,
	channelPlaceholder,
	readChange,
	readOption,
	readSnowflake,
	readString,
	row,
	textPlaceholder,
} from '@app/features/guild/utils/guild_tabs/audit_log/AuditLogValues';
import type {GuildAuditLogEntryResponse} from '@fluxer/schema/src/domains/guild/GuildAuditLogSchemas';
import {msg} from '@lingui/core/macro';

const STAGE_INSTANCE_CREATE_SUMMARY = msg({
	message: '{actor} started the stage in {channel}',
	comment:
		'Activity log summary when a stage was started. A stage is a live event in a stage channel where a few speakers talk to a large audience. {actor} is the member who made the change, shown as a clickable user chip, or the word System. {channel} is the stage channel, shown as a channel chip with its name.',
});
const STAGE_INSTANCE_UPDATE_SUMMARY = msg({
	message: '{actor} updated the stage in {channel}',
	comment:
		'Activity log summary when a live stage was changed, for example its topic. The changes are listed as detail rows below it. {actor} is the member who made the change, shown as a clickable user chip, or the word System. {channel} is the stage channel, shown as a channel chip with its name.',
});
const STAGE_INSTANCE_DELETE_SUMMARY = msg({
	message: '{actor} ended the stage in {channel}',
	comment:
		'Activity log summary when a stage was ended. {actor} is the member who made the change, shown as a clickable user chip, or the word System. {channel} is the stage channel, shown as a channel chip with its name.',
});
const STAGE_TOPIC_SET_ROW = msg({
	message: 'Set the topic to {topic}',
	comment:
		'Activity log detail row under a started stage. Past tense record, never an instruction. {topic} is the stage topic, shown as quoted text by the app.',
});
const STAGE_TOPIC_CHANGED_ROW = msg({
	message: 'Changed the topic from {oldTopic} to {newTopic}',
	comment:
		'Activity log detail row under an updated stage whose topic changed. Past tense record, never an instruction. {oldTopic} and {newTopic} are shown as quoted text by the app.',
});

function stageChannel(entry: GuildAuditLogEntryResponse) {
	return channelPlaceholder(readSnowflake(readOption(entry, 'channel_id')) ?? '');
}

function topicRow(entry: GuildAuditLogEntryResponse): AuditLogDetailRow | null {
	const change = readChange(entry, 'topic');
	if (change === null) return null;
	const before = readString(change.oldValue);
	const after = readString(change.newValue);
	if (after === null || before === after) return null;
	if (before === null) return row('topic', 'add', STAGE_TOPIC_SET_ROW, {topic: textPlaceholder(after)});
	return row('topic', 'neutral', STAGE_TOPIC_CHANGED_ROW, {
		oldTopic: textPlaceholder(before),
		newTopic: textPlaceholder(after),
	});
}

function presentStage(
	entry: GuildAuditLogEntryResponse,
	descriptor: typeof STAGE_INSTANCE_CREATE_SUMMARY,
	withTopic: boolean,
): AuditLogDomainResult {
	const rows = withTopic ? [topicRow(entry)].filter((value): value is AuditLogDetailRow => value !== null) : [];
	return {
		summary: {descriptor, values: {actor: actorPlaceholder(entry), channel: stageChannel(entry)}},
		rows,
		blocks: [],
	};
}

export function presentStageInstanceCreate(entry: GuildAuditLogEntryResponse): AuditLogDomainResult {
	return presentStage(entry, STAGE_INSTANCE_CREATE_SUMMARY, true);
}

export function presentStageInstanceUpdate(entry: GuildAuditLogEntryResponse): AuditLogDomainResult {
	return presentStage(entry, STAGE_INSTANCE_UPDATE_SUMMARY, true);
}

export function presentStageInstanceDelete(entry: GuildAuditLogEntryResponse): AuditLogDomainResult {
	return presentStage(entry, STAGE_INSTANCE_DELETE_SUMMARY, false);
}
