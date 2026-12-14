// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import {deleteOneOrMany, fetchMany, upsertOne} from '@app/api/database/CassandraQueryExecution';
import type {UserBadgeSourceRow, UserExtensionDataRow} from '@app/api/database/types/ExtensionTypes';
import {extensionsWithEffect} from '@app/api/extension/Extensions';
import {Logger} from '@app/api/Logger';
import {UserBadgeSources, UserExtensionData} from '@app/api/Tables';

const LIST_EXTENSION_DATA = UserExtensionData.select({where: UserExtensionData.where.eq('user_id')});
const LIST_BADGE_SOURCES = UserBadgeSources.select({where: UserBadgeSources.where.eq('user_id')});

export const EXTENSION_DATA_MAX_BYTES = 4096;

export interface SourceBadge {
	badgeId: bigint;
	label: string | null;
	number: number | null;
	hidden: boolean;
}

export async function writeExtensionData(
	userId: UserID,
	extension: string,
	data: Record<string, unknown> | null,
): Promise<void> {
	if (data === null) {
		await deleteOneOrMany(UserExtensionData.deleteByPk({user_id: userId, extension}));
		return;
	}
	await upsertOne(
		UserExtensionData.insert({user_id: userId, extension, data: JSON.stringify(data), updated_at: new Date()}),
	);
}

async function loadExtensionData(userId: UserID): Promise<Map<string, Record<string, unknown>>> {
	const rows = await fetchMany<UserExtensionDataRow>(LIST_EXTENSION_DATA.bind({user_id: userId}));
	const byExtension = new Map<string, Record<string, unknown>>();
	for (const row of rows) {
		if (!row.data) continue;
		try {
			byExtension.set(row.extension, JSON.parse(row.data) as Record<string, unknown>);
		} catch (error) {
			Logger.warn({error, extension: row.extension}, '[hooks] stored user data is not JSON');
		}
	}
	return byExtension;
}

export function hasExtensionUserData(): boolean {
	return extensionsWithEffect('user.extension_data').length > 0;
}

export async function loadExtensionFields(userId: UserID): Promise<Record<string, unknown>> {
	const sources = extensionsWithEffect('user.extension_data');
	if (sources.length === 0) return {};
	const stored = await loadExtensionData(userId);
	const fields: Record<string, unknown> = {};
	for (const extension of sources) {
		for (const [key, value] of Object.entries(stored.get(extension.name) ?? {})) {
			if (!Object.hasOwn(fields, key)) fields[key] = value;
		}
	}
	return fields;
}

export async function withExtensionUserData<T extends object>(
	userId: UserID,
	response: T,
): Promise<T & {extensions?: Record<string, Record<string, unknown>>}> {
	const sources = extensionsWithEffect('user.extension_data');
	if (sources.length === 0) return response;
	const stored = await loadExtensionData(userId);
	const extensions: Record<string, Record<string, unknown>> = {};
	const topLevel: Record<string, unknown> = {};
	for (const extension of sources) {
		const data = stored.get(extension.name);
		if (!data) continue;
		extensions[extension.name] = data;
		for (const field of extension.userFields) {
			if (Object.hasOwn(data, field)) topLevel[field] = data[field];
		}
	}
	return {...response, ...topLevel, extensions};
}

export async function replaceBadgeSource(
	userId: UserID,
	source: string,
	badges: ReadonlyArray<SourceBadge>,
): Promise<void> {
	const current = (await fetchMany<UserBadgeSourceRow>(LIST_BADGE_SOURCES.bind({user_id: userId}))).filter(
		(row) => row.source === source,
	);
	const wanted = new Set(badges.map((badge) => badge.badgeId));
	await Promise.all(
		current
			.filter((row) => !wanted.has(row.badge_id))
			.map((row) => deleteOneOrMany(UserBadgeSources.deleteByPk({user_id: userId, source, badge_id: row.badge_id}))),
	);
	await Promise.all(
		badges.map((badge) =>
			upsertOne(
				UserBadgeSources.insert({
					user_id: userId,
					source,
					badge_id: badge.badgeId,
					label: badge.label,
					number: badge.number,
					hidden: badge.hidden,
				}),
			),
		),
	);
}

export async function loadSourceBadges(userId: UserID): Promise<Array<SourceBadge>> {
	if (extensionsWithEffect('user.badges').length === 0) return [];
	const rows = await fetchMany<UserBadgeSourceRow>(LIST_BADGE_SOURCES.bind({user_id: userId}));
	return rows.map((row) => ({
		badgeId: row.badge_id,
		label: row.label,
		number: row.number,
		hidden: row.hidden === true,
	}));
}

export async function deleteExtensionUserRows(userId: UserID): Promise<void> {
	await Promise.all([
		deleteOneOrMany(UserExtensionData.deletePartition({user_id: userId})),
		deleteOneOrMany(UserBadgeSources.deletePartition({user_id: userId})),
	]);
}
