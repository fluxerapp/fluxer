// SPDX-License-Identifier: AGPL-3.0-or-later

import * as M from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleMessages';
import type {RoleUpdate} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/shared';
import type {Guild} from '@app/features/guild/models/Guild';
import * as PermissionUtils from '@app/features/permissions/utils/PermissionUtils';
import type {I18n} from '@lingui/core';

function changedBits(before: bigint, after: bigint): Array<bigint> {
	const bits: Array<bigint> = [];
	let diff = before ^ after;
	let bit = 1n;
	while (diff !== 0n) {
		if ((diff & bit) !== 0n) {
			bits.push(bit);
			diff &= ~bit;
		}
		bit <<= 1n;
	}
	return bits;
}

function roleDisplayName(guild: Guild, update: RoleUpdate): string {
	const role = guild.roles[update.id];
	if (!role) return '';
	if (role.isEveryone) return '@everyone';
	return update.name?.trim() || role.name;
}

function countRoleChanges(guild: Guild, update: RoleUpdate): number {
	const role = guild.roles[update.id];
	if (!role) return 0;
	let count = 0;
	if (update.permissions !== undefined && update.permissions !== role.permissions) {
		count += changedBits(role.permissions, update.permissions).length;
	}
	if (update.name !== undefined && update.name !== role.name) count += 1;
	if (update.color !== undefined && update.color !== role.color) count += 1;
	if (
		(update.icon !== undefined && update.icon !== role.icon) ||
		(update.unicodeEmoji !== undefined && update.unicodeEmoji !== role.unicodeEmoji)
	) {
		count += 1;
	}
	if (
		(update.hoist !== undefined && update.hoist !== role.hoist) ||
		(update.mentionable !== undefined && update.mentionable !== role.mentionable)
	) {
		count += 1;
	}
	return count;
}

function describeRoleUpdate(i18n: I18n, guild: Guild, update: RoleUpdate): Array<string> {
	const role = guild.roles[update.id];
	if (!role) return [];
	const name = roleDisplayName(guild, update);
	const lines: Array<string> = [];
	if (update.permissions !== undefined && update.permissions !== role.permissions) {
		const bits = changedBits(role.permissions, update.permissions);
		const [first] = bits;
		if (bits.length === 1 && first !== undefined) {
			const permission = PermissionUtils.formatPermissionLabel(i18n, first);
			const turnedOn = (update.permissions & first) !== 0n;
			lines.push(i18n._(turnedOn ? M.SUMMARY_PERMISSION_ON : M.SUMMARY_PERMISSION_OFF, {role: name, permission}));
		} else if (bits.length > 1) {
			lines.push(i18n._(M.SUMMARY_PERMISSIONS_CHANGED, {role: name, count: bits.length}));
		}
	}
	const fields: Array<string> = [];
	if (update.name !== undefined && update.name !== role.name) fields.push(i18n._(M.FIELD_NAME));
	if (update.color !== undefined && update.color !== role.color) fields.push(i18n._(M.FIELD_COLOR));
	if (
		(update.icon !== undefined && update.icon !== role.icon) ||
		(update.unicodeEmoji !== undefined && update.unicodeEmoji !== role.unicodeEmoji)
	) {
		fields.push(i18n._(M.FIELD_ICON));
	}
	if (
		(update.hoist !== undefined && update.hoist !== role.hoist) ||
		(update.mentionable !== undefined && update.mentionable !== role.mentionable)
	) {
		fields.push(i18n._(M.FIELD_MEMBER_LIST));
	}
	if (fields.length > 0) {
		const list = new Intl.ListFormat(i18n.locale, {style: 'long', type: 'conjunction'}).format(fields);
		const capitalised = list.charAt(0).toLocaleUpperCase(i18n.locale) + list.slice(1);
		lines.push(i18n._(M.SUMMARY_FIELDS_CHANGED, {fields: capitalised, role: name}));
	}
	return lines;
}

export function buildRoleChangeSummary(
	i18n: I18n,
	guild: Guild,
	updates: ReadonlyMap<string, RoleUpdate>,
	roleOrderChanged: boolean,
	memberListOrderChanged: boolean,
): string | null {
	const described = [...updates.values()]
		.map((update) => ({update, lines: describeRoleUpdate(i18n, guild, update), count: countRoleChanges(guild, update)}))
		.filter((entry) => entry.lines.length > 0);
	const lines = described.flatMap((entry) => entry.lines);
	if (roleOrderChanged) lines.push(i18n._(M.SUMMARY_ORDER_CHANGED));
	if (memberListOrderChanged) lines.push(i18n._(M.SUMMARY_MEMBER_LIST_ORDER_CHANGED));
	const [first] = lines;
	if (first === undefined) return null;
	if (lines.length === 1) return first;
	const orderChanges = (roleOrderChanged ? 1 : 0) + (memberListOrderChanged ? 1 : 0);
	const total = described.reduce((sum, entry) => sum + entry.count, 0) + orderChanges;
	const [only] = described;
	if (described.length === 1 && orderChanges === 0 && only) {
		return i18n._(M.SUMMARY_CHANGES_FOR_ROLE, {count: total, role: roleDisplayName(guild, only.update)});
	}
	return i18n._(M.SUMMARY_CHANGES, {count: total});
}
