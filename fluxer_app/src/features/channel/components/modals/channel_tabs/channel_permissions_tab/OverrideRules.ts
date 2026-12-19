// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	type PermissionState,
	sortRolesByPosition,
} from '@app/features/app/components/dialogs/shared/PermissionComponents';
import type {PermissionOverwrite} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/shared';
import type {Guild} from '@app/features/guild/models/Guild';

export function stateOf(permission: bigint, overwrite: {allow: bigint; deny: bigint}): PermissionState {
	if ((overwrite.allow & permission) === permission) return 'ALLOW';
	if ((overwrite.deny & permission) === permission) return 'DENY';
	return 'NEUTRAL';
}

export function applyState(
	permissions: ReadonlyArray<bigint>,
	state: PermissionState,
	overwrite: {allow: bigint; deny: bigint},
): {allow: bigint; deny: bigint} {
	let {allow, deny} = overwrite;
	for (const permission of permissions) {
		if (state === 'ALLOW') {
			allow |= permission;
			deny &= ~permission;
		} else if (state === 'DENY') {
			deny |= permission;
			allow &= ~permission;
		} else {
			allow &= ~permission;
			deny &= ~permission;
		}
	}
	return {allow, deny};
}

function isEmptyEveryoneOverwrite(everyoneId: string, overwrite: PermissionOverwrite): boolean {
	return overwrite.id === everyoneId && overwrite.allow === 0n && overwrite.deny === 0n;
}

export function normaliseOverwrites(
	everyoneId: string,
	overwrites: ReadonlyArray<PermissionOverwrite>,
): Array<PermissionOverwrite> {
	return overwrites.filter((overwrite) => !isEmptyEveryoneOverwrite(everyoneId, overwrite));
}

type OverrideDifferenceKind = 'ONLY_HERE' | 'ONLY_IN_CATEGORY' | 'DIFFERENT';

export interface OverrideDifference {
	readonly id: string;
	readonly type: 0 | 1;
	readonly kind: OverrideDifferenceKind;
}

export function diffOverwrites(
	everyoneId: string,
	here: ReadonlyArray<PermissionOverwrite>,
	category: ReadonlyArray<PermissionOverwrite>,
): Array<OverrideDifference> {
	const hereById = new Map(normaliseOverwrites(everyoneId, here).map((overwrite) => [overwrite.id, overwrite]));
	const categoryById = new Map(normaliseOverwrites(everyoneId, category).map((overwrite) => [overwrite.id, overwrite]));
	const differences: Array<OverrideDifference> = [];
	for (const [id, overwrite] of hereById) {
		const other = categoryById.get(id);
		if (!other) differences.push({id, type: overwrite.type, kind: 'ONLY_HERE'});
		else if (other.type !== overwrite.type || other.allow !== overwrite.allow || other.deny !== overwrite.deny) {
			differences.push({id, type: overwrite.type, kind: 'DIFFERENT'});
		}
	}
	for (const [id, overwrite] of categoryById) {
		if (!hereById.has(id)) differences.push({id, type: overwrite.type, kind: 'ONLY_IN_CATEGORY'});
	}
	return differences;
}

export function countBits(value: bigint, within: ReadonlyArray<bigint>): number {
	return within.filter((permission) => (value & permission) === permission).length;
}

export function orderOverwritesForDisplay(
	guild: Guild,
	overwrites: ReadonlyArray<PermissionOverwrite>,
	names: ReadonlyMap<string, string>,
): {everyone: PermissionOverwrite | null; roles: Array<PermissionOverwrite>; members: Array<PermissionOverwrite>} {
	const everyone = overwrites.find((overwrite) => overwrite.id === guild.id) ?? null;
	const byId = new Map(
		overwrites.filter((overwrite) => overwrite.type === 0 && overwrite.id !== guild.id).map((o) => [o.id, o]),
	);
	const known = sortRolesByPosition(Object.values(guild.roles).filter((role) => byId.has(role.id)))
		.map((role) => byId.get(role.id))
		.filter((overwrite): overwrite is PermissionOverwrite => overwrite != null);
	const unknown = [...byId.values()].filter((overwrite) => guild.roles[overwrite.id] == null);
	const members = overwrites
		.filter((overwrite) => overwrite.type === 1)
		.sort((a, b) => (names.get(a.id) ?? '').localeCompare(names.get(b.id) ?? ''));
	return {everyone, roles: [...known, ...unknown], members};
}

export function grantedBits(from: ReadonlyArray<PermissionOverwrite>, to: ReadonlyArray<PermissionOverwrite>): bigint {
	const fromById = new Map(from.map((overwrite) => [overwrite.id, overwrite]));
	const toById = new Map(to.map((overwrite) => [overwrite.id, overwrite]));
	let granted = 0n;
	for (const id of new Set([...fromById.keys(), ...toById.keys()])) {
		const before = fromById.get(id);
		const after = toById.get(id);
		const beforeAllow = before?.allow ?? 0n;
		const beforeDeny = before?.deny ?? 0n;
		const afterAllow = after?.allow ?? 0n;
		const afterDeny = after?.deny ?? 0n;
		granted |= (beforeDeny & ~afterDeny) | (afterAllow & ~beforeAllow);
	}
	return granted;
}
