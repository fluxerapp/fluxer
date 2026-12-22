// SPDX-License-Identifier: AGPL-3.0-or-later

import {resolveChannelPermissions} from '@app/features/permissions/utils/PermissionUtils';
import {DEFAULT_PERMISSIONS, Permissions} from '@fluxer/constants/src/ChannelConstants';

interface OverrideBits {
	readonly id: string;
	readonly type: 0 | 1;
	readonly allow: bigint;
	readonly deny: bigint;
}

interface OverrideSubject {
	readonly everyoneId: string;
	readonly ownerId: string | null;
	readonly roles: Readonly<Record<string, {readonly permissions: bigint}>>;
	readonly overwrites: Readonly<Record<string, OverrideBits>>;
	readonly target: OverrideBits;
	readonly memberRoleIds: ReadonlyArray<string> | null;
}

type PermissionSource =
	| {readonly kind: 'OWNER'}
	| {readonly kind: 'ADMINISTRATOR'; readonly roleId: string}
	| {readonly kind: 'EVERYONE_OVERRIDE'}
	| {readonly kind: 'ROLE_OVERRIDE'; readonly roleIds: ReadonlyArray<string>}
	| {readonly kind: 'MEMBER_OVERRIDE'}
	| {readonly kind: 'ROLE'; readonly roleId: string}
	| {readonly kind: 'EVERYONE'}
	| {readonly kind: 'NOBODY'};

export interface PermissionResult {
	readonly allowed: boolean;
	readonly source: PermissionSource;
}

interface OverrideResult {
	readonly result: PermissionResult;
	readonly withoutThisOverride: PermissionResult | null;
}

interface Subject {
	readonly userId: string | null;
	readonly roleIds: ReadonlyArray<string>;
}

function subjectOf(input: OverrideSubject): Subject {
	const {target, everyoneId} = input;
	if (target.type === 1) return {userId: target.id, roleIds: input.memberRoleIds ?? []};
	if (target.id === everyoneId) return {userId: null, roleIds: []};
	return {userId: null, roleIds: [target.id]};
}

function computeFor(
	input: OverrideSubject,
	subject: Subject,
	overwrites: Readonly<Record<string, OverrideBits>>,
): bigint {
	return resolveChannelPermissions({
		everyoneId: input.everyoneId,
		userId: subject.userId,
		roleIds: subject.roleIds,
		roles: input.roles,
		overwrites,
		includeMemberOverwrites: true,
	});
}

function resolveOutcome(
	input: OverrideSubject,
	subject: Subject,
	overwrites: Readonly<Record<string, OverrideBits>>,
	permission: bigint,
): PermissionResult {
	if (subject.userId != null && subject.userId === input.ownerId) return {allowed: true, source: {kind: 'OWNER'}};
	const allowed = (computeFor(input, subject, overwrites) & permission) === permission;
	const everyonePermissions = input.roles[input.everyoneId]?.permissions ?? DEFAULT_PERMISSIONS;
	const adminRole = [input.everyoneId, ...subject.roleIds].find(
		(roleId) => ((input.roles[roleId]?.permissions ?? 0n) & Permissions.ADMINISTRATOR) === Permissions.ADMINISTRATOR,
	);
	if (adminRole != null) return {allowed: true, source: {kind: 'ADMINISTRATOR', roleId: adminRole}};
	const memberOverwrite = subject.userId != null ? overwrites[subject.userId] : undefined;
	if (memberOverwrite != null && ((memberOverwrite.allow | memberOverwrite.deny) & permission) !== 0n) {
		return {allowed, source: {kind: 'MEMBER_OVERRIDE'}};
	}
	const roleOverrides = subject.roleIds.filter((roleId) => {
		const overwrite = overwrites[roleId];
		if (overwrite == null) return false;
		return ((allowed ? overwrite.allow : overwrite.deny) & permission) !== 0n;
	});
	if (roleOverrides.length > 0) return {allowed, source: {kind: 'ROLE_OVERRIDE', roleIds: roleOverrides}};
	const everyoneOverwrite = overwrites[input.everyoneId];
	if (everyoneOverwrite != null && ((everyoneOverwrite.allow | everyoneOverwrite.deny) & permission) !== 0n) {
		return {allowed, source: {kind: 'EVERYONE_OVERRIDE'}};
	}
	if ((everyonePermissions & permission) === permission) return {allowed, source: {kind: 'EVERYONE'}};
	const grantingRole = subject.roleIds.find(
		(roleId) => ((input.roles[roleId]?.permissions ?? 0n) & permission) === permission,
	);
	if (grantingRole != null) return {allowed, source: {kind: 'ROLE', roleId: grantingRole}};
	return {allowed, source: {kind: 'NOBODY'}};
}

export function resolveOverrideOutcome(input: OverrideSubject, permission: bigint): OverrideResult {
	const subject = subjectOf(input);
	const overwrites = {...input.overwrites, [input.target.id]: input.target};
	const result = resolveOutcome(input, subject, overwrites, permission);
	const setHere = ((input.target.allow | input.target.deny) & permission) !== 0n;
	if (!setHere) return {result, withoutThisOverride: null};
	const {[input.target.id]: _removed, ...rest} = overwrites;
	return {result, withoutThisOverride: resolveOutcome(input, subject, rest, permission)};
}
