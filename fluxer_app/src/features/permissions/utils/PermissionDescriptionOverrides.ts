// SPDX-License-Identifier: AGPL-3.0-or-later

import type {PermissionSpec} from '@app/features/permissions/utils/PermissionUtils';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const MANAGE_ROLES_COMMUNITY_DESCRIPTOR = msg({
	message: 'Create, edit, or delete roles below your highest role. Also allows editing channel overrides.',
	comment: 'Permission description for Manage Roles at community scope in the role editor.',
});
const MANAGE_ROLES_CHANNEL_DESCRIPTOR = msg({
	message: 'Edit overrides for roles and members in this channel.',
	comment: 'Permission description for Manage Permissions in the channel permission editor.',
});

export function withScopedPermissionDescriptions(
	i18n: I18n,
	specs: ReadonlyArray<PermissionSpec>,
	scope: 'community' | 'channel',
): Array<PermissionSpec> {
	const description = i18n._(
		scope === 'community' ? MANAGE_ROLES_COMMUNITY_DESCRIPTOR : MANAGE_ROLES_CHANNEL_DESCRIPTOR,
	);
	return specs.map((spec) => ({
		...spec,
		permissions: spec.permissions.map((permission) =>
			permission.flag === Permissions.MANAGE_ROLES ? {...permission, description} : permission,
		),
	}));
}
