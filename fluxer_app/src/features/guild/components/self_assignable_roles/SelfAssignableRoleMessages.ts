// SPDX-License-Identifier: AGPL-3.0-or-later

import {msg} from '@lingui/core/macro';

export const EDIT_SECTIONS_DESCRIPTOR = msg({
	message: 'Edit sections',
	comment:
		'Label of the pencil button on the Roles page, and of the button in Community settings, that opens the editor for self-assignable role sections.',
});
export const ROLE_HAS_ELEVATED_PERMISSIONS_DESCRIPTOR = msg({
	message: "Roles with moderation or admin permissions can't be self-assignable.",
	comment:
		'Error under a self-assignable role section in the editor when one of its roles has moderation or admin permissions, in the community or in a channel. The section cannot be saved until that role is removed.',
});
export const ROLE_ABOVE_MODERATOR_ROLES_DESCRIPTOR = msg({
	message: 'Self-assignable roles must be below every role with moderation permissions.',
	comment:
		'Error under a self-assignable role section in the editor when one of its roles is not below every role with moderation permissions in the role list. The section cannot be saved until that role is moved down or removed.',
});
