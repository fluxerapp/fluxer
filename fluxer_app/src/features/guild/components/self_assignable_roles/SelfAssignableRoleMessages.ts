// SPDX-License-Identifier: AGPL-3.0-or-later

import {msg} from '@lingui/core/macro';

export const EDIT_SECTIONS_DESCRIPTOR = msg({
	message: 'Edit sections',
	comment:
		'Label of the button on the Roles page and in Community settings that opens the editor for self-assignable role sections, and the title of that editor.',
});
export const ADD_SECTION_DESCRIPTOR = msg({
	message: 'Add section',
	comment: 'Button that adds a new self-assignable role section in the editor.',
});
export const NOTHING_TO_PICK_TITLE_DESCRIPTOR = msg({
	message: "There's nothing to pick here",
	comment:
		'Title of the Roles page when the community has turned off self-assignable roles or has none set up for members.',
});
export const NO_ROLES_YOU_CAN_PICK_DESCRIPTOR = msg({
	message: "This community doesn't have any roles you can pick.",
	comment: 'Description of the Roles page when there are no self-assignable roles for the current member.',
});
export const NO_SECTIONS_TITLE_DESCRIPTOR = msg({
	message: 'No sections yet',
	comment:
		'Title of the Roles page for members who can edit it, when the community has no self-assignable role sections.',
});
export const NO_SECTIONS_FOR_EDITORS_DESCRIPTOR = msg({
	message: 'Add a section with some text and roles, and members can pick those roles here.',
	comment:
		'Description of the Roles page for members who can edit it, when the community has no self-assignable role sections. A button under it adds a section.',
});
export const NO_ROLES_TO_PICK_DESCRIPTOR = msg({
	message: 'There are no roles to pick right now.',
	comment: 'Empty state of the Roles page for members when the community has no self-assignable roles.',
});
export const DELETED_ROLE_NAME_DESCRIPTOR = msg({
	message: 'Deleted role',
	comment:
		'Name shown for a role in a self-assignable role section, or a role a section requires, that no longer exists.',
});
export const ADD_ROLE_DESCRIPTOR = msg({
	message: 'Add role',
	comment: 'Button that opens the role picker in a self-assignable role section editor.',
});
export const SWITCH_LABEL_DESCRIPTOR = msg({
	message: 'Let members pick roles',
	comment:
		'Switch label in the community roles settings. When on, members can give themselves the roles listed on the Roles page.',
});
export const OFF_WITH_SECTIONS_DESCRIPTOR = msg({
	message:
		"Members can't see the Roles page. {count, plural, one {Your # section is saved and comes back} other {Your # sections are saved and come back}} when you turn this on.",
	comment: 'Status under the "Let members pick roles" switch when it is off and sections exist.',
});
export const OFF_WITHOUT_SECTIONS_DESCRIPTOR = msg({
	message: "Members can't see the Roles page. Add a section, then turn this on.",
	comment: 'Status under the "Let members pick roles" switch when it is off and no sections exist.',
});
export const ON_WITHOUT_SECTIONS_DESCRIPTOR = msg({
	message: "Members can see the Roles page, but there's nothing to pick yet. Use Edit sections to add one.",
	comment: 'Status under the "Let members pick roles" switch when it is on but no sections exist.',
});
export const ON_WITH_SECTIONS_DESCRIPTOR = msg({
	message: 'Members can pick from {count, plural, one {# section} other {# sections}} on the Roles page.',
	comment: 'Status under the "Let members pick roles" switch when it is on and sections exist.',
});
export const PICK_ONE_DESCRIPTOR = msg({
	message: 'Pick one. Picking another replaces it.',
	comment:
		'Hint on the Roles page above the roles of a self-assignable role section where members can only have one role.',
});
export const PICK_UP_TO_DESCRIPTOR = msg({
	message: '{held, plural, =0 {Pick up to {count}.} other {Pick up to {count}. You have {held}.}}',
	comment:
		'Hint on the Roles page above the roles of a self-assignable role section with a limit. {count} is the limit and is at least 2. {held} is how many the member has now. When they have none, only the limit is shown.',
});
export const PICK_ANY_DESCRIPTOR = msg({
	message: 'Pick as many as you like.',
	comment: 'Hint on the Roles page above the roles of a self-assignable role section without a limit.',
});
export const AT_LIMIT_DESCRIPTOR = msg({
	message: 'You have {count} of {count}. Remove one to pick another.',
	comment:
		'Shown on the Roles page when the member has as many roles from a section as it allows. {count} is the limit.',
});
