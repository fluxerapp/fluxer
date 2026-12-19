// SPDX-License-Identifier: AGPL-3.0-or-later

import {msg} from '@lingui/core/macro';

export const CREATE_ROLE = msg({
	message: 'Create role',
	comment: 'Button in community settings that creates a new role.',
});
export const SEARCH_ROLES = msg({
	message: 'Search roles',
	comment: 'Placeholder of the search field above the role list in community settings.',
});
export const DEFAULT_PERMISSIONS = msg({
	message: 'Default permissions',
	comment: 'Title of the @everyone entry in community roles settings. These permissions apply to every member.',
});
export const DEFAULT_PERMISSIONS_HINT = msg({
	message: '@everyone, applies to all members',
	comment: 'Second line of the Default permissions entry in community roles settings. Keep @everyone as it is.',
});
export const ROLES_COUNT_LABEL = msg({
	message: '{count, plural, one {# role} other {# roles}}',
	comment: 'Column label above the role list in community settings, such as "8 roles".',
});
export const MEMBERS_COLUMN_LABEL = msg({
	message: 'Members',
	comment: 'Column label above the member counts in the community role list.',
});
export const ROLE_LIST_LABEL = msg({
	message: 'Roles',
	comment: 'Accessible label of the role list in community settings.',
});
export const ROLES_MATCH_COUNT = msg({
	message: '{shown} of {count, plural, one {# role} other {# roles}}',
	comment: 'Column label above the role list while searching, such as "3 of 249 roles".',
});
export const NO_ROLES_MATCH = msg({
	message: 'No roles match your search.',
	comment: 'Shown in the community role list when the search finds nothing.',
});
export const NO_ROLES_YET = msg({
	message: 'No roles yet.',
	comment: 'Shown in the community role list when the community has no roles other than @everyone.',
});
export const ROLE_SEARCH_RESULTS = msg({
	message: '{count, plural, =0 {No roles found} one {# role found} other {# roles found}}',
	comment: 'Screen reader announcement after typing in the role search field.',
});
export const MEMBER_COUNT = msg({
	message: '{count, plural, one {# member} other {# members}}',
	comment: 'Number of members who have a role, shown under the role name in the role editor.',
});
export const MORE_ACTIONS_FOR = msg({
	message: 'More actions for {role}',
	comment: 'Accessible label of the menu button on a role. {role} is the role name.',
});
export const ROLE_MOVED = msg({
	message: '{role} moved to position {position} of {total}.',
	comment: 'Screen reader announcement after moving a role in the list. {position} and {total} are numbers.',
});
export const ROLE_CANT_MOVE = msg({
	message: "{role} can't move there.",
	comment: 'Screen reader announcement when a role cannot be moved further with the keyboard.',
});
export const LOCKED_ROLE_LABEL = msg({
	message: "You can't change this role",
	comment: 'Accessible label of the lock icon on a role in the community role list.',
});
export const TAB_DISPLAY = msg({
	message: 'Display',
	comment: 'Tab in the role editor with the role name, color, icon and member list options.',
});
export const TAB_PERMISSIONS = msg({
	message: 'Permissions',
	comment: 'Tab in the role editor with the permission switches.',
});
export const TAB_MEMBERS = msg({
	message: 'Members',
	comment: 'Tab in the role editor with the members who have the role.',
});
export const BACK_TO_ROLES = msg({
	message: 'Back to roles',
	comment: 'Button that returns to the role list, shown above the role editor on mobile and in Member list order mode.',
});
export const DUPLICATE_ROLE = msg({
	message: 'Duplicate role',
	comment: 'Menu action that creates a copy of a role.',
});
export const COPY_ROLE_ID = msg({
	message: 'Copy role ID',
	comment: 'Menu action that copies the role ID.',
});
export const MOVE_UP = msg({
	message: 'Move up',
	comment: 'Menu action that moves a role one place higher in the role list.',
});
export const MOVE_DOWN = msg({
	message: 'Move down',
	comment: 'Menu action that moves a role one place lower in the role list.',
});
export const DELETE_ROLE = msg({
	message: 'Delete role',
	comment: 'Menu action and dialog button that delete a role.',
});
export const DELETE_ROLE_TITLE = msg({
	message: 'Delete {role}?',
	comment: 'Title of the dialog that confirms deleting a role. {role} is the role name.',
});
export const DELETE_ROLE_BODY_COUNT = msg({
	message:
		"{count, plural, =0 {No members have this role.} one {# member loses this role.} other {# members lose this role.}} This can't be undone.",
	comment: 'Body of the dialog that confirms deleting a role.',
});
export const DELETE_ROLE_BODY = msg({
	message: "Everyone who has this role loses it. This can't be undone.",
	comment: 'Body of the dialog that confirms deleting a role when the member count is not known.',
});
export const ROLE_DELETED = msg({
	message: 'Role deleted',
	comment: 'Toast after a role was deleted.',
});
export const ROLE_DELETE_FAILED = msg({
	message: "Couldn't delete {role}. Try again.",
	comment: 'Error toast when deleting a role fails. {role} is the role name.',
});
export const ROLE_CREATED = msg({
	message: 'Role created',
	comment: 'Toast after a role was created.',
});
export const ROLE_CREATE_FAILED = msg({
	message: "Couldn't create the role. Try again.",
	comment: 'Error toast when creating a role fails.',
});
export const NEW_ROLE_NAME = msg({
	message: 'New role',
	comment: 'Name given to a newly created role.',
});
export const ROLE_COPY_NAME = msg({
	message: '{name} copy',
	comment: 'Name of a duplicated role. {name} is the original role name.',
});
export const ROLES_SAVED = msg({
	message: 'Roles saved',
	comment: 'Toast after role changes were saved.',
});
export const ROLES_SAVE_FAILED = msg({
	message: "Couldn't save your changes. Try again.",
	comment: 'Error toast when saving role changes fails.',
});
export const ROLE_NAME_REQUIRED = msg({
	message: 'Give the role a name before saving.',
	comment: 'Error under the role name field when it is empty.',
});
export const SUMMARY_CHANGES_FOR_ROLE = msg({
	message: '{count, plural, one {# change} other {# changes}} for {role}',
	comment: 'Unsaved changes summary when several settings of one role changed. {role} is the role name.',
});
export const SUMMARY_CHANGES = msg({
	message: '{count, plural, one {# change} other {# changes}} to roles',
	comment: 'Unsaved changes summary when several roles or the role order changed.',
});
export const SUMMARY_PERMISSION_ON = msg({
	message: '{permission} turned on for {role}',
	comment: 'Line in the unsaved changes summary. {role} is a role name, {permission} a permission name.',
});
export const SUMMARY_PERMISSION_OFF = msg({
	message: '{permission} turned off for {role}',
	comment: 'Line in the unsaved changes summary. {role} is a role name, {permission} a permission name.',
});
export const SUMMARY_PERMISSIONS_CHANGED = msg({
	message: '{count, plural, one {# permission} other {# permissions}} changed for {role}',
	comment: 'Line in the unsaved changes summary when several permissions of one role changed.',
});
export const SUMMARY_FIELDS_CHANGED = msg({
	message: '{fields} changed for {role}',
	comment: 'Line in the unsaved changes summary. {fields} is a list such as "Name and color", {role} a role name.',
});
export const FIELD_NAME = msg({
	message: 'name',
	comment: 'Item in a list of changed role settings, as in "Name and color changed for Artists".',
});
export const FIELD_COLOR = msg({
	message: 'color',
	comment: 'Item in a list of changed role settings, as in "Name and color changed for Artists".',
});
export const FIELD_ICON = msg({
	message: 'icon',
	comment: 'Item in a list of changed role settings, as in "Name and icon changed for Artists".',
});
export const FIELD_MEMBER_LIST = msg({
	message: 'member list options',
	comment: 'Item in a list of changed role settings, as in "Color and member list options changed for Artists".',
});
export const SUMMARY_ORDER_CHANGED = msg({
	message: 'Role order changed',
	comment: 'Line in the unsaved changes summary when roles were moved.',
});
export const SUMMARY_MEMBER_LIST_ORDER_CHANGED = msg({
	message: 'Member list order changed',
	comment: 'Line in the unsaved changes summary when the member list order changed.',
});
export const ROLE_NAME = msg({
	message: 'Name',
	comment: 'Label of the role name field.',
});
export const ROLE_COLOR = msg({
	message: 'Color',
	comment: 'Label of the role color choice.',
});
export const ROLE_COLOR_DEFAULT = msg({
	message: 'Default',
	comment: 'Accessible label of the swatch that removes the role color.',
});
export const SECTION_PREVIEW = msg({
	message: 'Preview',
	comment: 'Section heading in the role Display tab above a sample chat message.',
});
export const PREVIEW_MEMBER_NAME = msg({
	message: 'Robin',
	comment:
		'Made-up member name in the sample chat message of the role editor. Use a common first name in your language.',
});
export const PREVIEW_MESSAGE_TEXT = msg({
	message: 'Anyone up for a game later tonight?',
	comment: 'Sample chat message in the role editor preview. Translate as an ordinary everyday chat line.',
});
export const SECTION_MEMBER_LIST = msg({
	message: 'Member list and mentions',
	comment: 'Section heading in the role Display tab.',
});
export const HOIST_LABEL = msg({
	message: 'Show members with this role separately',
	comment: 'Switch in the role editor. When on, members with this role get their own group in the member list.',
});
export const HOIST_HINT = msg({
	message: 'They get their own group in the member list.',
	comment: 'Hint under the switch that shows members with a role separately.',
});
export const MENTIONABLE_LABEL = msg({
	message: 'Let anyone mention this role',
	comment: 'Switch in the role editor that lets every member mention the role.',
});
export const MENTIONABLE_HINT = msg({
	message: 'Members with {permission} can always mention it.',
	comment: 'Hint under the role mention switch. {permission} is the name of the Mention @everyone permission.',
});
export const SEARCH_PERMISSIONS = msg({
	message: 'Search permissions',
	comment: 'Placeholder of the permission search field.',
});
export const FILTER_ALL = msg({
	message: 'All',
	comment: 'Filter option that shows every permission.',
});
export const FILTER_ON = msg({
	message: 'Turned on',
	comment: 'Filter option that shows only the permissions that are on.',
});
export const PERMISSION_FILTER = msg({
	message: 'Show permissions',
	comment: 'Accessible label of the All and Turned on filter in the permission list.',
});
export const CLEAR_PERMISSIONS = msg({
	message: 'Clear permissions',
	comment: 'Button that turns off every permission of a role that you can change.',
});
export const GROUP_COUNT = msg({
	message: '{on} of {total} on',
	comment: 'Count next to a permission group heading. {on} and {total} are numbers.',
});
export const NO_PERMISSIONS_MATCH = msg({
	message: 'No permissions match your search.',
	comment: 'Shown when the permission search finds nothing.',
});
export const NO_PERMISSIONS_ON = msg({
	message: 'This role has no permissions turned on.',
	comment: 'Shown with the Turned on filter when the role has no permissions.',
});
export const PERMISSION_RESULTS = msg({
	message: '{count, plural, =0 {No permissions found} one {# permission found} other {# permissions found}}',
	comment: 'Screen reader announcement after filtering the permission list.',
});
export const REASON_MISSING_PERMISSION = msg({
	message: "You don't have this permission.",
	comment: 'Reason under a permission switch that the current member cannot turn on.',
});
export const REASON_WOULD_REMOVE_OWN = msg({
	message: 'Turning this off would remove it from you.',
	comment: 'Reason under a permission switch that the current member cannot turn off.',
});
export const SENSITIVE_PERMISSION = msg({
	message: 'Give this only to people you trust.',
	comment: 'Warning under a powerful permission such as Ban members when it is turned on for a role.',
});
export const SELF_ASSIGNABLE_GRANT = msg({
	message: 'Everyone who picked this role on the Roles page gets this permission.',
	comment: 'Warning under a powerful permission when the role is one members can pick for themselves.',
});
export const ADMINISTRATOR_NOTICE = msg({
	message: "With Administrator on, the switches below don't limit this role.",
	comment: 'Notice above the permission list when the role has the Administrator permission.',
});
export const YOUR_HIGHEST_ROLE_NOTICE = msg({
	message: 'Your highest role is {role}.',
	comment: 'Notice above the permission list for members who are not the community owner. {role} is a role name.',
});
export const NO_MANAGE_ROLES_NOTICE = msg({
	message: 'You need the {permission} permission to change roles.',
	comment: 'Notice in the role editor when the member cannot manage roles. {permission} is the permission name.',
});
export const LOCKED_ROLE_NOTICE = msg({
	message: 'This role is at or above your highest role. You can view it but not change it.',
	comment: 'Notice at the top of the role editor when the role is above the member who is editing.',
});
export const MANAGED_ROLE_NOTICE = msg({
	message:
		"This role belongs to {botName}. It's added to the bot automatically and deleted when the bot leaves. You can still change its name, color, and permissions.",
	comment: 'Notice at the top of the role editor for a role that belongs to a bot. {botName} is the bot name.',
});
export const A_BOT = msg({
	message: 'a bot',
	comment:
		'Used as {botName} in the bot role notice when the bot name is not known, as in "This role belongs to a bot."',
});
export const MANAGED_ROLE_ORPHAN_NOTICE = msg({
	message: 'This role belonged to a bot that has left the community. You can delete it.',
	comment: 'Notice at the top of the role editor for a bot role whose bot is no longer in the community.',
});
export const REMOVAL_WOULD_REMOVE_OWN = msg({
	message: 'You have this role, and losing it would remove permissions from you.',
	comment: 'Reason a member cannot delete a role, or remove themselves from it, because they would lose permissions.',
});
export const MANAGED_DELETE_REASON = msg({
	message: 'Remove the bot from the community to delete this role.',
	comment: 'Hint on the disabled Delete role action for a role that belongs to a bot.',
});
export const MANAGED_MEMBERS_NOTICE = msg({
	message: "Members can't be added to or removed from a bot's role.",
	comment: 'Notice in the Members tab of a role that belongs to a bot.',
});
export const SEARCH_MEMBERS = msg({
	message: 'Search members',
	comment: 'Placeholder of the member search field in the role editor.',
});
export const ADD_MEMBERS = msg({
	message: 'Add members',
	comment: 'Button in the Members tab of the role editor that opens a member picker.',
});
export const ROLE_HAS_PERMISSIONS_YOU_LACK = msg({
	message: "This role has {permissions}, which you don't have. You can't change its permissions.",
	comment: 'Notice above the permission list when the role holds permissions the editor lacks.',
});
export const ROLE_HAS_UNLISTED_PERMISSIONS_YOU_LACK = msg({
	message: "This role has permissions you don't have. You can't change its permissions.",
	comment:
		'Notice above the permission list when the role holds permissions the editor lacks and none of them are listed.',
});
export const MEMBER_LIST_ORDER_SAVE_FAILED = msg({
	message: "Couldn't save the member list order. Try again.",
	comment: 'Error toast when saving or resetting the member list order fails without a server message.',
});
export const SAVE_NEEDS_PERMISSIONS = msg({
	message: "Not saved. A role would have permissions you don't have.",
	comment: 'Error toast when saving roles would give a role permissions the editor lacks.',
});
export const SAVE_WOULD_REMOVE_OWN = msg({
	message: 'Not saved. These changes would remove permissions you have.',
	comment: 'Error toast when saving roles would take a permission away from the editor.',
});
export const SEARCH_PEOPLE_TO_ADD = msg({
	message: 'Search people to add',
	comment: 'Placeholder of the search field while adding members to a role.',
});
export const MEMBERS_WITH_ROLE_LIST = msg({
	message: 'Members with {role}',
	comment: 'Accessible label of the list of members who have a role.',
});
export const ADD_MEMBERS_LIST = msg({
	message: 'Members you can add',
	comment: 'Accessible label of the member picker list in the role editor.',
});
export const NO_MEMBERS_WITH_ROLE = msg({
	message: 'No members have this role yet.',
	comment: 'Empty state of the Members tab in the role editor.',
});
export const NO_MEMBERS_MATCH = msg({
	message: 'No members match your search.',
	comment: 'Shown when the member search in the role editor finds nothing.',
});
export const MEMBER_RESULTS = msg({
	message: '{count, plural, =0 {No members found} one {# member found} other {# members found}}',
	comment: 'Screen reader announcement after searching members.',
});
export const CONFIRM_REMOVE_MEMBER = msg({
	message: 'Remove',
	comment:
		'Button in the Members tab of the role editor that appears after pressing the remove button on a member. Takes the role away from the member.',
});
export const REMOVE_MEMBER_FROM_ROLE = msg({
	message: 'Remove {name} from {role}',
	comment: 'Accessible label of the button that removes a member from a role. {name} is the member, {role} the role.',
});
export const MEMBERS_LOAD_FAILED = msg({
	message: "Couldn't load members.",
	comment: 'Shown in the Members tab of the role editor when loading fails.',
});
export const MEMBERS_SHOWING = msg({
	message: 'Showing {shown} of {total}. Search to find others.',
	comment: 'Line under the member list in the role editor when not every member is shown.',
});
export const COUNTS_LOAD_FAILED = msg({
	message: "Couldn't load member counts.",
	comment: 'Notice above the role list when the number of members per role could not be loaded.',
});
export const MEMBER_CHANGE_FAILED = msg({
	message: "Couldn't change the role for this member.",
	comment: 'Error toast when adding or removing a member from a role fails.',
});
export const TRY_AGAIN = msg({
	message: 'Try again',
	comment: 'Button that retries loading.',
});
export const MEMBER_LIST_ORDER = msg({
	message: 'Member list order',
	comment:
		'Button in the roles list, and the heading of the mode it opens, that sets the order of role groups in the member list.',
});
export const MEMBER_LIST_ORDER_HINT = msg({
	message: 'Drag roles, or use Alt and the arrow keys, to set the order they appear in the member list.',
	comment: 'Helper text at the top of the member list order mode in the roles list.',
});
export const MEMBER_LIST_ORDER_MOBILE_HINT = msg({
	message: 'Tap a role to move it up or down. Roles higher in this list show first in the member list.',
	comment: 'Helper text at the top of the member list order view in the roles list on phones.',
});
export const RESET_MEMBER_LIST_ORDER = msg({
	message: 'Use role order',
	comment: 'Button in the member list order view that orders role groups in the member list by the role order again.',
});
export const MEMBER_LIST_ORDER_EMPTY = msg({
	message:
		'No roles are shown separately yet. Turn on "Show members with this role separately" on a role to order it here.',
	comment:
		'Shown in the member list order mode when no role is shown separately in the member list. The quoted text is the switch label in the role editor and must match its translation.',
});
export const MEMBER_LIST_ORDER_SAVED = msg({
	message: 'Member list order saved',
	comment: 'Toast after saving the member list order.',
});
export const DONE = msg({
	message: 'Done',
	comment: 'Button that closes the member picker in the role editor. Members are added as soon as they are picked.',
});
export const EVERYONE_EDITOR_DESCRIPTION = msg({
	message: 'These permissions apply to every member, including people without any role.',
	comment: 'Description under the Default permissions heading in the role editor.',
});
