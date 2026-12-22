// SPDX-License-Identifier: AGPL-3.0-or-later

import {msg} from '@lingui/core/macro';

export const PAGE_DESCRIPTION = msg({
	message: 'Overrides change what a role or member can do in this channel only.',
	comment: 'Description at the top of the channel permissions settings.',
});
export const CATEGORY_PAGE_DESCRIPTION = msg({
	message: 'Overrides change what a role or member can do in the channels of this category that are synced with it.',
	comment: 'Description at the top of the category permissions settings.',
});
export const SYNCED = msg({
	message: 'Synced with the {category} category.',
	comment:
		'Notice in channel permissions when the channel uses the same overrides as its category. {category} is the category name.',
});
export const NOT_SYNCED = msg({
	message:
		'Not synced with the {category} category. {count, plural, one {# override is} other {# overrides are}} different.',
	comment:
		'Notice in channel permissions when the overrides differ from the category. {category} is the category name.',
});
export const SHOW_DIFFERENCES = msg({
	message: 'Show differences',
	comment: 'Button that shows how the channel overrides differ from its category.',
});
export const HIDE_DIFFERENCES = msg({
	message: 'Hide differences',
	comment: 'Button that hides the list of differences between the channel and its category.',
});
export const SYNC_NOW = msg({
	message: 'Sync now',
	comment: 'Button that replaces the channel overrides with the ones from its category.',
});
export const DIFFERENCE_ONLY_HERE = msg({
	message: '{name} is only in this channel',
	comment: 'Line in the list of differences between a channel and its category. {name} is a role or member.',
});
export const DIFFERENCE_ONLY_IN_CATEGORY = msg({
	message: '{name} is only in the category',
	comment: 'Line in the list of differences between a channel and its category. {name} is a role or member.',
});
export const DIFFERENCE_DIFFERENT = msg({
	message: '{name} has different permissions',
	comment: 'Line in the list of differences between a channel and its category. {name} is a role or member.',
});
export const SYNC_TITLE = msg({
	message: 'Sync with the {category} category?',
	comment:
		'Title of the dialog that confirms syncing channel overrides with the category. {category} is the category name.',
});
export const SYNC_BODY = msg({
	message: 'Every override on this channel will be replaced with the ones from the {category} category.',
	comment: 'Body of the dialog that confirms syncing channel overrides with the category.',
});
export const SYNC_BODY_UNSAVED = msg({
	message:
		'Every override on this channel will be replaced with the ones from the {category} category. Your unsaved changes on this page will be lost.',
	comment: 'Body of the sync dialog when there are unsaved changes.',
});
export const VIEW_CHANNEL_HINT = msg({
	message: 'See this channel.',
	comment: 'Description of the View channel permission in a role or member override.',
});
export const CONNECT_HINT = msg({
	message: 'Join this voice channel and hear others.',
	comment: 'Description of the Connect permission in a role or member override.',
});
export const SYNCED_TOAST = msg({
	message: 'Synced with {category}',
	comment: 'Toast after syncing channel overrides with the category.',
});
export const PRIVATE_CHANNEL = msg({
	message: 'Private channel',
	comment: 'Switch in channel permissions that hides the channel from everyone except the roles and members added.',
});
export const PRIVATE_CHANNEL_HINT = msg({
	message: 'Only the roles and members you add as overrides can see this channel.',
	comment: 'Hint under the Private channel switch.',
});
export const PRIVATE_CATEGORY = msg({
	message: 'Private category',
	comment: 'Switch in category permissions that hides the category from everyone except the roles and members added.',
});
export const PRIVATE_CATEGORY_HINT = msg({
	message: 'Only the roles and members you add as overrides can see this category and its synced channels.',
	comment: 'Hint under the Private category switch.',
});
export const PRIVATE_KEEPS_YOU = msg({
	message: 'View channel is now allowed for {role}. You keep access through it.',
	comment:
		'Line under the Private channel switch after turning it on, when the editor role was added so they still see the channel.',
});
export const ADD_OVERRIDE = msg({
	message: 'Add role or member',
	comment: 'Button that adds a role or member override to the channel.',
});
export const GROUP_ROLES = msg({
	message: 'Roles',
	comment: 'Group label in the channel override list.',
});
export const GROUP_MEMBERS = msg({
	message: 'Members',
	comment: 'Group label in the channel override list.',
});
export const SUMMARY_NONE = msg({
	message: 'Nothing set',
	comment: 'Summary of a channel override that sets nothing.',
});
export const ALLOWED_COUNT = msg({
	message: '{count} allowed',
	comment: 'Part of the summary of a channel override, such as "3 allowed".',
});
export const DENIED_COUNT = msg({
	message: '{count} denied',
	comment: 'Part of the summary of a channel override, such as "2 denied".',
});
export const REMOVE_OVERRIDE = msg({
	message: 'Remove override',
	comment: 'Button and menu item that remove the selected channel override.',
});
export const BACK_TO_OVERRIDES = msg({
	message: 'Back to overrides',
	comment: 'Button above the channel override editor on mobile that returns to the list of overrides.',
});
export const SUBJECT_ROLE = msg({
	message: 'Results show what a member with only the {role} role gets here.',
	comment: 'Description under a role override heading in channel permissions.',
});
export const SUBJECT_EVERYONE = msg({
	message: 'Applies to every member. Results show what a member without any role gets here.',
	comment: 'Description under the @everyone override heading in channel permissions.',
});
export const SUBJECT_MEMBER = msg({
	message: 'Results show what {name} gets here with their current roles.',
	comment: 'Description under a member override heading in channel permissions. {name} is the member name.',
});
export const SEARCH_PERMISSIONS = msg({
	message: 'Search permissions',
	comment: 'Placeholder of the permission search field.',
});
export const FILTER_ALL = msg({
	message: 'All',
	comment: 'Filter option that shows every permission in a channel override.',
});
export const FILTER_SET_HERE = msg({
	message: 'Set here',
	comment: 'Filter option that shows only the permissions this override allows or denies.',
});
export const PERMISSION_FILTER = msg({
	message: 'Show permissions',
	comment: 'Accessible label of the All and Set here filter.',
});
export const SET_SHOWN = msg({
	message: 'Set all shown',
	comment: 'Accessible label of the menu that sets every permission shown in the list at once.',
});
export const ALLOW_SHOWN = msg({
	message: 'Allow all shown',
	comment: 'Menu action that allows every permission shown in the filtered list.',
});
export const DEFAULT_SHOWN = msg({
	message: 'Set all shown to Default',
	comment: 'Menu action that clears every permission shown in the filtered list.',
});
export const DENY_SHOWN = msg({
	message: 'Deny all shown',
	comment: 'Menu action that denies every permission shown in the filtered list.',
});
export const BULK_SKIPPED = msg({
	message:
		"{count, plural, one {# permission wasn't changed} other {# permissions weren't changed}}. Changing {count, plural, one {it} other {them}} would remove {count, plural, one {it} other {them}} from you.",
	comment: 'Notice after setting many permissions at once when some were skipped.',
});
export const NO_PERMISSIONS_MATCH = msg({
	message: 'No permissions match your search.',
	comment: 'Empty state of the channel permission list.',
});
export const NOTHING_SET_HERE = msg({
	message: "This override doesn't allow or deny anything yet.",
	comment: 'Empty state of the Set here filter.',
});
export const PERMISSION_RESULTS = msg({
	message: '{count, plural, =0 {No permissions found} one {# permission found} other {# permissions found}}',
	comment: 'Screen reader announcement after filtering the permission list.',
});
export const REASON_MISSING = msg({
	message: "You don't have this permission in this channel.",
	comment: 'Reason under a channel permission the editor cannot change.',
});
export const REASON_WOULD_REMOVE_OWN = msg({
	message: 'Changing this would remove it from you.',
	comment: 'Reason under a channel permission the editor cannot change because they would lose it.',
});
export const WARNING_DENY_REMOVES = msg({
	message: 'Deny would remove this permission from you.',
	comment: 'Line under a channel permission when only the Deny choice is blocked.',
});
export const WARNING_DENY_REMOVES_USE_PRIVATE = msg({
	message: 'Deny would remove this permission from you. To keep your access, use the Private channel switch instead.',
	comment:
		'Line under View channel in the @everyone override when Deny is blocked. Points to the Private channel switch.',
});
export const WARNING_DENY_REMOVES_USE_PRIVATE_CATEGORY = msg({
	message: 'Deny would remove this permission from you. To keep your access, use the Private category switch instead.',
	comment: 'Line under View channel in the @everyone override of a category when Deny is blocked.',
});
export const WARNING_DEFAULT_REMOVES = msg({
	message: 'Default would remove this permission from you.',
	comment: 'Line under a channel permission when only the Default choice is blocked.',
});
export const NO_MANAGE_NOTICE = msg({
	message: 'You need Manage channel and Manage permissions to change overrides here.',
	comment: 'Notice in channel permissions when the member lacks a permission needed to edit overrides.',
});
export const RESULT_PREFIX = msg({
	message: 'Result: {text}',
	comment: 'Line under each channel permission. {text} is the outcome, such as "allowed by the Moderators role".',
});
export const WITHOUT_PREFIX = msg({
	message: 'Without this override: {text}',
	comment: 'Line under a channel permission that this override sets. {text} is the outcome without it.',
});
export const SOURCE_OWNER = msg({
	message: 'allowed, the owner has every permission',
	comment: 'Part of a channel permission result line.',
});
export const SOURCE_ADMINISTRATOR = msg({
	message: 'allowed, {role} has Administrator',
	comment: 'Part of a channel permission result line. {role} is a role name or @everyone.',
});
export const SOURCE_EVERYONE_OVERRIDE_ALLOWED = msg({
	message: 'allowed for @everyone in this channel',
	comment: 'Part of a channel permission result line.',
});
export const SOURCE_EVERYONE_OVERRIDE_DENIED = msg({
	message: 'denied for @everyone in this channel',
	comment: 'Part of a channel permission result line.',
});
export const SOURCE_ROLE_OVERRIDE_ALLOWED = msg({
	message: 'allowed by the {roles} override in this channel',
	comment: 'Part of a channel permission result line. {roles} is one or more role names.',
});
export const SOURCE_ROLE_OVERRIDE_DENIED = msg({
	message: 'denied by the {roles} override in this channel',
	comment: 'Part of a channel permission result line. {roles} is one or more role names.',
});
export const SOURCE_MEMBER_OVERRIDE_ALLOWED = msg({
	message: "allowed by this member's override",
	comment: 'Part of a channel permission result line.',
});
export const SOURCE_MEMBER_OVERRIDE_DENIED = msg({
	message: "denied by this member's override",
	comment: 'Part of a channel permission result line.',
});
export const SOURCE_ROLE = msg({
	message: 'allowed by the {role} role',
	comment: 'Part of a channel permission result line. {role} is a role name.',
});
export const SOURCE_EVERYONE = msg({
	message: 'allowed for @everyone by default',
	comment: 'Part of a channel permission result line.',
});
export const SOURCE_NOBODY = msg({
	message: 'not allowed by any role',
	comment: 'Part of a channel permission result line.',
});
export const SOURCE_NOBODY_EVERYONE = msg({
	message: 'not allowed for @everyone by default',
	comment: 'Part of a channel permission result line in the @everyone override.',
});
export const SAVED = msg({
	message: 'Permissions saved',
	comment: 'Toast after saving channel permissions.',
});
export const SAVE_FAILED = msg({
	message: "Couldn't save the permissions. Try again.",
	comment: 'Error toast when saving channel permissions fails.',
});
export const SUMMARY_SET = msg({
	message: '{permission} set to {state} for {name}',
	comment: 'Line in the unsaved changes summary. {state} is Allow, Default or Deny.',
});
export const SUMMARY_MANY = msg({
	message: '{count, plural, one {# permission} other {# permissions}} changed for {name}',
	comment: 'Line in the unsaved changes summary.',
});
export const SUMMARY_ADDED = msg({
	message: 'Override added for {name}',
	comment: 'Line in the unsaved changes summary.',
});
export const SUMMARY_REMOVED = msg({
	message: 'Override removed for {name}',
	comment: 'Line in the unsaved changes summary.',
});
export const SUMMARY_MORE = msg({
	message: '{count, plural, one {and #\u00A0more\u00A0change} other {and #\u00A0more\u00A0changes}}',
	comment: 'End of the unsaved changes summary.',
});
export const UNKNOWN_ROLE = msg({
	message: 'Unknown role',
	comment: 'Name shown for a role override whose role is not loaded.',
});
export const UNKNOWN_MEMBER = msg({
	message: 'Unknown member',
	comment: 'Name shown for a member override whose member is not loaded.',
});
export const MORE_ACTIONS_FOR = msg({
	message: 'More actions for {name}',
	comment: 'Accessible label of the menu button on a channel override.',
});
export const STATE_ALLOW = msg({
	message: 'Allow',
	comment: 'Value in the unsaved changes summary, as in "Send messages set to Allow for Moderators".',
});
export const STATE_DENY = msg({
	message: 'Deny',
	comment: 'Value in the unsaved changes summary, as in "Send messages set to Deny for Moderators".',
});
export const STATE_DEFAULT = msg({
	message: 'Default',
	comment: 'Value in the unsaved changes summary, as in "Send messages set to Default for Moderators".',
});
export const SAVE_WOULD_REMOVE_OWN = msg({
	message: 'Not saved. These changes would remove permissions you have in this channel.',
	comment: 'Error toast when saving channel overrides would take a permission away from the editor.',
});
export const BULK_NOTHING_LOSS = msg({
	message: 'Nothing was changed. Changing these would remove them from you.',
	comment: 'Notice after setting many permissions at once when every one was skipped because the editor would lose it.',
});
export const BULK_NOTHING_MISSING = msg({
	message: "Nothing was changed. You don't have these permissions in this channel.",
	comment: 'Notice after setting many permissions at once when every one was skipped because the editor lacks it.',
});
export const BULK_NOTHING_BOTH = msg({
	message:
		"Nothing was changed. {loss}\u00A0of the shown permissions would be removed from you, and you don't have the other\u00A0{missing} in this channel.",
	comment: 'Notice after setting many permissions at once when every one was skipped for both reasons.',
});
export const BULK_SKIPPED_BOTH = msg({
	message:
		"{total} permissions weren't changed. {loss}\u00A0of them would be removed from you, and you don't have the other\u00A0{missing} in this channel.",
	comment:
		'Notice after setting many permissions at once when some were skipped for both reasons. {total} is loss plus missing.',
});
export const BULK_SKIPPED_MISSING = msg({
	message:
		"{count, plural, one {# permission wasn't changed} other {# permissions weren't changed}}. You don't have {count, plural, one {it} other {them}} in this channel.",
	comment: 'Notice after setting many permissions at once when some were skipped because the editor lacks them.',
});
export const SHOW_ALL = msg({
	message: 'Show all',
	comment: 'Button that switches the permission filter back to All.',
});
export const REMOVE_NEEDS_PERMISSIONS = msg({
	message: "Removing this override would give permissions you don't have in this channel.",
	comment: 'Reason the Remove override action is turned off because the override denies permissions the editor lacks.',
});
export const SYNC_NEEDS_PERMISSIONS = msg({
	message: "Syncing would give permissions you don't have in this channel.",
	comment: 'Reason Sync now is not offered because the category overrides grant permissions the editor lacks.',
});
export const SAVE_NEEDS_PERMISSIONS = msg({
	message: "Not saved. These changes would give permissions you don't have in this channel.",
	comment: 'Error toast when saving channel overrides would grant a permission the editor lacks.',
});
export const REMOVE_WOULD_REMOVE_OWN = msg({
	message: 'Removing this override would remove permissions from you.',
	comment: 'Reason the Remove override action is turned off.',
});
export const SYNC_WOULD_REMOVE_OWN = msg({
	message: 'Syncing would remove permissions from you.',
	comment: 'Line in the not-synced notice when syncing with the category would remove permissions from the editor.',
});
