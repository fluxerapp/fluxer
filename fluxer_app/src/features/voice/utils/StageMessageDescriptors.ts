// SPDX-License-Identifier: AGPL-3.0-or-later

import {msg} from '@lingui/core/macro';

export const STAGE_LISTENING_COUNT_DESCRIPTOR = msg({
	message: '{count, plural, one {# listening} other {# listening}}',
	comment:
		'Number of people listening in the audience of a stage channel. Shown in the channel list and the stage header. Large counts are rounded by the server, so the number can be a round figure like 1,200.',
});
export const STAGE_AUDIENCE_HEADING_DESCRIPTOR = msg({
	message: 'Audience',
	comment: 'Heading above the list of people listening in a stage channel.',
});
export const STAGE_REQUEST_COUNT_DESCRIPTOR = msg({
	message: '{count, plural, one {# request to speak} other {# requests to speak}}',
	comment: 'Number of audience members in a stage channel who asked to speak. Shown to stage moderators.',
});
export const STAGE_NOT_STARTED_DESCRIPTOR = msg({
	message: "This stage hasn't started yet",
	comment: 'Shown in a stage channel when no stage is live. A stage is a live event where a few speakers talk.',
});
export const STAGE_ENDED_DESCRIPTOR = msg({
	message: 'The stage has ended',
	comment: 'Shown in a stage channel for a few minutes after the live stage ended.',
});
export const STAGE_NOT_STARTED_MODERATOR_HINT_DESCRIPTOR = msg({
	message:
		'Join the stage, then start it when you are ready. Anyone who joins before then can already hear the speakers.',
	comment:
		'Helper text for stage moderators on the join view of a stage channel that is not live yet. The Start stage button shows once they join.',
});
export const STAGE_NOT_ENCRYPTED_DESCRIPTOR = msg({
	message: 'Stages are not end-to-end encrypted',
	comment: 'Information line in a stage channel. End-to-end encryption is turned off for stage channels.',
});
export const JOIN_STAGE_DESCRIPTOR = msg({
	message: 'Join stage',
	comment: 'Button that joins a stage channel as a listener.',
});
export const START_STAGE_DESCRIPTOR = msg({
	message: 'Start stage',
	comment: 'Button for stage moderators that starts a live stage in a stage channel.',
});
export const END_STAGE_DESCRIPTOR = msg({
	message: 'End stage',
	comment: 'Button for stage moderators that ends the live stage for everyone.',
});
export const END_STAGE_CONFIRM_TITLE_DESCRIPTOR = msg({
	message: 'End the stage for everyone?',
	comment: 'Title of the confirmation dialog before a moderator ends a live stage.',
});
export const END_STAGE_CONFIRM_BODY_DESCRIPTOR = msg({
	message: 'Everyone in the stage is disconnected, and the topic is cleared.',
	comment: 'Body of the confirmation dialog before a moderator ends a live stage for everyone.',
});
export const EDIT_TOPIC_DESCRIPTOR = msg({
	message: 'Edit topic',
	comment: 'Button for stage moderators that changes the topic of the live stage.',
});
export const STAGE_TOPIC_LABEL_DESCRIPTOR = msg({
	message: 'Topic',
	comment: 'Label of the topic field in the start stage and edit topic dialogs.',
});
export const STAGE_TOPIC_PLACEHOLDER_DESCRIPTOR = msg({
	message: 'What is this stage about?',
	comment: 'Placeholder of the topic field in the start stage dialog.',
});
export const STAGE_TOPIC_REQUIRED_DESCRIPTOR = msg({
	message: 'Add a topic for the stage.',
	comment: 'Error under the stage topic field when the topic is empty or only spaces.',
});
export const STAGE_TOPIC_TOO_LONG_DESCRIPTOR = msg({
	message: 'Keep the topic to {max} characters or fewer.',
	comment:
		'Error under the stage topic field when the topic is too long. {max} is the largest number of characters allowed.',
});
export const NOTIFY_EVERYONE_DESCRIPTOR = msg({
	message: 'Notify everyone',
	comment: 'Switch in the start stage dialog that mentions everyone in the community when the stage starts.',
});
export const NOTIFY_EVERYONE_DESCRIPTION_DESCRIPTOR = msg({
	message: 'Posts a message that mentions everyone in this community.',
	comment: 'Helper text under the Notify everyone switch in the start stage dialog.',
});
export const SAVE_TOPIC_DESCRIPTOR = msg({
	message: 'Save topic',
	comment: 'Confirm button of the edit topic dialog for a live stage.',
});
export const REQUEST_TO_SPEAK_DESCRIPTOR = msg({
	message: 'Request to speak',
	comment: 'Button for audience members in a stage channel that asks the moderators to let them speak.',
});
export const CANCEL_REQUEST_DESCRIPTOR = msg({
	message: 'Cancel request',
	comment: 'Button for audience members in a stage channel that withdraws their request to speak.',
});
export const LEAVE_QUIETLY_DESCRIPTOR = msg({
	message: 'Leave quietly',
	comment: 'Button that leaves a stage channel without anyone being told.',
});
export const MOVE_TO_AUDIENCE_DESCRIPTOR = msg({
	message: 'Move to audience',
	comment:
		'Action that moves a stage speaker back to the audience. Speakers can use it on themselves and moderators on others.',
});
export const BECOME_A_SPEAKER_DESCRIPTOR = msg({
	message: 'Become a speaker',
	comment: 'Action for stage moderators in the audience that makes them a speaker straight away.',
});
export const INVITE_TO_SPEAK_DESCRIPTOR = msg({
	message: 'Invite to speak',
	comment: 'Action for stage moderators that invites an audience member to become a speaker.',
});
export const CANCEL_INVITE_DESCRIPTOR = msg({
	message: 'Cancel invite',
	comment: 'Action for stage moderators that takes back an open invite to speak, so the member stays in the audience.',
});
export const DISMISS_REQUEST_DESCRIPTOR = msg({
	message: 'Dismiss',
	comment: 'Action for stage moderators that turns down a request to speak.',
});
export const REMOVE_FROM_STAGE_DESCRIPTOR = msg({
	message: 'Remove from stage',
	comment: 'Action for stage moderators that disconnects someone from the stage channel.',
});
export const INVITED_TO_SPEAK_DESCRIPTOR = msg({
	message: "You're invited to speak",
	comment: 'Prompt shown to an audience member when a stage moderator invites them to speak.',
});
export const JOIN_AS_SPEAKER_DESCRIPTOR = msg({
	message: 'Join as speaker',
	comment: 'Button in the invite to speak prompt that accepts and makes the user a speaker.',
});
export const STAY_IN_AUDIENCE_DESCRIPTOR = msg({
	message: 'Stay in the audience',
	comment: 'Button in the invite to speak prompt that turns the invite down.',
});
export const HAND_RAISED_DESCRIPTOR = msg({
	message: 'Asked to speak',
	comment: 'Status shown next to an audience member in a stage channel who asked to speak.',
});
export const INVITED_STATUS_DESCRIPTOR = msg({
	message: 'Invited to speak',
	comment:
		'Status shown next to an audience member in a stage channel who was invited to speak and has not responded yet.',
});
export const YOU_ARE_LISTENING_DESCRIPTOR = msg({
	message: "You're in the audience",
	comment: 'Status line in the stage controls for someone who is listening.',
});
export const YOU_ASKED_TO_SPEAK_DESCRIPTOR = msg({
	message: 'You asked to speak. A moderator will see your request.',
	comment: 'Status line in the stage controls for someone who asked to speak.',
});
export const YOU_ARE_SPEAKER_DESCRIPTOR = msg({
	message: "You're a speaker",
	comment: 'Status line in the stage controls for someone who can talk.',
});
export const STAGE_VIDEO_LIMIT_DESCRIPTOR = msg({
	message: 'Video is off while more than {count} people are in this stage.',
	comment:
		'Information line for stage speakers. Speakers can share camera or screen only while the stage is below the participant limit for video.',
});
export const STAGE_LIVE_DESCRIPTOR = msg({
	message: 'Live',
	comment: 'Status text next to the topic of a stage channel while a stage is running.',
});
