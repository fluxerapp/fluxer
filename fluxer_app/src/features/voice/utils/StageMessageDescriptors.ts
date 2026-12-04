// SPDX-License-Identifier: AGPL-3.0-or-later

import {msg} from '@lingui/core/macro';

export const STAGE_AUDIENCE_COUNT_DESCRIPTOR = msg({
	message: '{count, plural, one {# in audience} other {# in audience}}',
	comment:
		'Number of people in the audience of a stage channel. Shown under the stage topic and in the channel list. In very large stages that you have not opened, the server rounds it, so it can be a round figure like 1,200.',
});
export const STAGE_AUDIENCE_HEADING_DESCRIPTOR = msg({
	message: 'Audience',
	comment: 'Heading above the list of people listening in a stage channel.',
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
	message: 'End the stage?',
	comment: 'Title of the confirmation dialog before a moderator ends a live stage.',
});
export const END_STAGE_CONFIRM_DISCONNECT_DESCRIPTOR = msg({
	message: 'Everyone in the stage is disconnected.',
	comment: 'Body of the confirmation dialog before a moderator ends a live stage, when ending it disconnects everyone.',
});
export const END_STAGE_CONFIRM_STAY_DESCRIPTOR = msg({
	message: 'Speakers move to the audience and nobody is disconnected.',
	comment:
		'Body of the confirmation dialog before a moderator ends a live stage, when the moderator cannot disconnect people.',
});
export const EDIT_TOPIC_DESCRIPTOR = msg({
	message: 'Edit topic',
	comment: 'Button for stage moderators that changes the topic of the live stage.',
});
export const STAGE_TOPIC_LABEL_DESCRIPTOR = msg({
	message: 'Stage topic',
	comment: 'Label of the topic field in the start stage and edit topic dialogs.',
});
export const STAGE_TOPIC_PLACEHOLDER_DESCRIPTOR = msg({
	message: 'What will you be talking about?',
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
	message: 'Notify @everyone',
	comment: 'Switch in the start stage dialog that mentions everyone in the community when the stage starts.',
});
export const NOTIFY_EVERYONE_DESCRIPTION_DESCRIPTOR = msg({
	message: 'Mentions everyone in this community.',
	comment: 'Helper text under the Notify everyone switch in the start stage dialog.',
});
export const SAVE_TOPIC_DESCRIPTOR = msg({
	message: 'Save',
	comment: 'Confirm button of the edit topic dialog for a live stage.',
});
export const MOVE_TO_AUDIENCE_DESCRIPTOR = msg({
	message: 'Move to audience',
	comment:
		'Menu item that moves a stage speaker back to the audience and turns off their camera and screen share. Moderators can use it on other speakers.',
});
export const INVITE_TO_SPEAK_DESCRIPTOR = msg({
	message: 'Invite to speak',
	comment:
		'Action for stage moderators that invites an audience member to become a speaker. The member has to accept before they are on stage.',
});
export const CANCEL_INVITE_DESCRIPTOR = msg({
	message: 'Cancel invite',
	comment: 'Action for stage moderators that takes back an open invite to speak, so the member stays in the audience.',
});
export const DISMISS_REQUEST_DESCRIPTOR = msg({
	message: 'Dismiss',
	comment: 'Button in the requests to speak panel for stage moderators that turns down a request to speak.',
});
export const INVITED_STATUS_DESCRIPTOR = msg({
	message: 'Invited to speak',
	comment:
		'Status in the voice panel and on the stage controls for someone who was invited to speak and has not responded yet.',
});
export const STAGE_NOT_STARTED_DESCRIPTOR = msg({
	message: "This stage hasn't started yet",
	comment:
		'Shown in a stage channel when no stage is live. A stage is a live event where a few speakers talk to an audience.',
});
export const STAGE_ENDED_DESCRIPTOR = msg({
	message: 'This stage has ended',
	comment: 'Shown in a stage channel for a few minutes after the live stage ended.',
});
export const JOIN_WITHOUT_STARTING_DESCRIPTOR = msg({
	message: 'Continue without starting',
	comment:
		'Secondary button for stage moderators on a stage that has not started. Joins the stage without making it live, for example for a sound check.',
});
export const STAGE_SPEAKERS_HEADING_DESCRIPTOR = msg({
	message: 'Speakers',
	comment: 'Heading above the people who can talk in a stage channel.',
});
export const NOBODY_SPEAKING_DESCRIPTOR = msg({
	message: 'Nobody is speaking right now.',
	comment: 'Shown in the speakers section of a live stage when nobody is on stage.',
});
export const NOBODY_LISTENING_DESCRIPTOR = msg({
	message: 'Nobody is listening yet.',
	comment: 'Shown in the audience section of a stage when nobody is listening.',
});
export const WAITING_TO_START_DESCRIPTOR = msg({
	message: 'Waiting for the stage to start.',
	comment: 'Shown in the speakers section to listeners who joined a stage that has not started yet.',
});
export const STAGE_ENDED_EMPTY_DESCRIPTOR = msg({
	message: 'This stage has ended.',
	comment:
		'Shown in the speakers section to people still in a stage channel for a few minutes after the live stage ended.',
});
export const ONE_SPEAKING_DESCRIPTOR = msg({
	message: '{name} is speaking',
	comment: 'Shown before joining a live stage when one person is on stage. The placeholder is their display name.',
});
export const TWO_SPEAKING_DESCRIPTOR = msg({
	message: '{first} and {second} are speaking',
	comment: 'Shown before joining a live stage when two people are on stage. The placeholders are their display names.',
});
export const MANY_SPEAKING_DESCRIPTOR = msg({
	message: '{first}, {second} and {count, plural, one {# other} other {# others}} are speaking',
	comment:
		'Shown before joining a live stage when three or more people are on stage. The placeholders are the first two display names and how many more speakers there are.',
});
export const SPEAK_ON_STAGE_DESCRIPTOR = msg({
	message: 'Speak on stage',
	comment: 'Button for a stage moderator in the audience that puts them on stage right away.',
});
export const ACCEPT_INVITE_DESCRIPTOR = msg({
	message: 'Accept',
	context: 'stage-speaker-invite',
	comment:
		'Button on the bar at the top of the app for a stage listener who was invited to speak by a moderator. Puts them on stage with their microphone still off. Next to it is a button that declines the invite.',
});
export const DECLINE_INVITE_DESCRIPTOR = msg({
	message: 'Decline',
	comment: 'Button for a stage listener who was invited to speak. Keeps them in the audience.',
});
export const MUTE_STAGE_DESCRIPTOR = msg({
	message: 'Mute stage',
	comment: 'Button for a stage listener that silences the stage for them only.',
});
export const UNMUTE_STAGE_DESCRIPTOR = msg({
	message: 'Unmute stage',
	comment: 'Button for a stage listener that turns the stage sound back on for them.',
});
export const STAGE_MORE_OPTIONS_DESCRIPTOR = msg({
	message: 'More stage options',
	comment: 'Accessible label of the menu button in the stage header with Edit topic and End stage.',
});
export const ROLE_LISTENING_DESCRIPTOR = msg({
	message: 'Listening',
	comment: 'Status in the voice panel while you are in the audience of a stage.',
});
export const ROLE_HAND_RAISED_DESCRIPTOR = msg({
	message: 'Hand raised',
	comment: 'Status in the voice panel while you are asking to speak in a stage.',
});
export const ROLE_SPEAKER_DESCRIPTOR = msg({
	message: 'Speaker',
	comment: 'Status in the voice panel while you are on stage and can talk.',
});
export const REQUESTS_TO_SPEAK_DESCRIPTOR = msg({
	message: 'Requests to speak',
	comment:
		'Heading of the list of stage listeners who asked to speak. Also the label of the button that opens it. Shown to stage moderators.',
});
export const NO_REQUESTS_DESCRIPTOR = msg({
	message: 'No requests',
	comment: 'Title of the empty requests to speak panel that stage moderators see when nobody is asking to speak.',
});
export const NO_REQUESTS_DESCRIPTION_DESCRIPTOR = msg({
	message: 'Requests to speak will show up here.',
	comment: 'Line under No requests in the empty requests to speak panel for stage moderators.',
});
export const ALLOW_REQUESTS_DESCRIPTOR = msg({
	message: 'Allow requests from @everyone',
	comment:
		'Switch at the top of the requests to speak panel for stage moderators. When on, everyone in the community can raise their hand in this stage. @everyone is the name of the role that every member has.',
});
export const SHOW_REQUESTS_DESCRIPTOR = msg({
	message: 'Show requests',
	comment: 'Tooltip of the stage header button that opens the requests to speak panel for stage moderators.',
});
export const HIDE_REQUESTS_DESCRIPTOR = msg({
	message: 'Hide requests',
	comment: 'Tooltip of the stage header button that closes the requests to speak panel for stage moderators.',
});
export const INVITE_SENT_DESCRIPTOR = msg({
	message: 'Invite sent',
	comment:
		'Disabled button in the requests to speak panel after a moderator invited someone to speak, until that person accepts or declines.',
});
export const REQUEST_TO_SPEAK_DESCRIPTOR = msg({
	message: 'Request to speak',
	comment: 'Tooltip of the hand button for a stage listener. Asks the moderators to let them speak.',
});
export const CANCEL_REQUEST_DESCRIPTOR = msg({
	message: 'Cancel request',
	comment: 'Tooltip of the hand button for a stage listener whose hand is raised. Takes back their request to speak.',
});
export const RAISE_HAND_DISABLED_DESCRIPTOR = msg({
	message: 'Raising your hand is turned off',
	comment:
		'Tooltip of the disabled hand button for a stage listener when the moderators do not allow requests to speak.',
});
export const LEAVE_THE_STAGE_DESCRIPTOR = msg({
	message: 'Leave the stage',
	comment:
		'Button for a stage speaker that moves them back to the audience and turns off their camera and screen share. They stay connected and keep listening.',
});
export const END_STAGE_FOR_EVERYONE_DESCRIPTOR = msg({
	message: 'End stage for everyone',
	comment: 'Menu item on the disconnect button for stage moderators. Ends the live stage for everyone in it.',
});
export const END_STAGE_TOO_TITLE_DESCRIPTOR = msg({
	message: 'Do you want to also end the stage?',
	comment:
		'Title of the dialog when the last stage moderator on stage disconnects from a live stage. The moderator can leave and keep the stage live, or leave and end it.',
});
export const END_STAGE_TOO_BODY_DESCRIPTOR = msg({
	message: "You're the last moderator on stage.",
	comment: 'Body of the dialog when the last stage moderator on stage disconnects from a live stage.',
});
export const JUST_DISCONNECT_DESCRIPTOR = msg({
	message: 'No, just disconnect',
	comment: 'Button in the dialog when the last stage moderator disconnects. Disconnects and keeps the stage live.',
});
export const DISCONNECT_AND_END_DESCRIPTOR = msg({
	message: 'Disconnect and end',
	comment:
		'Button in the dialog when the last stage moderator disconnects. Disconnects and ends the stage for everyone.',
});
export const INVITED_NOTICE_DESCRIPTOR = msg({
	message: 'You have been invited to speak.',
	comment:
		'Bar at the top of the app when a stage moderator invited you to speak. Next to it are Accept and Decline buttons.',
});
export const AUDIENCE_INVITED_LABEL_DESCRIPTOR = msg({
	message: '{name}, invited to speak',
	comment:
		'Accessible label of a person in the stage audience who was invited to speak and has not answered. The placeholder is the display name.',
});
export const MODERATORS_ONLY_LINE_DESCRIPTOR = msg({
	message: 'Only stage moderators can see this.',
	comment:
		'Line under the "requested to speak" message in the stage chat. That message is shown only to stage moderators and only on their device.',
});
export const DISMISS_MESSAGE_DESCRIPTOR = msg({
	message: 'Dismiss message',
	comment: 'Button that hides the "requested to speak" message in the stage chat for a stage moderator.',
});
export const COLLAPSE_SECTION_DESCRIPTOR = msg({
	message: 'Collapse {section}',
	comment:
		'Accessible label of the stage section heading button while the section is open. The placeholder is the section name, Speakers or Audience.',
});
export const EXPAND_SECTION_DESCRIPTOR = msg({
	message: 'Expand {section}',
	comment:
		'Accessible label of the stage section heading button while the section is collapsed. The placeholder is the section name, Speakers or Audience.',
});
export const INVITED_NOTIFICATION_DESCRIPTOR = msg({
	message: 'You have been invited to speak in {channel} about {topic}.',
	comment:
		'Desktop notification when a stage moderator invites you to speak. {channel} is the stage channel name and {topic} the stage topic.',
});
export const INVITED_NOTIFICATION_NO_TOPIC_DESCRIPTOR = msg({
	message: 'You have been invited to speak in {channel}.',
	comment:
		'Desktop notification when a stage moderator invites you to speak in a stage that has not started yet. {channel} is the stage channel name.',
});
export const MOVED_TO_AUDIENCE_TOAST_DESCRIPTOR = msg({
	message: 'A moderator moved you to the audience.',
	comment: 'Toast shown when a stage moderator moves you off the stage.',
});
export const STAGE_SPEAKING_COUNT_DESCRIPTOR = msg({
	message: '{count, plural, one {# speaking} other {# speaking}}',
	comment: 'Number of people on stage in a live stage channel. Shown under the stage topic.',
});
export const START_STAGE_DESCRIPTION_DESCRIPTOR = msg({
	message: 'Pick a topic and go live.',
	comment: 'Line under the Start stage option that stage moderators see on a stage that has not started.',
});
export const JOIN_WITHOUT_STARTING_DESCRIPTION_DESCRIPTOR = msg({
	message: "For mic checks. Start when you're ready.",
	comment: 'Line under the Join without starting option that stage moderators see on a stage that has not started.',
});
export const JOIN_AND_WAIT_DESCRIPTOR = msg({
	message: 'You can join now and wait.',
	comment: 'Shown to listeners on a stage that has not started yet, above the Join stage button.',
});
export const STAGE_CHAT_DESCRIPTOR = msg({
	message: 'Chat',
	comment: 'Button in the stage header that shows or hides the text chat of the stage channel.',
});
export const STAGE_POP_OUT_DESCRIPTOR = msg({
	message: 'Pop out',
	comment:
		'Button next to the stage controls, or stage menu item at narrow widths, that opens the stage in a separate window.',
});
export const STAGE_FULL_SCREEN_DESCRIPTOR = msg({
	message: 'Full screen',
	comment:
		'Button next to the stage controls, or stage menu item at narrow widths, that shows the stage in full screen.',
});
export const STAGE_EXIT_FULL_SCREEN_DESCRIPTOR = msg({
	message: 'Exit full screen',
	comment: 'Button next to the stage controls that leaves full screen.',
});
export const STAGE_TOPIC_COUNTER_DESCRIPTOR = msg({
	message: '{count}/{max}',
	comment: 'Character counter next to the stage topic field. {count} is the current length and {max} the limit.',
});

export const SPEAKER_TILE_LABEL_DESCRIPTOR = msg({
	message: '{name}, speaker',
	comment: 'Accessible label of a speaker tile in a stage. The placeholder is the display name.',
});
export const SPEAKER_TILE_MUTED_LABEL_DESCRIPTOR = msg({
	message: '{name}, speaker, muted',
	comment: 'Accessible label of a muted speaker tile in a stage. The placeholder is the display name.',
});
export const AUDIENCE_HAND_LABEL_DESCRIPTOR = msg({
	message: '{name}, hand raised',
	comment:
		'Accessible label of a person in the stage audience who asked to speak. The placeholder is the display name.',
});
export const STAGE_MODERATOR_DESCRIPTOR = msg({
	message: 'Stage moderator',
	comment: 'Tooltip on the badge that marks a stage moderator on a speaker tile.',
});
export const STAGE_LIVE_NOW_DESCRIPTOR = msg({
	message: 'Live now',
	comment:
		'Label with a green dot at the top of the card that appears above the channel list while a stage in this community is live.',
});
export const STAGE_LISTEN_IN_DESCRIPTOR = msg({
	message: 'Listen in',
	comment: 'Button on the live stage card above the channel list. Joins the stage as a listener.',
});
export const STAGE_LIVE_CARD_DISMISS_DESCRIPTOR = msg({
	message: 'Hide this stage',
	comment:
		'Accessible label for the X button on the live stage card above the channel list. The card comes back for the next stage.',
});
export const STAGE_SPEAKER_AND_OTHERS_DESCRIPTOR = msg({
	message: '{name} and {count, plural, one {# other} other {# others}}',
	comment:
		'Says who is speaking on the live stage card above the channel list. The placeholder is the first speaker, the count is how many more people are speaking.',
});
export const STAGE_CURRENTLY_SPEAKING_DESCRIPTOR = msg({
	message: '{name} is currently speaking.',
	comment: 'Shown under the channel name before joining a live stage when one person is on stage.',
});
export const STAGE_PEOPLE_SPEAKING_DESCRIPTOR = msg({
	message: '{count, plural, one {# person is speaking.} other {# people are speaking.}}',
	comment: 'Shown under the channel name before joining a live stage when two or more people are on stage.',
});
export const STAGE_INVITE_DESCRIPTOR = msg({
	message: 'Invite',
	context: 'stage-prejoin-invite',
	comment: 'Button in the bottom left corner of a stage. Opens the invite modal for this stage.',
});
