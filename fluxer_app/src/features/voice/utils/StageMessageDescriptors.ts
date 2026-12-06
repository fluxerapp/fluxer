// SPDX-License-Identifier: AGPL-3.0-or-later

import {msg} from '@lingui/core/macro';

export const STAGE_AUDIENCE_COUNT_DESCRIPTOR = msg({
	message: '{count, plural, =0 {Nobody is listening yet} one {# listening} other {# listening}}',
	comment:
		'Number of people listening in a stage channel. Shown under the stage topic, on the stage card at the top of the channel list and in the channel list. In very large stages that you have not opened, the server rounds it, so it can be a round figure like 1,200.',
});
export const STAGE_AUDIENCE_HEADING_DESCRIPTOR = msg({
	message: 'Listening',
	comment: 'Heading above the people listening in a stage channel. The number of listeners follows it.',
});
export const JOIN_STAGE_DESCRIPTOR = msg({
	message: 'Join',
	comment: 'Button that joins a stage channel as a listener. Its accessible name also names the channel.',
});
export const JOIN_STAGE_CHANNEL_LABEL_DESCRIPTOR = msg({
	message: 'Join {channel}',
	comment:
		'Accessible name of the Join button of a stage channel, read by screen readers. {channel} is the stage channel name.',
});
export const START_STAGE_DESCRIPTOR = msg({
	message: 'Go live',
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
	message: 'Everyone on stage goes back to listening and nobody is disconnected.',
	comment:
		'Body of the confirmation dialog before a moderator ends a live stage, when the moderator cannot disconnect people.',
});
export const EDIT_TOPIC_DESCRIPTOR = msg({
	message: 'Change the topic',
	comment:
		'Button for stage moderators that changes the topic of the live stage. Also the title of the dialog it opens.',
});
export const STAGE_TOPIC_LABEL_DESCRIPTOR = msg({
	message: 'Topic',
	comment: 'Label of the topic field in the start stage and edit topic dialogs.',
});
export const STAGE_TOPIC_PLACEHOLDER_DESCRIPTOR = msg({
	message: 'Ask me anything about the next update',
	comment:
		'Placeholder of the topic field in the start stage dialog. An example of a stage topic, written the way a moderator would name the talk.',
});
export const START_STAGE_TITLE_DESCRIPTOR = msg({
	message: 'Ready to go live?',
	comment:
		'Title of the dialog a stage moderator fills in to go live, shown under the illustration, above the topic field.',
});
export const START_STAGE_SUBTITLE_DESCRIPTOR = msg({
	message: 'People see the topic in the channel list and on the stage.',
	comment: 'Text under the title of the start stage dialog. Explains where the stage topic shows up.',
});
export const STAGE_TOPIC_REQUIRED_DESCRIPTOR = msg({
	message: 'The topic cannot be empty.',
	comment: 'Error under the stage topic field when the topic is empty or only spaces.',
});
export const STAGE_TOPIC_TOO_LONG_DESCRIPTOR = msg({
	message: 'Keep the topic to {max} characters or fewer.',
	comment:
		'Error under the stage topic field when the topic is too long. {max} is the largest number of characters allowed.',
});
export const NOTIFY_EVERYONE_DESCRIPTOR = msg({
	message: 'Mention everyone in this community',
	comment:
		'Checkbox in the go live dialog. When on, everyone in the community gets a mention when the stage goes live.',
});
export const NOTIFY_EVERYONE_DESCRIPTION_DESCRIPTOR = msg({
	message: 'They get a notification when you go live.',
	comment: 'Helper text under the Mention everyone in this community checkbox in the go live dialog.',
});
export const SAVE_TOPIC_DESCRIPTOR = msg({
	message: 'Save',
	comment: 'Confirm button of the edit topic dialog for a live stage.',
});
export const MOVE_TO_AUDIENCE_DESCRIPTOR = msg({
	message: 'Move to listeners',
	comment:
		'Menu item that takes someone off the stage so they listen again, and turns off their camera and screen share. Moderators can use it on anyone on stage.',
});
export const INVITE_TO_SPEAK_DESCRIPTOR = msg({
	message: 'Ask to go on stage',
	comment:
		'Action for stage moderators that asks a listener to come on stage. The listener has to say yes before they are on stage.',
});
export const CANCEL_INVITE_DESCRIPTOR = msg({
	message: 'Cancel invite',
	comment: 'Action for stage moderators that takes back an open ask to go on stage, so the person keeps listening.',
});
export const DISMISS_REQUEST_DESCRIPTOR = msg({
	message: 'Dismiss',
	comment: 'Button in the requests to speak panel for stage moderators that turns down a request to speak.',
});
export const STAGE_NOT_STARTED_DESCRIPTOR = msg({
	message: "This stage hasn't started yet",
	comment:
		'Shown in a stage channel when no stage is live. A stage is a live event where a few speakers talk to an audience.',
});
export const STAGE_ENDED_DESCRIPTOR = msg({
	message: 'This stage has ended',
	comment:
		'Shown for a few minutes after a live stage ended: on the stage screen, as the status line of the card at the top of the channel list, and under the stage channel in the channel list.',
});
export const JOIN_WITHOUT_STARTING_DESCRIPTOR = msg({
	message: 'Mic check first',
	comment:
		'Secondary button for stage moderators on a stage that has not started. Joins the stage without making it live, for example for a sound check.',
});
export const STAGE_SPEAKERS_HEADING_DESCRIPTOR = msg({
	message: 'On stage',
	comment: 'Heading above the people who can talk in a stage channel. The number of people on stage follows it.',
});
export const NOBODY_SPEAKING_DESCRIPTOR = msg({
	message: 'Nobody is on stage.',
	comment:
		'Shown under the On stage heading and on the stage screen before joining, when a live stage has nobody on stage.',
});
export const STAGE_NOBODY_SPEAKING_LINE_DESCRIPTOR = msg({
	message: 'Nobody is on stage',
	comment:
		'Short line under a stage channel in the channel list and on the stage card at the top of the channel list, when nobody is on stage. Also shown once the stage has ended.',
});
export const NOBODY_LISTENING_DESCRIPTOR = msg({
	message: 'Nobody is listening yet',
	comment:
		'Shown under the Listening heading of a stage when nobody is listening. Same words as the zero count on the stage card.',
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
export const SPEAK_ON_STAGE_DESCRIPTOR = msg({
	message: 'Go on stage',
	context: 'stage-moderator-self',
	comment:
		'Button for a stage moderator in the audience that puts them on stage right away. Same words as the button a listener gets when a moderator asks them on stage.',
});
export const ACCEPT_INVITE_DESCRIPTOR = msg({
	message: 'Go on stage',
	context: 'stage-speaker-invite',
	comment:
		'Button for a stage listener whom a moderator asked to come on stage. Shown in the invite dialog, in the strip at the top of the stage, in the stage call controls and as the tooltip of the voice panel button. Puts them on stage with their microphone still off. Keep listening says no.',
});
export const DECLINE_INVITE_DESCRIPTOR = msg({
	message: 'Keep listening',
	comment:
		'Button for a stage listener whom a moderator asked to come on stage, next to Go on stage. Says no and keeps them listening.',
});
export const INVITED_DIALOG_BODY_DESCRIPTOR = msg({
	message: 'Everyone in {channel} will be able to hear you.',
	comment:
		'Text under the title of the invite dialog when a stage moderator asks you to come on stage. {channel} is the stage channel name.',
});
export const MUTE_STAGE_MUSIC_DESCRIPTOR = msg({
	message: 'Turn off music',
	comment:
		'Button and tooltip in the stage call controls and the voice panel that turns off the background music of a stage. The music plays while you wait for the stage to start. Only affects the person who clicks it, until they leave the stage.',
});
export const UNMUTE_STAGE_MUSIC_DESCRIPTOR = msg({
	message: 'Turn on music',
	comment:
		'Button and tooltip in the stage call controls and the voice panel that turns the background music of a stage back on. Only affects the person who clicks it, until they leave the stage.',
});
export const STAGE_MUSIC_LIVE_DESCRIPTOR = msg({
	message: 'Music is off while the stage is live',
	comment:
		'Tooltip of the stage music button while the stage is live. The music only plays while people wait for the stage to start, so the button does nothing until the stage ends.',
});
export const STAGE_MUSIC_DEAFENED_DESCRIPTOR = msg({
	message: 'Music is off while you are deafened',
	comment:
		'Tooltip of the stage music button while you are deafened. The button does nothing then, and the music comes back as before when you undeafen.',
});
export const STAGE_MUSIC_MIC_ON_DESCRIPTOR = msg({
	message: 'Music is off while your mic is on',
	comment:
		'Tooltip of the stage music button while you are on stage with your microphone on, so the other people do not hear the music through your microphone.',
});
export const STAGE_MUSIC_STREAMER_DESCRIPTOR = msg({
	message: 'Music is off in streamer mode',
	comment: 'Tooltip of the stage music button while streamer mode turns off sounds.',
});
export const STAGE_MORE_OPTIONS_DESCRIPTOR = msg({
	message: 'More stage options',
	comment: 'Accessible label of the menu button in the stage header with Edit topic and End stage.',
});
export const REQUESTS_TO_SPEAK_DESCRIPTOR = msg({
	message: 'Raised hands',
	comment:
		'Heading of the panel that lists stage listeners who raised their hand, followed by how many there are. Also the label of the button that opens it. Shown to stage moderators.',
});
export const NO_REQUESTS_DESCRIPTOR = msg({
	message: 'No requests yet',
	comment: 'Title of the empty speaker requests panel that stage moderators see when no hand is raised.',
});
export const NO_REQUESTS_DESCRIPTION_DESCRIPTOR = msg({
	message: 'When a listener raises a hand, they show up here.',
	comment: 'Line under No requests yet in the empty speaker requests panel for stage moderators.',
});
export const ALLOW_REQUESTS_DESCRIPTOR = msg({
	message: 'Let anyone raise a hand',
	comment:
		'Switch at the top of the speaker requests panel for stage moderators. When on, everyone in the community can raise their hand in this stage.',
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
		'Disabled button in the raised hands panel after a moderator asked someone to come on stage, until that person says yes or no.',
});
export const REQUEST_TO_SPEAK_DESCRIPTOR = msg({
	message: 'Raise hand',
	comment: 'Tooltip of the hand button for a stage listener. Asks the moderators to let them speak.',
});
export const CANCEL_REQUEST_DESCRIPTOR = msg({
	message: 'Lower hand',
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
	comment:
		'Menu item for stage moderators, in the menu on the disconnect button and in the stage options menu. Ends the live stage for everyone in it.',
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
	message: 'A moderator wants you on stage',
	comment:
		'Title of the invite dialog and message of the strip at the top of the stage when a stage moderator asks you to come on stage. Shown at the same time as the invite dialog. Both have the Go on stage and Keep listening buttons.',
});
export const AUDIENCE_INVITED_LABEL_DESCRIPTOR = msg({
	message: '{name}, asked to go on stage',
	comment:
		'Accessible label of a listener in a stage whom a moderator asked to come on stage and who has not answered. The placeholder is the display name.',
});
export const MODERATORS_ONLY_LINE_DESCRIPTOR = msg({
	message: 'Only stage moderators can see this.',
	comment:
		'Line under the "raised a hand" message in the stage chat. That message is shown only to stage moderators and only on their device.',
});
export const DISMISS_MESSAGE_DESCRIPTOR = msg({
	message: 'Dismiss message',
	comment: 'Button that hides the "raised a hand" message in the stage chat for a stage moderator.',
});
export const COLLAPSE_SECTION_DESCRIPTOR = msg({
	message: 'Collapse {section}',
	comment:
		'Accessible label of the stage section heading button while the section is open. The placeholder is the section name, On stage or Listening.',
});
export const EXPAND_SECTION_DESCRIPTOR = msg({
	message: 'Expand {section}',
	comment:
		'Accessible label of the stage section heading button while the section is collapsed. The placeholder is the section name, On stage or Listening.',
});
export const INVITED_NOTIFICATION_DESCRIPTOR = msg({
	message: 'A moderator wants you on stage in {channel} to talk about {topic}.',
	comment:
		'Desktop notification when a stage moderator asks you to come on stage. {channel} is the stage channel name and {topic} the stage topic.',
});
export const INVITED_NOTIFICATION_NO_TOPIC_DESCRIPTOR = msg({
	message: 'A moderator wants you on stage in {channel}.',
	comment:
		'Desktop notification when a stage moderator asks you to come on stage in a stage that has not started yet. {channel} is the stage channel name.',
});
export const MOVED_TO_AUDIENCE_TOAST_DESCRIPTOR = msg({
	message: 'A moderator moved you back to listening.',
	comment: 'Toast shown when a stage moderator moves you off the stage.',
});
export const STAGE_SPEAKING_COUNT_DESCRIPTOR = msg({
	message: '{count, plural, one {# on stage} other {# on stage}}',
	comment:
		'Number of people on stage in a live stage channel, muted or not. Shown under the stage topic and in the community tooltip.',
});
export const START_STAGE_DESCRIPTION_DESCRIPTOR = msg({
	message: 'Everyone can listen once it is live.',
	comment: 'Line under the Go live option that stage moderators see on a stage that has not started.',
});
export const JOIN_WITHOUT_STARTING_DESCRIPTION_DESCRIPTOR = msg({
	message: 'Join without going live.',
	comment: 'Line under the Join without starting option that stage moderators see on a stage that has not started.',
});
export const JOIN_AND_WAIT_DESCRIPTOR = msg({
	message: 'You can join now and wait.',
	comment: 'Shown to listeners on a stage that has not started yet, above the Join button.',
});
export const STAGE_CHAT_DESCRIPTOR = msg({
	message: 'Chat',
	comment: 'Button in the stage header that shows or hides the text chat of the stage channel.',
});
export const STAGE_TOPIC_COUNTER_DESCRIPTOR = msg({
	message: '{count}/{max}',
	comment: 'Character counter next to the stage topic field. {count} is the current length and {max} the limit.',
});

export const SPEAKER_TILE_LABEL_DESCRIPTOR = msg({
	message: '{name}, on stage',
	comment: 'Accessible label of the tile of someone on stage. The placeholder is the display name.',
});
export const SPEAKER_TILE_MUTED_LABEL_DESCRIPTOR = msg({
	message: '{name}, on stage, muted',
	comment: 'Accessible label of the tile of someone on stage whose mic is off. The placeholder is the display name.',
});
export const AUDIENCE_HAND_LABEL_DESCRIPTOR = msg({
	message: '{name}, hand raised',
	comment: 'Accessible label of a listener in a stage who raised a hand. The placeholder is the display name.',
});
export const STAGE_MODERATOR_DESCRIPTOR = msg({
	message: 'Stage moderator',
	comment: 'Tooltip on the badge that marks a stage moderator on a speaker tile.',
});
export const STAGE_LIVE_NOW_DESCRIPTOR = msg({
	message: 'This stage is live',
	comment:
		'Status of the card at the top of the channel list while a stage in this community is live. Read by screen readers. On screen a green dot next to the topic shows it.',
});
export const STAGE_LIVE_CARD_OPEN_STAGE_DESCRIPTOR = msg({
	message: 'Open stage',
	comment:
		'Button on the stage card at the top of the channel list. Shown instead of Join while you are in that stage or cannot connect to it, and you are looking at another channel.',
});
export const STAGE_LIVE_CARD_VIEWING_DESCRIPTOR = msg({
	message: 'Viewing this stage',
	comment:
		'Button on the stage card at the top of the channel list, shown as unavailable while the stage screen is open, you are not connected to it and there is nothing to do.',
});
export const STAGE_LIVE_CARD_LISTENING_DESCRIPTOR = msg({
	message: 'You are listening',
	comment:
		'Button on the stage card at the top of the channel list, shown as unavailable while you are connected to the stage as a listener, its screen is open and there is nothing to do.',
});
export const STAGE_LIVE_CARD_ON_STAGE_DESCRIPTOR = msg({
	message: 'You are on stage',
	comment:
		'Button on the stage card at the top of the channel list, shown as unavailable while you are on stage, its screen is open and there is nothing to do.',
});
export const STAGE_MUSIC_MENU_DESCRIPTOR = msg({
	message: 'Background music',
	comment:
		'Checkbox in the stage options menu that turns the quiet background music of a stage channel on or off for you.',
});
export const STAGE_LIVE_CARD_SHOW_AGAIN_DESCRIPTOR = msg({
	message: 'Show again',
	comment:
		'Button on the stage card at the top of the channel list right after you hid it. Brings the card back. The card closes on your next click elsewhere.',
});
export const STAGE_LIVE_CARD_ENDED_AT_DESCRIPTOR = msg({
	message: 'Ended at {time}',
	comment:
		'On the stage card at the top of the channel list after the stage ended, in place of the audience count. {time} is the time of day the stage ended, for example 14:05.',
});
export const STAGE_LIVE_CARD_DISMISS_DESCRIPTOR = msg({
	message: 'Hide this stage',
	comment:
		'Label of the X button on the stage card at the top of the channel list, and of the full width button on that card after the stage ended. Hides the card. It comes back for the next stage.',
});
export const STAGE_LIVE_CARD_HIDDEN_DESCRIPTOR = msg({
	message: 'Hidden from the list',
	comment:
		'Status of the stage card at the top of the channel list right after you hid it, read by screen readers. The card shows a Show again button and closes on your next click elsewhere.',
});
export const STAGE_LIVE_CARD_NO_TOPIC_DESCRIPTOR = msg({
	message: 'No topic yet',
	comment:
		'Title line of the stage card at the top of the channel list while you wait in a stage that has not started, in place of the stage topic.',
});
export const STAGE_LIVE_CARD_JOINING_DESCRIPTOR = msg({
	message: 'Joining…',
	comment: 'Button on the stage card at the top of the channel list while you are being connected to the stage.',
});
export const STAGE_SPEAKER_AND_OTHERS_DESCRIPTOR = msg({
	message: '{name} and {count, plural, one {# other} other {# others}}',
	comment:
		'Says who is speaking on a live stage, on the live stage card and under the stage in the channel list. The placeholder is the first speaker, the count is how many more people are speaking.',
});
export const STAGE_TWO_SPEAKERS_DESCRIPTOR = msg({
	message: '{first} and {second}',
	comment:
		'Says who is speaking on a live stage when exactly two people are speaking, on the live stage card and under the stage in the channel list. Both placeholders are display names.',
});
export const STAGE_CURRENTLY_SPEAKING_DESCRIPTOR = msg({
	message: '{name} is on stage.',
	comment: 'Shown under the channel name before joining a live stage when one person is on stage.',
});
export const STAGE_PEOPLE_SPEAKING_DESCRIPTOR = msg({
	message: '{count, plural, one {# person is on stage.} other {# people are on stage.}}',
	comment: 'Shown under the channel name before joining a live stage when two or more people are on stage.',
});
export const STAGE_WELCOME_TITLE_DESCRIPTOR = msg({
	message: 'You joined as a listener',
	comment:
		'Title of the dialog shown the first time someone joins a stage channel. They are listening with the mic off.',
});
export const STAGE_WELCOME_BODY_DESCRIPTOR = msg({
	message:
		'You are here to listen for now. Raise your hand if you want to say something, and a moderator can bring you up.',
	comment:
		'Text in the dialog shown the first time someone joins a stage channel, under the title. Raise hand is the name of the button that raises your hand.',
});
export const STAGE_WELCOME_CONFIRM_DESCRIPTOR = msg({
	message: 'Start listening',
	comment: 'Button that closes the dialog shown the first time someone joins a stage channel.',
});
export const IN_STAGE_STATUS_DESCRIPTOR = msg({
	message: 'In stage',
	comment:
		'Green status in the voice panel at the bottom of the channel list while you are connected to a stage channel. Same idea as In voice chat.',
});
export const STAGE_PANEL_VIDEO_DESCRIPTOR = msg({
	message: 'Video',
	context: 'stage-voice-panel',
	comment: 'Short label on the camera button in the voice panel at the bottom of the channel list, in a stage channel.',
});
export const STAGE_PANEL_SCREEN_DESCRIPTOR = msg({
	message: 'Screen',
	context: 'stage-voice-panel',
	comment:
		'Short label on the screen share button in the voice panel at the bottom of the channel list, in a stage channel.',
});
export const STAGE_CAMERA_SPEAKERS_ONLY_DESCRIPTOR = msg({
	message: 'Only people on stage can turn on the camera',
	comment: 'Tooltip on the disabled camera button in a stage for someone in the audience.',
});
export const STAGE_SCREEN_SPEAKERS_ONLY_DESCRIPTOR = msg({
	message: 'Only people on stage can share their screen',
	comment: 'Tooltip on the disabled screen share button in a stage for someone in the audience.',
});
export const STAGE_WAITING_TITLE_DESCRIPTOR = msg({
	message: 'Waiting for the stage to start',
	comment:
		'Title of the screen shown in a stage channel before a moderator starts the stage. Also the status of the card at the top of the channel list for screen readers, and the line under the stage channel in the channel list, while you are in a stage that has not started.',
});
export const STAGE_WAITING_MODERATOR_DESCRIPTOR = msg({
	message: 'Go live when you are ready.',
	comment:
		'Shown to stage moderators in a stage that has not started: under the title of the waiting screen, above the Go live and Mic check first options, and on the stage card at the top of the channel list.',
});
export const STAGE_WAITING_LISTENER_DESCRIPTOR = msg({
	message: 'A moderator will start it soon.',
	comment:
		'Shown to listeners in a stage that has not started: under the title of the waiting screen and on the stage card at the top of the channel list.',
});
export const STAGE_WAITING_ONE_DESCRIPTOR = msg({
	message: '{name} is waiting',
	comment:
		'Line at the bottom of the stage waiting screen when one person is in the stage. {name} is their display name.',
});
export const STAGE_WAITING_TWO_DESCRIPTOR = msg({
	message: '{first} and {second} are waiting',
	comment: 'Line at the bottom of the stage waiting screen when two people are in the stage.',
});
export const STAGE_WAITING_MANY_DESCRIPTOR = msg({
	message: '{name} and {count, plural, one {# other} other {# others}} are waiting',
	comment:
		'Line at the bottom of the stage waiting screen when three or more people are in the stage. {name} is one display name, {count} is how many others are there.',
});
export const SHOW_MY_OWN_CAMERA_DESCRIPTOR = msg({
	message: 'Show my own camera',
	comment: 'Checkbox in the stage more options menu for speakers. When on, your own camera tile shows on the stage.',
});
