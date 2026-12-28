// SPDX-License-Identifier: AGPL-3.0-or-later

import {GenericErrorModal} from '@app/features/app/components/alerts/GenericErrorModal';
import {ExternalLink} from '@app/features/app/components/shared/ExternalLink';
import {HelpCenterArticleAnchor, HelpCenterArticleSlug} from '@app/features/app/config/HelpCenterConstants';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {SOMETHING_WENT_WRONG_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {isIOSMobileOrTabletUserAgent} from '@app/features/platform/notifications/NotificationAlertOptions';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as HelpCenterUtils from '@app/features/ui/utils/HelpCenterUtils';
import styles from '@app/features/voice/components/alerts/FluxerVoiceRefusalModal.module.css';
import type {FluxerVoiceRefusal} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import {showsInstanceVoicePortHint} from '@app/features/voice/utils/MediaUnreachableHint';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';

const SAFARI_TOO_OLD_DESCRIPTOR = msg({
	message: 'Safari needs macOS or iOS 26.4 or later to join this call.',
	comment:
		'Shown when Safari, or any browser on iPhone or iPad, is too old to join a call. 26.4 is the macOS and iOS version number. A call is a voice channel or a direct call.',
});
const FIREFOX_ANDROID_DESCRIPTOR = msg({
	message: "Firefox for Android can't join this call yet. Try Chrome or the desktop app.",
	comment:
		'Shown when someone tries to join a call from Firefox on Android. Firefox and Chrome are browser names. A call is a voice channel or a direct call.',
});
const DESKTOP_APP_TOO_OLD_DESCRIPTOR = msg({
	message: 'Update the desktop app to join this call.',
	comment:
		'Shown when the installed desktop app is too old to join a call. A call is a voice channel or a direct call.',
});
const INSECURE_ORIGIN_DESCRIPTOR = msg({
	message: 'This call needs a secure (HTTPS) connection to this instance.',
	comment:
		'Shown when a self-hosted instance is opened over plain HTTP and a call needs HTTPS. HTTPS is a technical term, keep it as is. An instance is a self-hosted Fluxer site.',
});
const BROWSER_UNSUPPORTED_DESCRIPTOR = msg({
	message: "This browser can't join this call. Try a current version of Chrome, Edge, Firefox or Safari.",
	comment:
		'Shown when the browser is missing a feature that calls need. Chrome, Edge, Firefox and Safari are browser names. A call is a voice channel or a direct call.',
});
const MEDIA_UNREACHABLE_TITLE_DESCRIPTOR = msg({
	message: "Voice can't connect",
	comment:
		'Title of the dialog shown when a call could not connect because UDP traffic to the voice server seems blocked by the network.',
});
const MEDIA_UNREACHABLE_DESCRIPTOR = msg({
	message: 'Voice calls need UDP, and your network seems to block it.',
	comment:
		'Shown when a call could not connect because UDP traffic to the voice server seems blocked by the network. The app cannot detect this for sure, so keep the hedge ("seems"). UDP is a technical term, keep it as is.',
});
const INSTANCE_VOICE_PORT_DESCRIPTOR = msg({
	message:
		"This instance's voice port may also be closed. If you run this instance, open the UDP port of its voice server and run rexctl doctor.",
	comment:
		'Second line of the blocked UDP message, shown only on self-hosted instances. An instance is a self-hosted Fluxer site. UDP is a technical term and rexctl doctor is a command name, keep both as they are.',
});
const CSP_BLOCKED_DESCRIPTOR = msg({
	message:
		"This site's security settings block the voice server. If you run this server, add the voice address to its allowed connections.",
	comment:
		'Shown when the security policy of a self-hosted site blocks the connection to its voice server. Server here means the machine that hosts the site, not a community.',
});
const ENCRYPTION_SETUP_FAILED_DESCRIPTOR = msg({
	message: "Couldn't set up encryption for this call.",
	comment:
		'Shown when end-to-end encryption for a call could not be set up and the call ended. A call is a voice channel or a direct call.',
});
const OVER_LIMIT_TITLE_DESCRIPTOR = msg({
	message: 'Disconnected from the call',
	comment:
		'Title of the dialog shown when the voice server ended the call for this app because it sent more video or audio than the call allows. A call is a voice channel or a direct call.',
});
const OVER_LIMIT_DESCRIPTOR = msg({
	message:
		'Your app kept sending more video or audio than this call allows, so the call ended for you. You can join again when you want to.',
	comment:
		'Shown when the voice server ended the call for this app because it kept sending more video or audio than its limits, even after being asked to send less. Usually a modified or outdated app. A call is a voice channel or a direct call.',
});
const DIRECT_UNAVAILABLE_DESCRIPTOR = msg({
	message:
		'Calls that connect people directly are turned off right now, so this channel disconnected you. You can join again once they are back on.',
	comment:
		'Shown when the voice server ended a call in a channel that connects people directly (peer to peer), because the instance turned that kind of call off. A channel here is a voice channel in a community.',
});
const VOICE_START_FAILED_DESCRIPTOR = msg({
	message: "Couldn't start voice. Try again.",
	comment: 'Shown when the voice part of the app could not be loaded, for example after a network error.',
});
const LEARN_MORE_DESCRIPTOR = msg({
	message: 'Learn more',
	comment:
		'Link under the blocked UDP message of a call. Opens the part of the help article about why voice needs UDP.',
});

function isSafariOrIOSUserAgent(userAgent: string, maxTouchPoints: number): boolean {
	if (isIOSMobileOrTabletUserAgent(userAgent, maxTouchPoints)) return true;
	return /\bSafari\//.test(userAgent) && !/\b(?:Chrome|Chromium|Edg|OPR)\//.test(userAgent);
}

function fluxerVoiceRefusalDescriptor(
	refusal: FluxerVoiceRefusal,
	userAgent: string,
	maxTouchPoints: number,
): MessageDescriptor {
	switch (refusal) {
		case 'NO_WEBTRANSPORT':
			return isSafariOrIOSUserAgent(userAgent, maxTouchPoints)
				? SAFARI_TOO_OLD_DESCRIPTOR
				: BROWSER_UNSUPPORTED_DESCRIPTOR;
		case 'FIREFOX_ANDROID':
			return FIREFOX_ANDROID_DESCRIPTOR;
		case 'DESKTOP_SHELL_TOO_OLD':
		case 'directRequired':
			return DESKTOP_APP_TOO_OLD_DESCRIPTOR;
		case 'INSECURE_ORIGIN':
			return INSECURE_ORIGIN_DESCRIPTOR;
		case 'NO_WEBCODECS':
		case 'OPUS_UNSUPPORTED':
		case 'NO_WASM_SIMD':
		case 'NO_AUDIO_WORKLET':
		case 'CLIENT_DISABLED':
			return BROWSER_UNSUPPORTED_DESCRIPTOR;
		case 'mediaUnreachable':
			return MEDIA_UNREACHABLE_DESCRIPTOR;
		case 'cspBlocked':
			return CSP_BLOCKED_DESCRIPTOR;
		case 'daveControl':
			return ENCRYPTION_SETUP_FAILED_DESCRIPTOR;
		case 'overLimit':
			return OVER_LIMIT_DESCRIPTOR;
		case 'directUnavailable':
			return DIRECT_UNAVAILABLE_DESCRIPTOR;
		case 'chunkLoadFailed':
			return VOICE_START_FAILED_DESCRIPTOR;
	}
}

function fluxerVoiceRefusalTitle(refusal: FluxerVoiceRefusal): MessageDescriptor {
	switch (refusal) {
		case 'mediaUnreachable':
			return MEDIA_UNREACHABLE_TITLE_DESCRIPTOR;
		case 'overLimit':
		case 'directUnavailable':
			return OVER_LIMIT_TITLE_DESCRIPTOR;
		default:
			return SOMETHING_WENT_WRONG_DESCRIPTOR;
	}
}

interface FluxerVoiceRefusalModalProps {
	refusal: FluxerVoiceRefusal;
}

export const FluxerVoiceRefusalModal = observer(({refusal}: FluxerVoiceRefusalModalProps) => {
	const {i18n} = useLingui();
	const descriptor = fluxerVoiceRefusalDescriptor(refusal, navigator.userAgent, navigator.maxTouchPoints);
	const mediaUnreachable = refusal === 'mediaUnreachable';
	const portHint = showsInstanceVoicePortHint(refusal, RuntimeConfig.isSelfHosted());
	const helpUrl = mediaUnreachable
		? HelpCenterUtils.getURL(HelpCenterArticleSlug.NewVoiceSystem, HelpCenterArticleAnchor.NewVoiceSystemUdp)
		: null;
	return (
		<GenericErrorModal
			title={i18n._(fluxerVoiceRefusalTitle(refusal))}
			message={
				<span className={styles.message} data-flx="voice.fluxer-voice-refusal-modal.message">
					<span data-flx="voice.fluxer-voice-refusal-modal.text">{i18n._(descriptor)}</span>
					{portHint ? (
						<span data-flx="voice.fluxer-voice-refusal-modal.port-hint">{i18n._(INSTANCE_VOICE_PORT_DESCRIPTOR)}</span>
					) : null}
					{helpUrl ? (
						<ExternalLink
							href={helpUrl}
							className={styles.helpLink}
							data-flx="voice.fluxer-voice-refusal-modal.help-link"
						>
							{i18n._(LEARN_MORE_DESCRIPTOR)}
						</ExternalLink>
					) : null}
				</span>
			}
			data-flx="voice.fluxer-voice-refusal-modal.generic-error-modal"
		/>
	);
});

export function showFluxerVoiceRefusalModal(refusal: FluxerVoiceRefusal): void {
	ModalCommands.push(
		modal(() => (
			<FluxerVoiceRefusalModal
				refusal={refusal}
				data-flx="voice.fluxer-voice-refusal-modal.show-fluxer-voice-refusal-modal.fluxer-voice-refusal-modal"
			/>
		)),
	);
}
