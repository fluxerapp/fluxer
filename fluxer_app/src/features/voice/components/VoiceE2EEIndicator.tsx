// SPDX-License-Identifier: AGPL-3.0-or-later

import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import styles from '@app/features/voice/components/VoiceE2EEIndicator.module.css';
import {
	VOICE_DIRECT_SCREEN_HOSTED_DESCRIPTOR,
	VOICE_DIRECT_UNREACHABLE_DESCRIPTOR,
	voiceDirectLabelDescriptor,
	voiceDirectNoticeDescriptor,
} from '@app/features/voice/components/voice_connection_status/VoiceConnectionStatusMessages';
import VoiceMeshPeers from '@app/features/voice/engine/mesh/VoiceMeshPeers';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import {useFluxerVoiceDirect} from '@app/features/voice/hooks/useFluxerVoicePrivacy';
import {computeChannelE2EEStatus, hasFluxerVoiceStates} from '@app/features/voice/state/ChannelE2EEStatus';
import {isChannelP2p} from '@app/features/voice/state/ChannelP2pStatus';
import {
	VOICE_CALL_E2EE_BROKEN_DESCRIPTOR,
	VOICE_CALL_E2EE_ENCRYPTED_DESCRIPTOR,
	VOICE_CHANNEL_E2EE_BROKEN_DESCRIPTOR,
	VOICE_CHANNEL_E2EE_ENCRYPTED_DESCRIPTOR,
	VOICE_P2P_INDICATOR_DESCRIPTOR,
	VOICE_P2P_INDICATOR_TOOLTIP_DESCRIPTOR,
} from '@app/features/voice/utils/VoiceMessageDescriptors';
import type {FluxerVoiceDirectSnapshot} from '@fluxer/voice_client/room';
import type {I18n} from '@lingui/core';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';

const DIRECT_INDICATOR_CLASSES = {
	broken: styles.indicatorP2pBroken,
	hosted: styles.indicatorHosted,
	direct: styles.indicatorP2p,
} as const;

function directIndicatorState(broken: boolean, hosted: boolean): keyof typeof DIRECT_INDICATOR_CLASSES {
	if (broken) return 'broken';
	return hosted ? 'hosted' : 'direct';
}

function directTooltip(i18n: I18n, snapshot: FluxerVoiceDirectSnapshot): string {
	const lines: Array<string> = [];
	const notice = voiceDirectNoticeDescriptor(snapshot);
	if (notice !== null) lines.push(i18n._(notice));
	for (const link of snapshot.links) {
		if (link.state !== 'unreachable') continue;
		const user = Users.getUser(link.userId);
		const name = user === undefined ? link.userId : NicknameUtils.getDisplayName(user);
		lines.push(i18n._(VOICE_DIRECT_UNREACHABLE_DESCRIPTOR, {name}));
	}
	if (snapshot.screenHosted) lines.push(i18n._(VOICE_DIRECT_SCREEN_HOSTED_DESCRIPTOR));
	return lines.join(' ');
}

interface VoiceE2EEIndicatorProps {
	guildId: string | null;
	channelId: string;
	variant: 'voice_channel' | 'call';
}

export const VoiceE2EEIndicator = observer(function VoiceE2EEIndicator({
	guildId,
	channelId,
	variant,
}: VoiceE2EEIndicatorProps) {
	const {i18n} = useLingui();
	useVoiceRuntimeVersion();
	const direct = useFluxerVoiceDirect();
	void VoiceRuntime.getAllVoiceStates();
	if (direct !== null && VoiceRuntime.channelId === channelId && (direct.mode !== 'hosted' || direct.notice !== null)) {
		const hosted = direct.mode === 'hosted' || direct.path === null;
		const broken =
			direct.links.some((link) => link.state === 'unreachable') || (direct.mode === 'mesh' && !direct.consent);
		const state = directIndicatorState(broken, hosted);
		return (
			<Tooltip text={directTooltip(i18n, direct)} position="top" data-flx="voice.voice-e2ee-indicator.direct-tooltip">
				<div
					className={DIRECT_INDICATOR_CLASSES[state]}
					role="status"
					data-flx={`voice.voice-e2ee-indicator.direct.${state}.${variant}`}
				>
					{i18n._(voiceDirectLabelDescriptor(direct))}
				</div>
			</Tooltip>
		);
	}
	if (isChannelP2p(guildId, channelId)) {
		const isBroken = VoiceRuntime.channelId === channelId && VoiceMeshPeers.hasFailedPeer;
		return (
			<Tooltip
				text={i18n._(VOICE_P2P_INDICATOR_TOOLTIP_DESCRIPTOR)}
				position="top"
				data-flx="voice.voice-e2ee-indicator.p2p-tooltip"
			>
				<div
					className={isBroken ? styles.indicatorP2pBroken : styles.indicatorP2p}
					role="status"
					data-flx={`voice.voice-e2ee-indicator.p2p.${isBroken ? 'broken' : 'connected'}.${variant}`}
				>
					{i18n._(VOICE_P2P_INDICATOR_DESCRIPTOR)}
				</div>
			</Tooltip>
		);
	}
	if (hasFluxerVoiceStates(guildId, channelId)) return null;
	const dmCallEncrypted = VoiceRuntime.channelId === channelId && VoiceRuntime.room?.isE2EEEnabled === true;
	const knownEncrypted = guildId !== null || dmCallEncrypted;
	const status = knownEncrypted
		? computeChannelE2EEStatus(guildId, channelId, {emptyChannelStatus: guildId === null ? 'none' : 'encrypted'})
		: 'none';
	if (status === 'none') return null;
	const isEncrypted = status === 'encrypted';
	const encryptedDescriptor =
		variant === 'call' ? VOICE_CALL_E2EE_ENCRYPTED_DESCRIPTOR : VOICE_CHANNEL_E2EE_ENCRYPTED_DESCRIPTOR;
	const brokenDescriptor =
		variant === 'call' ? VOICE_CALL_E2EE_BROKEN_DESCRIPTOR : VOICE_CHANNEL_E2EE_BROKEN_DESCRIPTOR;
	const descriptor = isEncrypted ? encryptedDescriptor : brokenDescriptor;
	return (
		<div
			className={isEncrypted ? styles.indicatorEncrypted : styles.indicatorBroken}
			role="status"
			data-flx={`voice.voice-e2ee-indicator.${isEncrypted ? 'encrypted' : 'broken'}.${variant}`}
		>
			{i18n._(descriptor)}
		</div>
	);
});
