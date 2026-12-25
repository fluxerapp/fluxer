// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import Authentication from '@app/features/auth/state/Authentication';
import type {Channel} from '@app/features/channel/models/Channel';
import Channels from '@app/features/channel/state/Channels';
import {SoundType} from '@app/features/notification/utils/SoundUtils';
import LocalPresence from '@app/features/presence/state/LocalPresence';
import Sound from '@app/features/ui/state/Sound';
import {getAppZoomViewportSize} from '@app/features/ui/utils/AppZoomUtils';
import {isMobileExperienceEnabled} from '@app/features/ui/utils/MobileExperience';
import {getElectronAPI} from '@app/features/ui/utils/NativeUtils';
import type {User} from '@app/features/user/models/User';
import Users from '@app/features/user/state/Users';
import * as CallCommands from '@app/features/voice/commands/CallCommands';
import {
	createIncomingCallManagerSnapshot,
	isIncomingRingQuiet,
	resolveIncomingRingCommand,
	selectIncomingCallManagerModel,
	transitionIncomingCallManagerSnapshot,
} from '@app/features/voice/components/IncomingCallManagerStateMachine';
import {resolveIncomingCallMode} from '@app/features/voice/components/IncomingCallPlacement';
import {useIncomingCallPortalRoot} from '@app/features/voice/components/IncomingCallPortal';
import {IncomingCallUI} from '@app/features/voice/components/IncomingCallUI';
import type {VoiceJoinInputEvent} from '@app/features/voice/engine/VoiceJoinGuards';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import CallInitiator from '@app/features/voice/state/CallInitiator';
import CallState from '@app/features/voice/state/CallState';
import {hasFluxerVoiceStates} from '@app/features/voice/state/ChannelE2EEStatus';
import MockIncomingCall from '@app/features/voice/state/MockIncomingCall';
import PresentedIncomingCall from '@app/features/voice/state/PresentedIncomingCall';
import {areOrderedStringArraysEqual} from '@app/features/voice/utils/StringArrayUtils';
import {ME} from '@fluxer/constants/src/AppConstants';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import {StatusTypes} from '@fluxer/constants/src/StatusConstants';
import {AnimatePresence} from 'framer-motion';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useEffect, useMemo, useRef, useState} from 'react';
import {createPortal} from 'react-dom';

interface PopoutModel {
	channelId: string;
	initiatorUserId: string | null;
	mockChannel?: Channel;
	mockInitiator?: User;
}

function useStableStringArray(value: Array<string>): Array<string> {
	const ref = useRef(value);
	if (!areOrderedStringArraysEqual(ref.current, value)) {
		ref.current = value;
	}
	return ref.current;
}

function useShellRingSoundAllowed(ringing: boolean): boolean {
	const [allowed, setAllowed] = useState<boolean | null>(null);
	useEffect(() => {
		if (!ringing) return;
		const electronApi = getElectronAPI();
		if (electronApi?.shouldPlayNotificationSound === undefined) {
			setAllowed(true);
			return;
		}
		let live = true;
		electronApi.shouldPlayNotificationSound('call-ring').then(
			(value) => {
				if (live) setAllowed(value);
			},
			() => {
				if (live) setAllowed(true);
			},
		);
		return () => {
			live = false;
			setAllowed(null);
		};
	}, [ringing]);
	return allowed === true;
}

function resolveInitiatorUserId(
	channel: Channel | null,
	ringing: Array<string>,
	currentUserId: string | null,
): string | null {
	if (channel?.type === ChannelTypes.DM && currentUserId) {
		const otherRecipient = channel.recipientIds.find((id) => id !== currentUserId);
		return otherRecipient ?? ringing[0] ?? null;
	}
	if (ringing.length > 0) {
		const nonCurrent = currentUserId ? ringing.find((id) => id !== currentUserId) : undefined;
		return nonCurrent ?? ringing[0] ?? null;
	}
	return null;
}

function resolveFluxerVoiceInitiatorUserId(
	channel: Channel | null,
	callerId: string | null,
	currentUserId: string | null,
): string | null {
	if (callerId !== null && callerId !== currentUserId) return callerId;
	if (channel?.type === ChannelTypes.DM && currentUserId) {
		return channel.recipientIds.find((id) => id !== currentUserId) ?? null;
	}
	return null;
}

function isVideoCall(channelId: string, currentUserId: string | null): boolean {
	const voiceStates = VoiceRuntime.getAllVoiceStatesInChannel(ME, channelId);
	return Object.values(voiceStates).some(
		(voiceState) => voiceState.user_id !== currentUserId && voiceState.self_video === true,
	);
}

export const IncomingCallManager: React.FC = observer(function IncomingCallManager() {
	useVoiceRuntimeVersion();
	const calls = CallState.getActiveCalls();
	const mockCall = MockIncomingCall.mockCall;
	const portalRoot = useIncomingCallPortalRoot();
	const currentUserId = Authentication.currentUserId;
	const [managerSnapshot, setManagerSnapshot] = useState(createIncomingCallManagerSnapshot);
	const [viewport, setViewport] = useState(getAppZoomViewportSize);
	useEffect(() => {
		const handleResize = () => setViewport(getAppZoomViewportSize());
		window.addEventListener('resize', handleResize);
		return () => window.removeEventListener('resize', handleResize);
	}, []);
	const zoomLevel = Accessibility.zoomLevel;
	const mobileExperienceEnabled = isMobileExperienceEnabled();
	const mode = useMemo(
		() => resolveIncomingCallMode(viewport, mobileExperienceEnabled),
		[viewport, mobileExperienceEnabled, zoomLevel],
	);
	const isInCurrentCall = useCallback(
		(channelId: string) => VoiceRuntime.connected && VoiceRuntime.channelId === channelId,
		[],
	);
	const isVoiceConnected = VoiceRuntime.connected;
	const isVoiceConnecting = VoiceRuntime.connecting;
	const {incomingCallIds, popoutModels, hasRingingCalls} = useMemo(() => {
		const nextIds: Array<string> = [];
		const seenIds = new Set<string>();
		const models: Array<PopoutModel> = [];
		let hasRinging = false;
		for (const call of calls) {
			const isRingingForCurrentUser =
				Boolean(currentUserId && CallState.isUserPendingRinging(call.channelId, currentUserId)) &&
				!isInCurrentCall(call.channelId) &&
				!CallInitiator.hasInitiated(call.channelId);
			if (isRingingForCurrentUser) {
				hasRinging = true;
			}
			const shouldShow = isRingingForCurrentUser;
			if (!shouldShow) continue;
			const channel = Channels.getChannel(call.channelId) ?? null;
			const initiatorUserId = hasFluxerVoiceStates(null, call.channelId)
				? resolveFluxerVoiceInitiatorUserId(channel, CallState.getCallerId(call.channelId), currentUserId)
				: resolveInitiatorUserId(channel, call.ringing, currentUserId);
			if (seenIds.has(call.channelId)) continue;
			seenIds.add(call.channelId);
			nextIds.push(call.channelId);
			models.push({
				channelId: call.channelId,
				initiatorUserId,
			});
		}
		if (mockCall) {
			hasRinging = true;
			if (!seenIds.has(mockCall.channel.id)) {
				nextIds.push(mockCall.channel.id);
				models.push({
					channelId: mockCall.channel.id,
					initiatorUserId: mockCall.initiator.id,
					mockChannel: mockCall.channel,
					mockInitiator: mockCall.initiator,
				});
			}
		}
		return {
			incomingCallIds: nextIds,
			popoutModels: models,
			hasRingingCalls: hasRinging,
		};
	}, [calls, currentUserId, isInCurrentCall, mockCall]);
	const stableIncomingCallIds = useStableStringArray(incomingCallIds);
	useEffect(() => {
		setManagerSnapshot((snapshot) =>
			transitionIncomingCallManagerSnapshot(snapshot, {
				type: 'incomingCalls.update',
				signals: {
					incomingCallIds: stableIncomingCallIds,
					hasRingingCalls,
					isVoiceConnected,
					isVoiceConnecting,
				},
			}),
		);
	}, [hasRingingCalls, stableIncomingCallIds, isVoiceConnected, isVoiceConnecting]);
	const managerModel = selectIncomingCallManagerModel(managerSnapshot);
	const incomingCallActive = Sound.isIncomingCallActive();
	const incomingRingEnabled = Sound.isSoundTypeEnabled(SoundType.IncomingRing);
	const fluxerVoiceCall = stableIncomingCallIds.some((channelId) => hasFluxerVoiceStates(null, channelId));
	const shellRingSoundAllowed = useShellRingSoundAllowed(managerModel.shouldPlayIncomingRing && fluxerVoiceCall);
	const dndActive = isIncomingRingQuiet({
		fluxerVoiceCall,
		presenceDnd: LocalPresence.getStatus() === StatusTypes.DND,
		shellAllowsRing: shellRingSoundAllowed,
	});
	useEffect(() => {
		const command = resolveIncomingRingCommand({
			shouldPlayIncomingRing: managerModel.shouldPlayIncomingRing,
			ringSoundEnabled: incomingRingEnabled,
			ringActive: incomingCallActive,
			dndActive,
		});
		if (command === 'start') {
			Sound.startIncomingRing();
		} else if (command === 'stop') {
			Sound.stopIncomingRing();
		}
	}, [managerModel.shouldPlayIncomingRing, incomingRingEnabled, incomingCallActive, dndActive]);
	useEffect(() => () => Sound.stopIncomingRing(), []);
	const handleAccept = useCallback((channelId: string, event: VoiceJoinInputEvent) => {
		if (MockIncomingCall.isMockCall(channelId)) {
			MockIncomingCall.clearMockCall();
			return;
		}
		CallCommands.joinCall(channelId, event.timeStamp, {answer: true});
	}, []);
	const handleDecline = useCallback((channelId: string) => {
		if (MockIncomingCall.isMockCall(channelId)) {
			MockIncomingCall.clearMockCall();
			return;
		}
		CallCommands.rejectCall(channelId);
	}, []);
	const handleIgnore = useCallback((channelId: string) => {
		if (MockIncomingCall.isMockCall(channelId)) {
			MockIncomingCall.clearMockCall();
			return;
		}
		CallCommands.ignoreCall(channelId);
	}, []);
	const activeModel = useMemo(() => {
		const modelsById = new Map(popoutModels.map((m) => [m.channelId, m]));
		const activeCallId = managerModel.callQueue.find((channelId) => modelsById.has(channelId));
		return activeCallId ? (modelsById.get(activeCallId) ?? null) : null;
	}, [managerModel.callQueue, popoutModels]);
	const activeChannel = activeModel
		? (activeModel.mockChannel ?? Channels.getChannel(activeModel.channelId) ?? null)
		: null;
	const presentedChannelId = activeChannel ? activeChannel.id : null;
	useEffect(() => {
		if (!presentedChannelId) return;
		PresentedIncomingCall.present(presentedChannelId);
		return () => PresentedIncomingCall.withdraw(presentedChannelId);
	}, [presentedChannelId]);
	if (!portalRoot) return null;
	let card: React.ReactNode = null;
	if (activeModel && activeChannel) {
		const {channelId} = activeModel;
		const initiator =
			activeModel.mockInitiator ??
			(activeModel.initiatorUserId ? (Users.getUser(activeModel.initiatorUserId) ?? null) : null);
		card = (
			<IncomingCallUI
				key={channelId}
				channel={activeChannel}
				initiator={initiator}
				video={isVideoCall(channelId, currentUserId)}
				mode={mode}
				onAccept={(event) => handleAccept(channelId, event)}
				onDecline={() => handleDecline(channelId)}
				onIgnore={() => handleIgnore(channelId)}
				data-flx="voice.incoming-call-manager.incoming-call-ui"
			/>
		);
	}
	return createPortal(
		<AnimatePresence data-flx="voice.incoming-call-manager.animate-presence">{card}</AnimatePresence>,
		portalRoot,
	);
});
