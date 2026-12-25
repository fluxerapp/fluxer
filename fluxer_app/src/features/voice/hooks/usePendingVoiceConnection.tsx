// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import {confirmJoinWithoutFluxerVoice} from '@app/features/voice/engine/VoiceJoinPreflight';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import {useCallback, useEffect, useRef, useState} from 'react';

interface PendingVoiceConnectionResult {
	isPending: boolean;
	startConnection: (options?: PendingVoiceConnectionStartOptions) => void;
	markPending: () => void;
	cancel: () => void;
}

export interface PendingVoiceConnectionStartOptions {
	initialViewerStreamKeys?: Array<string>;
	skipConfirm?: boolean;
	inputTimeStamp?: number;
	navigate?: boolean;
}

export function usePendingVoiceConnection({
	guildId,
	channelId,
	onConnected,
}: {
	guildId: string | null | undefined;
	channelId: string | null | undefined;
	onConnected?: () => void;
}): PendingVoiceConnectionResult {
	useVoiceRuntimeVersion();
	const [isPending, setIsPending] = useState(false);
	const onConnectedRef = useRef(onConnected);
	onConnectedRef.current = onConnected;
	const isConnectedToTarget = channelId
		? VoiceRuntime.channelId === channelId && VoiceRuntime.guildId === (guildId ?? null)
		: false;
	const isConnected = VoiceRuntime.connected;
	const isConnecting = VoiceRuntime.connecting;
	const connectFailed = VoiceRuntime.connectFailed;
	const isTargetConnecting = isConnectedToTarget && isConnecting;
	useEffect(() => {
		if (!isPending) return;
		if (connectFailed) {
			setIsPending(false);
			return;
		}
		if (isConnectedToTarget && isConnected) {
			setIsPending(false);
			onConnectedRef.current?.();
			return;
		}
		if (!isConnecting && !isConnectedToTarget) {
			setIsPending(false);
		}
	}, [isPending, isConnectedToTarget, isConnected, isConnecting, connectFailed]);
	const startConnection = useCallback(
		(options?: PendingVoiceConnectionStartOptions) => {
			if (!channelId) return;
			if (isConnectedToTarget && (isConnected || isConnecting)) {
				setIsPending(isConnecting);
				return;
			}
			const join = () => {
				setIsPending(true);
				void VoiceRuntime.joinVoiceChannel(guildId ?? null, channelId, {
					initialViewerStreamKeys: options?.initialViewerStreamKeys,
					skipConfirm: options?.skipConfirm,
					inputTimeStamp: options?.inputTimeStamp,
					navigate: options?.navigate ?? true,
				});
			};
			if (
				!isFluxerVoiceSwitchOn() &&
				guildId &&
				Accessibility.confirmBeforeJoiningVoiceChannels &&
				options?.skipConfirm !== true
			) {
				confirmJoinWithoutFluxerVoice(channelId, join);
				return;
			}
			join();
		},
		[guildId, channelId, isConnected, isConnectedToTarget, isConnecting],
	);
	const markPending = useCallback(() => {
		setIsPending(true);
	}, []);
	const cancel = useCallback(() => {
		setIsPending(false);
	}, []);
	return {isPending: isPending || isTargetConnecting, startConnection, markPending, cancel};
}
