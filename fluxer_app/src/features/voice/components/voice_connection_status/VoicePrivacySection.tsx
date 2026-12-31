// SPDX-License-Identifier: AGPL-3.0-or-later

import {VERIFY_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Button} from '@app/features/ui/button/Button';
import {Avatar} from '@app/features/ui/components/Avatar';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import {openVoiceVerificationCodeModal} from '@app/features/voice/components/modals/VoiceVerificationCodeModal';
import {VoiceCodeCopyButton, VoiceCodeGrid} from '@app/features/voice/components/VoiceCodeGrid';
import styles from '@app/features/voice/components/voice_connection_status/VoicePrivacySection.module.css';
import {SECURING_STREAM_DESCRIPTOR} from '@app/features/voice/components/voice_participant_tile/shared';
import {
	END_TO_END_ENCRYPTED_DESCRIPTOR,
	END_TO_END_ENCRYPTION_UNAVAILABLE_DESCRIPTOR,
	PEOPLE_DESCRIPTOR,
	PRIVACY_CODE_DESCRIPTOR,
	PRIVACY_CODE_HINT_DESCRIPTOR,
	SETTING_UP_ENCRYPTION_DESCRIPTOR,
	STREAM_NO_VIEWERS_DESCRIPTOR,
	STREAM_PREVIEW_NOT_E2EE_DESCRIPTOR,
	STREAM_WATCH_TO_SEE_CODE_DESCRIPTOR,
	STREAMS_DESCRIPTOR,
	VERIFIED_DESCRIPTOR,
} from '@app/features/voice/e2ee/DAVEVerificationMessages';
import MediaEngine from '@app/features/voice/engine/MediaEngineFacade';
import {useFluxerVoicePrivacySnapshot} from '@app/features/voice/hooks/useFluxerVoicePrivacy';
import {computeChannelE2EEStatus} from '@app/features/voice/state/ChannelE2EEStatus';
import ScreenSharePreviewSession from '@app/features/voice/state/ScreenSharePreviewSession';
import {
	VOICE_CALL_CODE_GROUPS,
	VoicePrivacyCallState,
	type VoicePrivacyStreamCell,
	VoicePrivacyStreamCellKind,
	voicePrivacyCallState,
	voicePrivacyShowsPreviewLine,
} from '@app/features/voice/utils/VoicePrivacyModel';
import {voicePrivacyStreamCellOf} from '@app/features/voice/utils/VoicePrivacyStreams';
import type {ParticipantKey} from '@fluxer/voice_client';
import type {FluxerVoicePrivacy, FluxerVoicePrivacyPeer, FluxerVoicePrivacyStream} from '@fluxer/voice_client/room';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {CheckIcon, LockIcon, LockOpenIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {forwardRef, useId, useLayoutEffect, useRef, useState} from 'react';

const PRIVACY_CODE_PENDING_DESCRIPTOR = msg({
	message: 'Your privacy code shows up here once encryption is set up.',
	comment:
		'Hint under the placeholder privacy code in the voice connection details popout while the encrypted call is still being set up.',
});

const ALONE_HINT_DESCRIPTOR = msg({
	message: "You're the only one here. A privacy code shows up once someone else joins.",
	comment:
		'Shown in the voice privacy details while you are alone in an end-to-end encrypted call, where no privacy code exists yet.',
});

const CALL_MEMBER_DESCRIPTOR = msg({
	message: 'Call member',
	comment: 'Fallback name for a member of an encrypted call whose user details are not loaded.',
});

const STREAM_CELL_DESCRIPTORS: Readonly<
	Record<Exclude<VoicePrivacyStreamCell['kind'], typeof VoicePrivacyStreamCellKind.CODE>, MessageDescriptor>
> = {
	[VoicePrivacyStreamCellKind.SECURING]: SECURING_STREAM_DESCRIPTOR,
	[VoicePrivacyStreamCellKind.NOT_WATCHING]: STREAM_WATCH_TO_SEE_CODE_DESCRIPTOR,
	[VoicePrivacyStreamCellKind.NO_VIEWERS]: STREAM_NO_VIEWERS_DESCRIPTOR,
};

const CALL_STATE_DESCRIPTORS: Readonly<Record<VoicePrivacyCallState, MessageDescriptor>> = {
	[VoicePrivacyCallState.KEYED]: END_TO_END_ENCRYPTED_DESCRIPTOR,
	[VoicePrivacyCallState.ALONE]: END_TO_END_ENCRYPTED_DESCRIPTOR,
	[VoicePrivacyCallState.PENDING]: SETTING_UP_ENCRYPTION_DESCRIPTOR,
	[VoicePrivacyCallState.UNAVAILABLE]: END_TO_END_ENCRYPTION_UNAVAILABLE_DESCRIPTOR,
};

function streamItemId(key: ParticipantKey): string {
	return `stream:${key.userId}:${key.sessionId}`;
}

function peerItemId(key: ParticipantKey): string {
	return `peer:${key.userId}:${key.sessionId}`;
}

function voicePrivacyName(userId: string, fallback: string): string {
	const user = Users.getUser(userId);
	return user === undefined ? fallback : NicknameUtils.getDisplayName(user);
}

function CallStateIcon({state}: {state: VoicePrivacyCallState}) {
	if (state === VoicePrivacyCallState.UNAVAILABLE) {
		return (
			<LockOpenIcon
				weight="fill"
				className={styles.stateIconWarning}
				aria-hidden
				data-flx="voice.voice-connection-status.voice-privacy-section.call-state-icon.state-icon-warning"
			/>
		);
	}
	if (state === VoicePrivacyCallState.KEYED || state === VoicePrivacyCallState.ALONE) {
		return (
			<LockIcon
				weight="fill"
				className={styles.stateIconKeyed}
				aria-hidden
				data-flx="voice.voice-connection-status.voice-privacy-section.call-state-icon.state-icon-keyed"
			/>
		);
	}
	return (
		<LockIcon
			weight="regular"
			className={styles.stateIconPending}
			aria-hidden
			data-flx="voice.voice-connection-status.voice-privacy-section.call-state-icon.state-icon-pending"
		/>
	);
}

interface RovingItemProps {
	itemId: string;
	activeItemId: string | null;
}

function rovingTabIndex({itemId, activeItemId}: RovingItemProps): 0 | -1 {
	return itemId === activeItemId ? 0 : -1;
}

const VoicePrivacyStreamRow = observer(function VoicePrivacyStreamRow({
	stream,
	activeItemId,
}: {
	stream: FluxerVoicePrivacyStream;
	activeItemId: string | null;
}) {
	const {i18n} = useLingui();
	const nameId = useId();
	const cellId = useId();
	const itemId = streamItemId(stream.key);
	const cell = voicePrivacyStreamCellOf(stream);
	const code = cell.kind === VoicePrivacyStreamCellKind.CODE ? cell.code : null;
	return (
		<div
			role="listitem"
			tabIndex={rovingTabIndex({itemId, activeItemId})}
			aria-labelledby={`${nameId} ${cellId}`}
			className={styles.streamRow}
			data-privacy-item={itemId}
			data-flx="voice.voice-privacy-section.stream-row"
		>
			<span id={nameId} className={styles.name} data-flx="voice.voice-privacy-section.stream-name">
				<bdi data-flx="voice.voice-privacy-section.stream-name-text">
					{voicePrivacyName(stream.key.userId, i18n._(CALL_MEMBER_DESCRIPTOR))}
				</bdi>
			</span>
			<span id={cellId} className={styles.stack} data-flx={`voice.voice-privacy-section.stream-cell.${cell.kind}`}>
				<VoiceCodeGrid
					code={code}
					groupCount={VOICE_CALL_CODE_GROUPS}
					variant="compact"
					pendingLabel={i18n._(SETTING_UP_ENCRYPTION_DESCRIPTOR)}
					className={clsx(styles.stackLayer, code === null && styles.hidden)}
					data-flx="voice.voice-connection-status.voice-privacy-section.voice-privacy-stream-row.stack-layer"
				/>
				<span
					className={clsx(styles.stackLayer, styles.streamState, code !== null && styles.hidden)}
					data-flx="voice.voice-privacy-section.stream-state"
				>
					{cell.kind === VoicePrivacyStreamCellKind.CODE ? '' : i18n._(STREAM_CELL_DESCRIPTORS[cell.kind])}
				</span>
			</span>
		</div>
	);
});

interface VoicePrivacyPeerRowProps {
	privacy: FluxerVoicePrivacy;
	peer: FluxerVoicePrivacyPeer;
	activeItemId: string | null;
}

const VoicePrivacyPeerRow = observer(function VoicePrivacyPeerRow({
	privacy,
	peer,
	activeItemId,
}: VoicePrivacyPeerRowProps) {
	const {i18n} = useLingui();
	const nameId = useId();
	const verifiedId = useId();
	const itemId = peerItemId(peer.key);
	const user = Users.getUser(peer.key.userId);
	const name = voicePrivacyName(peer.key.userId, i18n._(CALL_MEMBER_DESCRIPTOR));
	const tabIndex = rovingTabIndex({itemId, activeItemId});
	return (
		<div role="listitem" className={styles.peerRow} data-flx="voice.voice-privacy-section.peer-row">
			<span className={styles.avatar} data-flx="voice.voice-privacy-section.peer-avatar">
				{user !== undefined && (
					<Avatar user={user} size={20} guildId={MediaEngine.guildId} data-flx="voice.voice-privacy-section.avatar" />
				)}
			</span>
			<span id={nameId} className={styles.name} data-flx="voice.voice-privacy-section.peer-name">
				<bdi data-flx="voice.voice-privacy-section.peer-name-text">{name}</bdi>
			</span>
			<span
				className={styles.stack}
				data-flx={`voice.voice-privacy-section.peer-cell.${peer.verified ? 'verified' : 'unverified'}`}
			>
				<Button
					small
					compact
					variant="secondary"
					tabIndex={peer.verified ? -1 : tabIndex}
					aria-hidden={peer.verified}
					aria-describedby={nameId}
					className={clsx(styles.stackLayer, peer.verified && styles.hidden)}
					data-privacy-item={peer.verified ? undefined : itemId}
					onClick={() => openVoiceVerificationCodeModal({privacy, participantKey: peer.key, displayName: name})}
					data-flx="voice.voice-privacy-section.button.verify"
				>
					{i18n._(VERIFY_DESCRIPTOR)}
				</Button>
				<span
					id={verifiedId}
					role="note"
					tabIndex={peer.verified ? tabIndex : -1}
					aria-hidden={!peer.verified}
					aria-labelledby={`${nameId} ${verifiedId}`}
					className={clsx(styles.stackLayer, styles.verified, !peer.verified && styles.hidden)}
					data-privacy-item={peer.verified ? itemId : undefined}
					data-flx="voice.voice-privacy-section.peer-verified"
				>
					<CheckIcon
						weight="bold"
						className={styles.verifiedIcon}
						aria-hidden
						data-flx="voice.voice-connection-status.voice-privacy-section.voice-privacy-peer-row.verified-icon"
					/>
					{i18n._(VERIFIED_DESCRIPTOR)}
				</span>
			</span>
		</div>
	);
});

const ROVING_KEYS = new Set(['ArrowDown', 'ArrowUp', 'Home', 'End']);

function moveRovingFocus(container: HTMLElement, key: string, current: Element | null): HTMLElement | null {
	const items = Array.from(container.querySelectorAll<HTMLElement>('[data-privacy-item]'));
	if (items.length === 0) return null;
	const index = current === null ? -1 : items.findIndex((item) => item === current || item.contains(current));
	if (key === 'Home') return items[0];
	if (key === 'End') return items[items.length - 1];
	if (key === 'ArrowDown') return items[Math.min(items.length - 1, index + 1)];
	return items[Math.max(0, index - 1)];
}

interface VoicePrivacySectionProps {
	privacy: FluxerVoicePrivacy;
	focusStream?: ParticipantKey | null;
}

export const VoicePrivacySection = observer(
	forwardRef<HTMLDivElement, VoicePrivacySectionProps>(function VoicePrivacySection(
		{privacy, focusStream = null},
		ref,
	) {
		const {i18n} = useLingui();
		const snapshot = useFluxerVoicePrivacySnapshot(privacy);
		const peers = snapshot?.peers ?? [];
		const streams = snapshot?.streams ?? [];
		const streamsHeadingId = useId();
		const peopleHeadingId = useId();
		const listRef = useRef<HTMLDivElement | null>(null);
		const [focusedItemId, setFocusedItemId] = useState<string | null>(null);
		const callState = voicePrivacyCallState(
			snapshot,
			computeChannelE2EEStatus(MediaEngine.guildId, MediaEngine.channelId),
		);
		const callCode = callState === VoicePrivacyCallState.KEYED ? (snapshot?.privacyCode ?? null) : null;
		const itemIds = [
			...streams.map((stream) => streamItemId(stream.key)),
			...peers.map((peer) => peerItemId(peer.key)),
		];
		const activeItemId =
			focusedItemId !== null && itemIds.includes(focusedItemId) ? focusedItemId : (itemIds[0] ?? null);
		const showPreviewLine = voicePrivacyShowsPreviewLine(streams, ScreenSharePreviewSession.arePreviewsDisabled());
		const focusStreamId = focusStream === null ? null : streamItemId(focusStream);
		const focusedStreamRef = useRef<string | null>(null);
		const focusStreamPresent = focusStreamId !== null && itemIds.includes(focusStreamId);
		useLayoutEffect(() => {
			if (focusStreamId === null || !focusStreamPresent || focusedStreamRef.current === focusStreamId) {
				return;
			}
			const row = listRef.current?.querySelector<HTMLElement>(`[data-privacy-item="${CSS.escape(focusStreamId)}"]`);
			if (row == null) return;
			focusedStreamRef.current = focusStreamId;
			setFocusedItemId(focusStreamId);
			row.scrollIntoView({block: 'nearest'});
			row.focus({preventScroll: true});
		}, [focusStreamId, focusStreamPresent]);
		const handleFocus = (event: React.FocusEvent<HTMLDivElement>) => {
			const item = (event.target as HTMLElement).closest<HTMLElement>('[data-privacy-item]');
			const itemId = item?.dataset.privacyItem;
			if (itemId !== undefined) setFocusedItemId(itemId);
		};
		const handleKeyDown = (event: React.KeyboardEvent<HTMLDivElement>) => {
			if (!ROVING_KEYS.has(event.key) || listRef.current === null) return;
			const next = moveRovingFocus(listRef.current, event.key, event.target as Element);
			if (next === null) return;
			event.preventDefault();
			next.focus();
		};
		const showCode = callState === VoicePrivacyCallState.KEYED || callState === VoicePrivacyCallState.PENDING;
		return (
			<div ref={ref} className={styles.panel} data-flx={`voice.voice-privacy-section.panel.${callState}`}>
				<div className={styles.stateLine} role="status" data-flx="voice.voice-privacy-section.state">
					<span className={styles.stateIcon} data-flx="voice.voice-privacy-section.state-icon">
						<CallStateIcon
							state={callState}
							data-flx="voice.voice-connection-status.voice-privacy-section.call-state-icon"
						/>
					</span>
					<span className={styles.stateText} data-flx="voice.voice-privacy-section.state-text">
						{i18n._(CALL_STATE_DESCRIPTORS[callState])}
					</span>
				</div>
				{callState === VoicePrivacyCallState.ALONE && (
					<p className={styles.hint} data-flx="voice.voice-privacy-section.alone-hint">
						{i18n._(ALONE_HINT_DESCRIPTOR)}
					</p>
				)}
				{showCode && (
					<div className={styles.codeBlock} data-flx="voice.voice-privacy-section.code-block">
						<span className={styles.label} data-flx="voice.voice-privacy-section.privacy-code-label">
							{i18n._(PRIVACY_CODE_DESCRIPTOR)}
						</span>
						<div className={styles.codeRow} data-flx="voice.voice-privacy-section.code-row">
							<VoiceCodeGrid
								code={callCode}
								groupCount={VOICE_CALL_CODE_GROUPS}
								variant="large"
								pendingLabel={i18n._(SETTING_UP_ENCRYPTION_DESCRIPTOR)}
								className={styles.callCode}
								data-flx="voice.voice-connection-status.voice-privacy-section.call-code"
							/>
							<VoiceCodeCopyButton
								code={callCode}
								data-flx="voice.voice-connection-status.voice-privacy-section.voice-code-copy-button"
							/>
						</div>
						<p className={styles.hint} data-flx="voice.voice-privacy-section.hint">
							{i18n._(callCode === null ? PRIVACY_CODE_PENDING_DESCRIPTOR : PRIVACY_CODE_HINT_DESCRIPTOR)}
						</p>
					</div>
				)}
				<div
					ref={listRef}
					role="group"
					className={styles.listBox}
					onFocus={handleFocus}
					onKeyDown={handleKeyDown}
					data-flx="voice.voice-privacy-section.list-box"
				>
					{streams.length > 0 && (
						<>
							<div
								id={streamsHeadingId}
								className={styles.heading}
								data-flx="voice.voice-privacy-section.streams-heading"
							>
								{i18n._(STREAMS_DESCRIPTOR)}
							</div>
							<div
								role="list"
								aria-labelledby={streamsHeadingId}
								className={styles.list}
								data-flx="voice.voice-privacy-section.stream-list"
							>
								{streams.map((stream) => (
									<VoicePrivacyStreamRow
										key={streamItemId(stream.key)}
										stream={stream}
										activeItemId={activeItemId}
										data-flx="voice.voice-connection-status.voice-privacy-section.voice-privacy-stream-row"
									/>
								))}
							</div>
							{showPreviewLine && (
								<p className={styles.previewLine} data-flx="voice.voice-privacy-section.stream-preview">
									{i18n._(STREAM_PREVIEW_NOT_E2EE_DESCRIPTOR)}
								</p>
							)}
						</>
					)}
					{peers.length > 0 && (
						<>
							<div
								id={peopleHeadingId}
								className={styles.heading}
								data-flx="voice.voice-privacy-section.people-heading"
							>
								{i18n._(PEOPLE_DESCRIPTOR)}
							</div>
							<div
								role="list"
								aria-labelledby={peopleHeadingId}
								className={styles.list}
								data-flx="voice.voice-privacy-section.peer-list"
							>
								{peers.map((peer) => (
									<VoicePrivacyPeerRow
										key={peerItemId(peer.key)}
										privacy={privacy}
										peer={peer}
										activeItemId={activeItemId}
										data-flx="voice.voice-connection-status.voice-privacy-section.voice-privacy-peer-row"
									/>
								))}
							</div>
						</>
					)}
				</div>
			</div>
		);
	}),
);
