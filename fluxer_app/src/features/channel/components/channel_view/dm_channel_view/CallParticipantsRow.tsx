// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import Authentication from '@app/features/auth/state/Authentication';
import {
	CALL_AVATAR_DEFAULT_GAP,
	CALL_AVATAR_DEFAULT_SIZE,
	CALL_AVATAR_SPRING,
	CALL_PARTICIPANTS_DESCRIPTOR,
	type CallParticipant,
	type CallParticipantLayoutMetrics,
	type CallParticipantsRowProps,
	getCallParticipantLayoutMetrics,
} from '@app/features/channel/components/channel_view/dm_channel_view/shared';
import dmStyles from '@app/features/channel/components/direct_message/DMChannelView.module.css';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {UserContextMenu} from '@app/features/ui/action_menu/UserContextMenu';
import {VoiceParticipantContextMenu} from '@app/features/ui/action_menu/VoiceParticipantContextMenu';
import {AvatarWithPresence} from '@app/features/ui/avatars/AvatarWithPresence';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import {getAppRemScale} from '@app/features/ui/utils/AppZoomUtils';
import type {User} from '@app/features/user/models/User';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import {CallRingButton} from '@app/features/voice/components/CallRingButton';
import {
	useVoiceParticipantAvatarEntries,
	type VoiceParticipantAvatarEntry,
} from '@app/features/voice/components/VoiceParticipantAvatarList';
import {selectCallAwaitingUserIds, selectCallRingOffer} from '@app/features/voice/engine/CallStageRecipients';
import CallState from '@app/features/voice/state/CallState';
import {useLingui} from '@lingui/react/macro';
import {clsx} from 'clsx';
import {AnimatePresence, motion} from 'framer-motion';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useLayoutEffect, useMemo, useRef, useState} from 'react';

export const CallParticipantsRow = observer(({call, channel, className}: CallParticipantsRowProps) => {
	const {i18n} = useLingui();
	const participantAvatarEntries = useVoiceParticipantAvatarEntries({
		guildId: channel.guildId ?? null,
		channelId: channel.id,
	});
	const rowRef = useRef<HTMLDivElement | null>(null);
	const currentUserId = Authentication.currentUserId;
	const callParticipantIds = call.participants;
	const liveParticipantIds = CallState.getParticipants(channel.id);
	const orderedIds = [
		currentUserId,
		...callParticipantIds,
		...liveParticipantIds,
		...channel.recipientIds,
		...call.ringing,
	].filter((id): id is string => Boolean(id));
	const ringingSet = new Set(call.ringing);
	const participantSet = new Set([...callParticipantIds, ...liveParticipantIds]);
	const participants: Array<CallParticipant> = [];
	const seen = new Set<string>();
	const addParticipant = (id: string) => {
		if (seen.has(id)) return;
		const isInCall = participantSet.has(id);
		const isRinging = ringingSet.has(id) && !isInCall;
		if (!isInCall && !isRinging) return;
		const user = Users.getUser(id);
		if (!user) return;
		participants.push({user, isRinging: !isInCall && isRinging, ringable: false});
		seen.add(id);
	};
	for (const id of orderedIds) addParticipant(id);
	for (const id of liveParticipantIds) addParticipant(id);
	for (const id of call.ringing) addParticipant(id);
	for (const id of selectCallAwaitingUserIds(channel.id)) {
		if (seen.has(id) || participantSet.has(id)) continue;
		if (!selectCallRingOffer(channel.id, true, ringingSet.has(id))) continue;
		const user = Users.getUser(id);
		if (!user) continue;
		participants.push({user, isRinging: false, ringable: true});
		seen.add(id);
	}
	const participantEntryByUserId = useMemo(() => {
		const byUserId = new Map<string, VoiceParticipantAvatarEntry>();
		participantAvatarEntries.forEach((entry) => {
			if (byUserId.has(entry.userId)) return;
			byUserId.set(entry.userId, entry);
		});
		return byUserId;
	}, [participantAvatarEntries]);
	const handleContextMenu = useCallback(
		(event: React.MouseEvent, user: User) => {
			event.preventDefault();
			event.stopPropagation();
			const participantEntry = participantEntryByUserId.get(user.id);
			const participantName = NicknameUtils.getNickname(user, channel.guildId ?? null, channel.id) || user.id;
			ContextMenuCommands.openFromEvent(event, ({onClose}) =>
				participantEntry ? (
					<VoiceParticipantContextMenu
						user={user}
						participantName={participantName}
						onClose={onClose}
						guildId={channel.guildId ?? undefined}
						connectionId={participantEntry.connectionId}
						surface="call-avatar"
						source={{kind: 'participant'}}
						data-flx="channel.channel-view.dm-channel-view.handle-context-menu.voice-participant-context-menu"
					/>
				) : (
					<UserContextMenu
						user={user}
						onClose={onClose}
						channelId={channel.id}
						isCallContext
						data-flx="channel.channel-view.dm-channel-view.handle-context-menu.user-context-menu"
					/>
				),
			);
		},
		[channel.guildId, channel.id, participantEntryByUserId],
	);
	const [layoutMetrics, setLayoutMetrics] = useState<CallParticipantLayoutMetrics>({
		avatarSize: CALL_AVATAR_DEFAULT_SIZE,
		gap: CALL_AVATAR_DEFAULT_GAP,
	});
	const zoomLevel = Accessibility.zoomLevel;
	useLayoutEffect(() => {
		const rowNode = rowRef.current;
		if (!rowNode) return;
		const recomputeLayoutMetrics = () => {
			const rowRect = rowNode.getBoundingClientRect();
			const remScale = getAppRemScale(rowNode.ownerDocument);
			const nextMetrics = getCallParticipantLayoutMetrics(
				participants.length,
				rowRect.width / remScale,
				rowRect.height / remScale,
			);
			setLayoutMetrics((previousMetrics) => {
				if (previousMetrics.avatarSize === nextMetrics.avatarSize && previousMetrics.gap === nextMetrics.gap) {
					return previousMetrics;
				}
				return nextMetrics;
			});
		};
		recomputeLayoutMetrics();
		if (typeof ResizeObserver === 'undefined') {
			window.addEventListener('resize', recomputeLayoutMetrics);
			return () => window.removeEventListener('resize', recomputeLayoutMetrics);
		}
		const resizeObserver = new ResizeObserver(() => {
			recomputeLayoutMetrics();
		});
		resizeObserver.observe(rowNode);
		return () => resizeObserver.disconnect();
	}, [participants.length, zoomLevel]);
	const avatarSize = layoutMetrics.avatarSize;
	const callRippleStyle = useMemo(
		() =>
			({
				'--call-participant-avatar-size': remFromPx(avatarSize),
				'--call-participant-gap': remFromPx(layoutMetrics.gap),
				'--call-participant-ring-pulse-spread': remFromPx(Math.max(8, Math.round(avatarSize * 0.18))),
			}) as React.CSSProperties,
		[avatarSize, layoutMetrics.gap],
	);
	if (participants.length === 0) return null;
	return (
		<div
			ref={rowRef}
			className={clsx(dmStyles.callParticipantsRow, className)}
			style={callRippleStyle}
			role="group"
			aria-label={i18n._(CALL_PARTICIPANTS_DESCRIPTOR)}
			data-flx="channel.channel-view.dm-channel-view.call-participants-row.group"
		>
			<AnimatePresence
				initial={false}
				data-flx="channel.channel-view.dm-channel-view.call-participants-row.animate-presence"
			>
				{participants.map(({user, isRinging, ringable}) => {
					const participantEntry = participantEntryByUserId.get(user.id);
					const displayName = NicknameUtils.getNickname(user, channel.guildId ?? null, channel.id);
					if (ringable) {
						return (
							<motion.div
								key={user.id}
								className={clsx(dmStyles.callParticipant, dmStyles.callParticipantAwaiting)}
								layout
								initial={{opacity: 0, scale: 0.75}}
								animate={{opacity: 1, scale: 1}}
								exit={{opacity: 0, scale: 0.1}}
								transition={CALL_AVATAR_SPRING}
								data-flx="channel.channel-view.dm-channel-view.call-participants-row.awaiting"
							>
								<button
									type="button"
									className={dmStyles.callParticipantAvatarButton}
									onContextMenu={(event) => handleContextMenu(event, user)}
									aria-label={displayName}
									data-flx="channel.channel-view.dm-channel-view.call-participants-row.awaiting.button.context-menu"
								>
									<div
										className={dmStyles.callParticipantAvatar}
										data-flx="channel.channel-view.dm-channel-view.call-participants-row.awaiting.avatar"
									>
										<AvatarWithPresence
											user={user}
											size={avatarSize}
											guildId={channel.guildId}
											data-flx="channel.channel-view.dm-channel-view.call-participants-row.awaiting.avatar-with-presence"
										/>
									</div>
								</button>
								<CallRingButton
									channelId={channel.id}
									userId={user.id}
									className={dmStyles.callParticipantRingButton}
									data-flx="channel.channel-view.dm-channel-view.call-participants-row.call-ring-button"
								/>
							</motion.div>
						);
					}
					return (
						<motion.button
							type="button"
							key={user.id}
							className={clsx(dmStyles.callParticipant, isRinging && dmStyles.callParticipantRinging)}
							onContextMenu={(event) => handleContextMenu(event, user)}
							aria-label={displayName}
							layout
							initial={{opacity: 0, scale: 0.75}}
							animate={{opacity: 1, scale: 1}}
							exit={{opacity: 0, scale: 0.1}}
							transition={CALL_AVATAR_SPRING}
							data-flx="channel.channel-view.dm-channel-view.call-participants-row.button.context-menu"
						>
							<div
								className={dmStyles.callParticipantAvatar}
								data-flx="channel.channel-view.dm-channel-view.call-participants-row.div"
							>
								<AvatarWithPresence
									user={user}
									size={avatarSize}
									speaking={participantEntry?.speaking}
									muted={participantEntry?.selfMute}
									deafened={participantEntry?.selfDeaf}
									guildId={channel.guildId}
									data-flx="channel.channel-view.dm-channel-view.call-participants-row.avatar-with-presence"
								/>
							</div>
						</motion.button>
					);
				})}
			</AnimatePresence>
		</div>
	);
});
