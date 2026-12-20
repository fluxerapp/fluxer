// SPDX-License-Identifier: AGPL-3.0-or-later

import {EVERYONE_MENTION, HERE_MENTION} from '@app/features/app/config/I18nDisplayConstants';
import styles from '@app/features/channel/components/MentionEveryonePopout.module.css';
import type {MentionType} from '@app/features/messaging/state/MentionConfirmationStateMachine';
import {isIMEComposing} from '@app/features/messaging/utils/IMECompositionUtils';
import {isApplePlatform as isMacPlatform} from '@app/features/platform/utils/PlatformHelpers';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import type {AuthTokenKind} from '@fluxer/constants/src/AuthTokenPatterns';
import type {I18n} from '@lingui/core';
import {msg, ph} from '@lingui/core/macro';
import {Plural, Trans, useLingui} from '@lingui/react/macro';
import {WarningIcon} from '@phosphor-icons/react';
import {type ReactNode, useCallback, useEffect} from 'react';

const MENTION_THIS_ROLE_DESCRIPTOR = msg({
	message: 'Mention this role?',
	comment: 'Mass-mention warning title when the role name is unavailable.',
});
const ENTER_DESCRIPTOR = msg({
	message: 'Enter',
	comment: 'Keyboard key label for confirming a mass-mention warning.',
});
const ESC_DESCRIPTOR = msg({
	message: 'Esc',
	comment: 'Keyboard key label for canceling a mass-mention warning.',
});

interface MentionEveryonePopoutProps {
	title: ReactNode;
	description: ReactNode;
	confirmLabel: ReactNode;
	onConfirm: () => void;
	onCancel: () => void;
}

export const getMentionTitle = (i18n: I18n, mentionType: MentionType, roleName?: string) => {
	if (mentionType === 'role') {
		if (roleName == null) {
			return i18n._(MENTION_THIS_ROLE_DESCRIPTOR);
		}
		const roleLabel = roleName;
		return (
			<Trans comment="Warning dialog title before sending a message that mentions every member with a role.">
				Mention {ph({roleLabel})}?
			</Trans>
		);
	}
	if (mentionType === '@everyone') {
		return (
			<Trans comment="Warning dialog title before sending an @everyone mention.">
				Mention {ph({mention: EVERYONE_MENTION})}?
			</Trans>
		);
	}
	return (
		<Trans comment="Warning dialog title before sending an @here mention.">
			Mention {ph({mention: HERE_MENTION})}?
		</Trans>
	);
};
export const getMentionDescription = (mentionType: MentionType, memberCount: number, roleName?: string) => {
	if (mentionType === 'role') {
		if (roleName == null) {
			return (
				<Trans>
					This will notify{' '}
					<strong data-flx="channel.mention-everyone-popout.get-mention-description.strong">
						<Plural
							value={memberCount}
							one="# member"
							other="# members"
							data-flx="channel.mention-everyone-popout.get-mention-description.plural"
						/>
					</strong>{' '}
					with this role in this channel. Are you sure you want to do this?
				</Trans>
			);
		}
		const roleLabel = roleName;
		return (
			<Trans comment="Warning text before notifying every member with a role in the current channel.">
				This will notify{' '}
				<strong data-flx="channel.mention-everyone-popout.get-mention-description.strong">
					<Plural
						value={memberCount}
						one="# member"
						other="# members"
						data-flx="channel.mention-everyone-popout.get-mention-description.plural--2"
					/>
				</strong>{' '}
				with the{' '}
				<span className={styles.roleName} data-flx="channel.mention-everyone-popout.get-mention-description.role-name">
					{ph({roleLabel})}
				</span>{' '}
				role in this channel. Are you sure you want to do this?
			</Trans>
		);
	}
	if (mentionType === '@everyone') {
		return (
			<Trans comment="Warning text before notifying every member in the current channel.">
				This will notify{' '}
				<strong data-flx="channel.mention-everyone-popout.get-mention-description.strong--2">
					<Plural
						value={memberCount}
						one="# member"
						other="# members"
						data-flx="channel.mention-everyone-popout.get-mention-description.plural--3"
					/>
				</strong>{' '}
				in this channel. Are you sure you want to do this?
			</Trans>
		);
	}
	return (
		<Trans comment="Warning text before notifying online members in the current channel with @here.">
			This will notify up to{' '}
			<strong data-flx="channel.mention-everyone-popout.get-mention-description.strong--3">
				<Plural
					value={memberCount}
					one="# online member"
					other="# online members"
					data-flx="channel.mention-everyone-popout.get-mention-description.plural--4"
				/>
			</strong>{' '}
			in this channel. Are you sure you want to do this?
		</Trans>
	);
};
export const getMentionConfirmLabel = () => (
	<Trans comment="Action label for confirming a mass mention that may notify many people.">Confirm</Trans>
);
export const getTokenWarningTitle = () => (
	<Trans comment="Warning title before sending a message that looks like it contains a Fluxer token.">
		Send this token?
	</Trans>
);
export const getTokenWarningDescription = (tokenKind: AuthTokenKind) => {
	if (tokenKind === 'bot') {
		return (
			<Trans comment="Warning text before sending a message that looks like it contains a Fluxer bot token.">
				This message looks like it contains a Fluxer bot token. Anyone who sees it could control your bot. Send it
				anyway?
			</Trans>
		);
	}
	if (tokenKind === 'oauth2') {
		return (
			<Trans comment="Warning text before sending a message that looks like it contains an access token that Fluxer gave to a third-party app.">
				This message looks like it contains a Fluxer app access token. Anyone who sees it could use your account through
				that app. Send it anyway?
			</Trans>
		);
	}
	return (
		<Trans comment="Warning text before sending a message that looks like it contains a Fluxer login token.">
			This message looks like it contains a Fluxer login token. Anyone who sees it could sign in as you. Send it anyway?
		</Trans>
	);
};
export const getTokenWarningConfirmLabel = () => (
	<Trans comment="Action label for sending a message that looks like it contains a Fluxer token.">Send anyway</Trans>
);
export const MentionEveryonePopout = ({
	title,
	description,
	confirmLabel,
	onConfirm,
	onCancel,
}: MentionEveryonePopoutProps) => {
	const {i18n} = useLingui();
	const handleKeyDown = useCallback(
		(event: KeyboardEvent) => {
			if (event.key === 'Escape') {
				event.preventDefault();
				event.stopImmediatePropagation();
				onCancel();
				return;
			}
			if (event.key === 'Enter') {
				if (isIMEComposing(event)) {
					return;
				}
				event.preventDefault();
				event.stopImmediatePropagation();
				onConfirm();
			}
		},
		[onCancel, onConfirm],
	);
	useEffect(() => {
		document.addEventListener('keydown', handleKeyDown, true);
		return () => document.removeEventListener('keydown', handleKeyDown, true);
	}, [handleKeyDown]);
	const enterKeySymbol = isMacPlatform() ? '↵' : i18n._(ENTER_DESCRIPTOR);
	const escapeKeyLabel = i18n._(ESC_DESCRIPTOR);
	return (
		<div
			className={styles.container}
			role="dialog"
			aria-modal="true"
			data-flx="channel.mention-everyone-popout.container"
		>
			<div className={styles.header} data-flx="channel.mention-everyone-popout.header">
				<WarningIcon
					size={remFromPx(20)}
					weight="fill"
					className={styles.warningIcon}
					data-flx="channel.mention-everyone-popout.warning-icon"
				/>
				<span className={styles.title} data-flx="channel.mention-everyone-popout.title">
					{title}
				</span>
			</div>
			<p className={styles.description} data-flx="channel.mention-everyone-popout.description">
				{description}
			</p>
			<div className={styles.keybinds} data-flx="channel.mention-everyone-popout.keybinds">
				<div className={styles.keybind} data-flx="channel.mention-everyone-popout.keybind">
					<kbd className={styles.keybindHint} data-flx="channel.mention-everyone-popout.keybind-hint">
						{escapeKeyLabel}
					</kbd>
					<span data-flx="channel.mention-everyone-popout.span">
						<Trans comment="Action label for dismissing a mass-mention warning.">Cancel</Trans>
					</span>
				</div>
				<div className={styles.keybind} data-flx="channel.mention-everyone-popout.keybind--2">
					<kbd className={styles.keybindHint} data-flx="channel.mention-everyone-popout.keybind-hint--2">
						{enterKeySymbol}
					</kbd>
					<span data-flx="channel.mention-everyone-popout.span--2">{confirmLabel}</span>
				</div>
			</div>
		</div>
	);
};
