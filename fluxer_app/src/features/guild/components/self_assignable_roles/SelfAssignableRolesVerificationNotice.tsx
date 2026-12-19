// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoles.module.css';
import {VerificationFailureReason, type VerificationStatus} from '@app/features/guild/state/GuildVerification';
import {Button} from '@app/features/ui/button/Button';
import {WarningAlert} from '@app/features/ui/warning_alert/WarningAlert';
import {type AccountGate, useAccountGateAction} from '@app/features/user/utils/AccountGatePresentation';
import {getFormattedShortDate, getFormattedTime} from '@app/features/user/utils/DateFormatting';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useState} from 'react';

const CANT_PICK_ROLES_YET_DESCRIPTOR = msg({
	message: "You can't pick roles yet",
	comment:
		"Title of the notice on the Roles page when the member doesn't meet the community's verification level yet. The roles are shown but can't be picked.",
});
const ACCOUNT_TOO_NEW_DESCRIPTOR = msg({
	message: 'Your account is too new to pick roles in this community.',
	comment:
		'Notice on the Roles page when the community requires accounts to be a few minutes old. A sentence after it says when the member can pick roles.',
});
const NOT_MEMBER_LONG_ENOUGH_DESCRIPTOR = msg({
	message: "You haven't been a member of this community long enough to pick roles.",
	comment:
		'Notice on the Roles page when the community requires members to have joined a few minutes ago. A sentence after it says when the member can pick roles.',
});
const TIMED_OUT_DESCRIPTOR = msg({
	message: "You're timed out in this community.",
	comment:
		'Notice on the Roles page when a moderator has timed out the member. A sentence after it says when the timeout ends.',
});
const FINISH_ACCOUNT_DESCRIPTOR = msg({
	message: 'Finish setting up your account to pick roles in this community.',
	comment:
		'Notice on the Roles page when the community requires a finished account. A button next to it starts the missing step, such as adding or confirming an email.',
});

const PICK_IN_MINUTES_DESCRIPTOR = msg({
	message: '{minutes, plural, one {You can pick roles in # minute.} other {You can pick roles in # minutes.}}',
	comment:
		'Sentence after the notice text on the Roles page when the member has to wait less than an hour before picking roles. {minutes} is the wait in whole minutes, rounded up, and goes down as time passes.',
});
const PICK_IN_UNDER_A_MINUTE_DESCRIPTOR = msg({
	message: 'You can pick roles in less than a minute.',
	comment: 'Sentence after the notice text on the Roles page when the member can pick roles within the next minute.',
});
const PICK_AGAIN_AT_DESCRIPTOR = msg({
	message: 'You can pick roles again on {date} at {time}.',
	comment:
		'Sentence after the notice text on the Roles page when the member has to wait an hour or more before picking roles, for example during a timeout. {date} is a short date such as Dec 24, and {time} is a time of day such as 14:00.',
});
const CAN_STILL_REMOVE_DESCRIPTOR = msg({
	message: 'You can still remove roles you have.',
	comment:
		"Line in the notice on the Roles page when the member can't pick roles yet but already has some roles from the page. Removing them still works.",
});

const MINUTE_MS = 60_000;
const HOUR_MS = 60 * MINUTE_MS;

function VerificationWait({endsAt}: {readonly endsAt: number}) {
	const {i18n} = useLingui();
	const [now, setNow] = useState(() => Date.now());
	const remaining = Math.max(0, endsAt - now);
	useEffect(() => {
		if (remaining <= 0 || remaining >= HOUR_MS) return;
		const untilNextStep = remaining <= MINUTE_MS ? remaining : remaining % MINUTE_MS || MINUTE_MS;
		const timer = window.setTimeout(() => setNow(Date.now()), untilNextStep);
		return () => window.clearTimeout(timer);
	}, [now, remaining]);
	if (remaining <= 0) return null;
	if (remaining >= HOUR_MS) {
		return i18n._(PICK_AGAIN_AT_DESCRIPTOR, {date: getFormattedShortDate(endsAt), time: getFormattedTime(endsAt)});
	}
	if (remaining <= MINUTE_MS) return i18n._(PICK_IN_UNDER_A_MINUTE_DESCRIPTOR);
	return i18n._(PICK_IN_MINUTES_DESCRIPTOR, {minutes: Math.ceil(remaining / MINUTE_MS)});
}

const AccountGateNoticeAction: React.FC<{readonly gate: AccountGate}> = observer(function AccountGateNoticeAction({
	gate,
}) {
	const action = useAccountGateAction(gate);
	return (
		<Button
			variant="secondary"
			small={true}
			submitting={action.submitting}
			onClick={() => {
				if (!action.submitting) action.onClick();
			}}
			data-flx="guild.self-assignable-roles.self-assignable-roles-verification-notice.account-gate-action"
		>
			{action.text}
		</Button>
	);
});

interface SelfAssignableRolesVerificationNoticeProps {
	readonly status: VerificationStatus;
	readonly holdsRoles: boolean;
	readonly id: string;
}

export const SelfAssignableRolesVerificationNotice: React.FC<SelfAssignableRolesVerificationNoticeProps> = observer(
	function SelfAssignableRolesVerificationNotice({status, holdsRoles, id}) {
		const {i18n} = useLingui();
		if (status.canAccess) return null;
		let description: string;
		let actions: React.ReactNode = null;
		switch (status.reason) {
			case VerificationFailureReason.ACCOUNT_TOO_NEW:
				description = i18n._(ACCOUNT_TOO_NEW_DESCRIPTOR);
				break;
			case VerificationFailureReason.NOT_MEMBER_LONG_ENOUGH:
				description = i18n._(NOT_MEMBER_LONG_ENOUGH_DESCRIPTOR);
				break;
			case VerificationFailureReason.TIMED_OUT:
				description = i18n._(TIMED_OUT_DESCRIPTOR);
				break;
			default:
				description = i18n._(FINISH_ACCOUNT_DESCRIPTOR);
				if (status.accountGate)
					actions = (
						<AccountGateNoticeAction
							gate={status.accountGate}
							data-flx="guild.self-assignable-roles.self-assignable-roles-verification-notice.account-gate"
						/>
					);
		}
		return (
			<div
				id={id}
				className={styles.verificationNotice}
				data-flx="guild.self-assignable-roles.self-assignable-roles-verification-notice.verification-notice"
			>
				<WarningAlert
					title={i18n._(CANT_PICK_ROLES_YET_DESCRIPTOR)}
					actions={actions ?? undefined}
					data-flx="guild.self-assignable-roles.self-assignable-roles-verification-notice.notice"
				>
					{description}
					{!actions && status.verificationEndsAt != null && (
						<>
							{' '}
							<VerificationWait
								endsAt={status.verificationEndsAt}
								data-flx="guild.self-assignable-roles.self-assignable-roles-verification-notice.wait"
							/>
						</>
					)}
					{holdsRoles && (
						<span data-flx="guild.self-assignable-roles.self-assignable-roles-verification-notice.can-still-remove">
							{` ${i18n._(CAN_STILL_REMOVE_DESCRIPTOR)}`}
						</span>
					)}
				</WarningAlert>
			</div>
		);
	},
);
