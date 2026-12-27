// SPDX-License-Identifier: AGPL-3.0-or-later

import {LogoutModal} from '@app/features/app/components/dialogs/components/LogoutModal';
import * as Modal from '@app/features/app/components/dialogs/Modal';
import {ExternalLink} from '@app/features/app/components/shared/ExternalLink';
import {HelpCenterArticleSlug} from '@app/features/app/config/HelpCenterConstants';
import KeybindManager from '@app/features/app/keybindings/KeybindManager';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import * as AuthenticationCommands from '@app/features/auth/commands/AuthenticationCommands';
import styles from '@app/features/auth/components/date_of_birth/DateOfBirthGate.module.css';
import sharedStyles from '@app/features/auth/flow/AuthPageStyles.module.css';
import {
	CHECK_YOUR_DATE_OF_BIRTH_DESCRIPTOR,
	DateOfBirthField,
	ENTER_YOUR_DATE_OF_BIRTH_DESCRIPTOR,
} from '@app/features/auth/flow/DateOfBirthField';
import {DateOfBirthReadback} from '@app/features/auth/flow/DateOfBirthReadback';
import {isPlausibleDateOfBirthInput, readBackDateOfBirth} from '@app/features/auth/flow/DateOfBirthRules';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {getAuthErrorMessage} from '@app/features/auth/hooks/useAuthForm';
import {markAgeBlocked} from '@app/features/auth/state/AccountEntryStorage';
import {setDateOfBirthStepOpen, takePendingSignUpDateOfBirth} from '@app/features/auth/state/DateOfBirthStep';
import {openGuildWhenAvailable} from '@app/features/guild/commands/GuildVisitCommands';
import {CONTINUE_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {failureCode} from '@app/features/platform/utils/ResponseInspection';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import ModalState from '@app/features/ui/state/Modal';
import * as HelpCenterUtils from '@app/features/ui/utils/HelpCenterUtils';
import {
	ModalStackContext,
	type ModalStackContextValue,
	UNSTACKED_MODAL_CONTEXT,
} from '@app/features/ui/utils/ModalStackContext';
import * as AccountTierCommands from '@app/features/user/commands/AccountTierCommands';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {type FormEvent, useEffect, useLayoutEffect, useRef, useState} from 'react';

const BEHIND_STACKED_MODAL_PLACEMENT: ModalStackContextValue = {...UNSTACKED_MODAL_CONTEXT, isTopmost: false};

const DATE_OF_BIRTH_TITLE_DESCRIPTOR = msg({
	message: 'When is your birthday?',
	comment: 'Heading of the date of birth step that everyone completes once before using the app.',
});
const DATE_OF_BIRTH_TEXT_DESCRIPTOR = msg({
	message:
		"{productName} only asks for your date of birth, never for ID or a face scan. It's used to apply the minimum age for your country and to decide which mature content you can see, and it isn't shown to anyone. You can't change it later, so please make sure it's right.",
	comment:
		'Text under the date of birth heading. productName is the app name. It says the app never asks for ID or a face scan, what the date is used for, and that it cannot be changed once entered.',
});
const DATE_OF_BIRTH_WHY_DESCRIPTOR = msg({
	message: 'Why we ask',
	comment: 'Link after the date of birth text that opens the help article about why the app asks for a date of birth.',
});
const SKIP_DESCRIPTOR = msg({
	message: 'Skip',
	comment:
		'Button on the date of birth step, shown only when the instance lets people skip it. Closes the step without a date of birth, and it is not shown again.',
});
const SIGN_OUT_DESCRIPTOR = msg({
	message: 'Sign out',
	comment: 'Quiet text button on the date of birth step that signs out instead.',
});

function ignoreDismiss(): void {}

function formatDateOfBirth(year: string, month: string, day: string): string | null {
	if (!isPlausibleDateOfBirthInput(year, month, day)) return null;
	return `${year.padStart(4, '0')}-${month.padStart(2, '0')}-${day.padStart(2, '0')}`;
}

export const DateOfBirthGate = observer(({skippable}: {skippable: boolean}) => {
	const {i18n} = useLingui();
	const titleRef = useRef<HTMLHeadingElement | null>(null);
	useEffect(() => {
		setDateOfBirthStepOpen(true);
		return () => setDateOfBirthStepOpen(false);
	}, []);
	useLayoutEffect(() => {
		KeybindManager.suspend();
		return () => KeybindManager.resume();
	}, []);
	const [pendingDateOfBirth] = useState(() => takePendingSignUpDateOfBirth());
	const [month, setMonth] = useState(() =>
		pendingDateOfBirth === null ? '' : String(Number(pendingDateOfBirth.slice(5, 7))),
	);
	const [day, setDay] = useState(() =>
		pendingDateOfBirth === null ? '' : String(Number(pendingDateOfBirth.slice(8, 10))),
	);
	const [year, setYear] = useState(() => (pendingDateOfBirth === null ? '' : pendingDateOfBirth.slice(0, 4)));
	const [applyingPending, setApplyingPending] = useState(pendingDateOfBirth !== null);
	const [submitting, setSubmitting] = useState(false);
	const [skipping, setSkipping] = useState(false);
	const [error, setError] = useState<string | null>(null);
	const [confirming, setConfirming] = useState(false);
	const fieldsRef = useRef<HTMLDivElement | null>(null);
	const dateOfBirth = formatDateOfBirth(year, month, day);
	const readback = readBackDateOfBirth(year, month, day, getFormattingLocale());
	const focusFirstField = () => fieldsRef.current?.querySelector<HTMLElement>('input')?.focus();
	const editDate = () => {
		setConfirming(false);
		window.requestAnimationFrame(focusFirstField);
	};
	const handleSkip = async () => {
		if (submitting || skipping) return;
		setSkipping(true);
		setError(null);
		try {
			const entry = await AccountTierCommands.skipDateOfBirth();
			if (entry !== null) {
				void openGuildWhenAvailable(entry.guild_id);
			}
		} catch (caught) {
			setError(getAuthErrorMessage(caught, i18n));
		} finally {
			setSkipping(false);
		}
	};
	useEffect(() => {
		if (pendingDateOfBirth === null) return;
		let cancelled = false;
		AccountTierCommands.setDateOfBirth(pendingDateOfBirth)
			.then((entry) => {
				if (entry !== null) void openGuildWhenAvailable(entry.guild_id);
			})
			.catch((caught: unknown) => {
				if (failureCode(caught) === APIErrorCodes.ACCOUNT_BELOW_MINIMUM_AGE) {
					markAgeBlocked({accountRemoved: true});
					void AuthenticationCommands.logout({notifyServer: false});
					return;
				}
				if (cancelled) return;
				setError(getAuthErrorMessage(caught, i18n));
				setApplyingPending(false);
			});
		return () => {
			cancelled = true;
		};
	}, [i18n, pendingDateOfBirth]);
	const handleSubmit = async (event: FormEvent<HTMLFormElement>) => {
		event.preventDefault();
		if (submitting || skipping) return;
		if (dateOfBirth === null) {
			setError(
				i18n._(year && month && day ? CHECK_YOUR_DATE_OF_BIRTH_DESCRIPTOR : ENTER_YOUR_DATE_OF_BIRTH_DESCRIPTOR),
			);
			focusFirstField();
			return;
		}
		if (!confirming) {
			setError(null);
			setConfirming(true);
			return;
		}
		setSubmitting(true);
		setError(null);
		try {
			const entry = await AccountTierCommands.setDateOfBirth(dateOfBirth);
			if (entry !== null) {
				void openGuildWhenAvailable(entry.guild_id);
			}
		} catch (caught) {
			if (failureCode(caught) === APIErrorCodes.ACCOUNT_BELOW_MINIMUM_AGE) {
				markAgeBlocked({accountRemoved: true});
				void AuthenticationCommands.logout({notifyServer: false});
				return;
			}
			setError(getAuthErrorMessage(caught, i18n));
			setConfirming(false);
		} finally {
			setSubmitting(false);
		}
	};
	if (applyingPending) return null;
	const title = i18n._(DATE_OF_BIRTH_TITLE_DESCRIPTOR);
	const whyUrl = HelpCenterUtils.getURL(HelpCenterArticleSlug.WhyDateOfBirth);
	const stackPlacement = ModalState.hasModalOpen() ? BEHIND_STACKED_MODAL_PLACEMENT : UNSTACKED_MODAL_CONTEXT;
	return (
		<ModalStackContext.Provider value={stackPlacement}>
			<Modal.Root
				size="small"
				centered
				backdropTone="strong"
				disableHistoryManagement
				onClose={ignoreDismiss}
				initialFocusRef={titleRef}
				data-flx="auth.date-of-birth-gate"
			>
				<Modal.ScreenReaderLabel text={title} data-flx="auth.date-of-birth-gate.screen-reader-label" />
				<Modal.Content padding="none" data-flx="auth.date-of-birth-gate.content">
					<form className={styles.form} onSubmit={handleSubmit} data-flx="auth.date-of-birth-gate.form">
						<h1
							ref={titleRef}
							className={styles.title}
							dir="auto"
							tabIndex={-1}
							data-flx="auth.date-of-birth-gate.title"
						>
							{title}
						</h1>
						<p className={styles.description} dir="auto" data-flx="auth.date-of-birth-gate.description">
							{i18n._(DATE_OF_BIRTH_TEXT_DESCRIPTOR, {productName: RuntimeConfig.productName})}
							{whyUrl && (
								<>
									{' '}
									<ExternalLink href={whyUrl} data-flx="auth.date-of-birth-gate.why-link">
										{i18n._(DATE_OF_BIRTH_WHY_DESCRIPTOR)}
									</ExternalLink>
								</>
							)}
						</p>
						<div ref={fieldsRef} hidden={confirming} data-flx="auth.date-of-birth-gate.fields">
							<DateOfBirthField
								selectedMonth={month}
								selectedDay={day}
								selectedYear={year}
								onMonthChange={(value) => {
									setError(null);
									setMonth(value);
								}}
								onDayChange={(value) => {
									setError(null);
									setDay(value);
								}}
								onYearChange={(value) => {
									setError(null);
									setYear(value);
								}}
								error={error ?? undefined}
								data-flx="auth.date-of-birth-gate.date-of-birth-field"
							/>
						</div>
						{confirming && readback !== null ? (
							<DateOfBirthReadback
								value={readback}
								submitting={submitting}
								confirmType="submit"
								onChange={editDate}
								data-flx="auth.date-of-birth-gate.readback"
							/>
						) : (
							<Button
								type="submit"
								fitContainer
								className={sharedStyles.authAction}
								disabled={skipping}
								data-flx="auth.date-of-birth-gate.button.submit"
							>
								{i18n._(CONTINUE_DESCRIPTOR)}
							</Button>
						)}
						{skippable && (
							<Button
								variant="secondary"
								fitContainer
								submitting={skipping}
								disabled={submitting}
								onClick={() => void handleSkip()}
								data-flx="auth.date-of-birth-gate.button.skip"
							>
								{i18n._(SKIP_DESCRIPTOR)}
							</Button>
						)}
						<div className={styles.footer} data-flx="auth.date-of-birth-gate.footer">
							<QuietButton
								onClick={() =>
									ModalCommands.push(modal(() => <LogoutModal data-flx="auth.date-of-birth-gate.logout-modal" />))
								}
								data-flx="auth.date-of-birth-gate.button.sign-out"
							>
								{i18n._(SIGN_OUT_DESCRIPTOR)}
							</QuietButton>
						</div>
					</form>
				</Modal.Content>
			</Modal.Root>
		</ModalStackContext.Provider>
	);
});
