// SPDX-License-Identifier: AGPL-3.0-or-later

import {showGenericErrorModal} from '@app/features/app/components/alerts/GenericErrorModalCommands';
import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as AccountTierCommands from '@app/features/user/commands/AccountTierCommands';
import styles from '@app/features/user/components/modals/tabs/privacy_safety_tab/SensitiveContentTab.module.css';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import type React from 'react';
import {useCallback} from 'react';

const logger = new Logger('AgeRangeSection');

const AGE_RANGE_LABEL_DESCRIPTOR = msg({
	message: 'Images and videos in 18+ channels show without the blur',
	comment:
		'Label in the sensitive content settings, shown when the Fluxer app for iPhone, iPad or Android sent the age on the Apple or Google account and it says the person is an adult.',
});
const AGE_RANGE_DESCRIPTION_DESCRIPTOR = msg({
	message:
		"The Fluxer app sent us the age on your Apple or Google account, and it says you're an adult, so you don't have to click each image or video to show it. This doesn't change your date of birth.",
	comment:
		'Helper text under "Images and videos in 18+ channels show without the blur" in the sensitive content settings.',
});
const REMOVE_AGE_RANGE_TITLE_DESCRIPTOR = msg({
	message: 'Remove the age we got from Apple or Google?',
	comment:
		'Title of the dialog shown before removing the age that the Fluxer app for iPhone, iPad or Android sent from the Apple or Google account.',
});
const REMOVE_AGE_RANGE_BODY_DESCRIPTOR = msg({
	message:
		'We delete what your Apple or Google account shared, the time we got it and the App Attest keys for your Apple devices. Images and videos in 18+ channels may start blurred again, and you can still click one to show it. The Fluxer app may send the age again later if your Apple or Google account still shares it with Fluxer.',
	comment:
		'Body of the dialog shown before removing the age that the Fluxer app for iPhone, iPad or Android sent from the Apple or Google account. App Attest is an Apple product name and stays in English.',
});
const REMOVE_DESCRIPTOR = msg({
	message: 'Remove',
	comment:
		'Button in the sensitive content settings, and in its dialog, that removes the age the Fluxer app sent from the Apple or Google account.',
});
const REMOVE_AGE_RANGE_FAILED_DESCRIPTOR = msg({
	message: "We couldn't remove the age we got from Apple or Google. Please try again.",
	comment: 'Error shown when removing the age from the Apple or Google account fails.',
});

export const AgeRangeSection: React.FC = () => {
	const {i18n} = useLingui();
	const handleRemove = useCallback(() => {
		ModalCommands.push(
			modal(() => (
				<ConfirmModal
					title={i18n._(REMOVE_AGE_RANGE_TITLE_DESCRIPTOR)}
					description={i18n._(REMOVE_AGE_RANGE_BODY_DESCRIPTOR)}
					primaryText={i18n._(REMOVE_DESCRIPTOR)}
					primaryVariant="danger"
					onPrimary={async () => {
						try {
							await AccountTierCommands.removeAgeRange();
						} catch (error) {
							logger.error('Failed to remove age range', error);
							showGenericErrorModal({
								message: () => i18n._(REMOVE_AGE_RANGE_FAILED_DESCRIPTOR),
								dataFlx: 'user.privacy-safety-tab.age-range-section.remove-error-modal',
							});
						}
					}}
					data-flx="user.privacy-safety-tab.age-range-section.remove-confirm-modal"
				/>
			)),
		);
	}, [i18n]);
	return (
		<div className={styles.row} data-flx="user.privacy-safety-tab.age-range-section.row">
			<div className={styles.text} data-flx="user.privacy-safety-tab.age-range-section.text">
				<span className={styles.label} data-flx="user.privacy-safety-tab.age-range-section.label">
					{i18n._(AGE_RANGE_LABEL_DESCRIPTOR)}
				</span>
				<span className={styles.description} data-flx="user.privacy-safety-tab.age-range-section.description">
					{i18n._(AGE_RANGE_DESCRIPTION_DESCRIPTOR)}
				</span>
			</div>
			<Button
				variant="secondary"
				small={true}
				onClick={handleRemove}
				data-flx="user.privacy-safety-tab.age-range-section.button.remove"
			>
				{i18n._(REMOVE_DESCRIPTOR)}
			</Button>
		</div>
	);
};
