// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import * as AuthenticationCommands from '@app/features/auth/commands/AuthenticationCommands';
import styles from '@app/features/auth/components/modals/AccountDeleteModal.module.css';
import Accounts from '@app/features/auth/state/Accounts';
import {DELETE_ACCOUNT_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {failureCode} from '@app/features/platform/utils/ResponseInspection';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {TimelineList} from '@app/features/ui/timeline_list/TimelineList';
import * as UserCommands from '@app/features/user/commands/UserCommands';
import {formatUserSettingsPath} from '@app/features/user/components/settings_utils/SettingsConstants';
import * as FormUtils from '@app/lib/forms';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {Trans, useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useState} from 'react';

export const AccountDeleteModal = observer(() => {
	const {i18n} = useLingui();
	const [isSubmitting, setIsSubmitting] = useState(false);
	const privacyDashboardPath = formatUserSettingsPath(i18n, 'privacy_safety');
	const handleConfirm = async () => {
		const accountKey = Accounts.currentAccountKey;
		setIsSubmitting(true);
		try {
			await UserCommands.deleteAccount();
		} catch (error) {
			if (failureCode(error) !== APIErrorCodes.UNAUTHORIZED) {
				setIsSubmitting(false);
				FormUtils.pushApiErrorModal(i18n, error);
				return;
			}
		}
		if (accountKey !== null) await AuthenticationCommands.forgetDeletedAccount(accountKey);
	};
	return (
		<Modal.Root size="small" centered data-flx="auth.account-delete-modal.modal-root">
			<Modal.Header title={i18n._(DELETE_ACCOUNT_DESCRIPTOR)} data-flx="auth.account-delete-modal.modal-header" />
			<Modal.Content data-flx="auth.account-delete-modal.modal-content">
				<Modal.ContentLayout data-flx="auth.account-delete-modal.modal-content-layout">
					<Modal.Description className={styles.content} data-flx="auth.account-delete-modal.description">
						<p data-flx="auth.account-delete-modal.p">
							<Trans>
								Are you sure you want to delete your account? This action will schedule your account for permanent
								deletion.
							</Trans>
						</p>
						<section className={styles.infoSection} data-flx="auth.account-delete-modal.info">
							<h4 className={styles.infoHeading} data-flx="auth.account-delete-modal.info-heading">
								<Trans comment="Heading above the list of what happens when you delete your account.">
									Important information
								</Trans>
							</h4>
							<TimelineList
								items={[
									{key: 'cancel-window', content: <Trans>You can cancel the deletion process within 14 days</Trans>},
									{key: 'permanent', content: <Trans>After 14 days, your account will be permanently deleted</Trans>},
									{
										key: 'no-recovery',
										content: <Trans>Once deletion is processed, you cannot recover access to your account</Trans>,
									},
									{
										key: 'messages-stay',
										content: (
											<Trans>After your account is deleted, you will not be able to delete the messages you sent</Trans>
										),
									},
								]}
								data-flx="auth.account-delete-modal.info-list"
							/>
						</section>
						<p data-flx="auth.account-delete-modal.disclaimer">
							<Trans>
								If you want to export your data or delete your messages first, please visit {privacyDashboardPath}{' '}
								before proceeding.
							</Trans>
						</p>
					</Modal.Description>
				</Modal.ContentLayout>
			</Modal.Content>
			<Modal.Footer data-flx="auth.account-delete-modal.modal-footer">
				<Button onClick={ModalCommands.pop} variant="secondary" data-flx="auth.account-delete-modal.button.pop">
					<Trans>Cancel</Trans>
				</Button>
				<Button
					onClick={handleConfirm}
					submitting={isSubmitting}
					variant="danger"
					data-flx="auth.account-delete-modal.button.confirm"
				>
					{i18n._(DELETE_ACCOUNT_DESCRIPTOR)}
				</Button>
			</Modal.Footer>
		</Modal.Root>
	);
});
