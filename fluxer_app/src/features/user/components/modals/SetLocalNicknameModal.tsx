// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import {useCursorAtEnd} from '@app/features/app/hooks/useCursorAtEnd';
import {useFormSubmit} from '@app/features/app/hooks/useFormSubmit';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {Form} from '@app/features/ui/components/form/Form';
import {Input} from '@app/features/ui/components/form/FormInput';
import styles from '@app/features/user/components/modals/SetLocalNicknameModal.module.css';
import type {User} from '@app/features/user/models/User';
import LocalNicknames from '@app/features/user/state/LocalNicknames';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback} from 'react';
import {useForm} from 'react-hook-form';

const FORM_LABEL_DESCRIPTOR = msg({
	message: 'Set local nickname form',
	comment: 'Accessible label for the form used to set a desktop-local nickname.',
});
const MAX_LENGTH_DESCRIPTOR = msg({
	message: 'Nickname must not exceed 32 characters',
	comment: 'Validation error for a desktop-local nickname.',
});

interface FormInputs {
	nickname: string;
}

interface SetLocalNicknameModalProps {
	guildId: string;
	user: User;
}

export const SetLocalNicknameModal: React.FC<SetLocalNicknameModalProps> = observer(({guildId, user}) => {
	const {i18n} = useLingui();
	const form = useForm<FormInputs>({
		defaultValues: {nickname: LocalNicknames.get(user.id, guildId) ?? ''},
	});
	const inputRef = useCursorAtEnd<HTMLInputElement>();
	const onSubmit = useCallback(
		async ({nickname}: FormInputs) => {
			const normalized = nickname.trim();
			await LocalNicknames.set(guildId, user.id, normalized || null);
			ToastCommands.createToast({
				type: 'success',
				children: normalized ? <Trans>Nickname updated</Trans> : <Trans>Nickname cleared</Trans>,
			});
			ModalCommands.pop();
		},
		[guildId, user.id],
	);
	const {handleSubmit, isSubmitting} = useFormSubmit({form, onSubmit, defaultErrorField: 'nickname'});
	const nicknameField = form.register('nickname', {
		maxLength: {value: 32, message: i18n._(MAX_LENGTH_DESCRIPTOR)},
	});
	return (
		<Modal.Root size="small" centered data-flx="user.set-local-nickname-modal.modal-root">
			<Form
				form={form}
				onSubmit={handleSubmit}
				aria-label={i18n._(FORM_LABEL_DESCRIPTOR)}
				data-flx="user.set-local-nickname-modal.form"
			>
				<Modal.Header title={<Trans>Set Nickname</Trans>} data-flx="user.set-local-nickname-modal.header" />
				<Modal.Content data-flx="user.set-local-nickname-modal.content">
					<Modal.ContentLayout data-flx="user.set-local-nickname-modal.content-layout">
						<div className={styles.identityName} title={user.username} data-flx="user.set-local-nickname-modal.name">
							{user.displayName}
						</div>
						<Input
							{...nicknameField}
							ref={(element) => {
								nicknameField.ref(element);
								inputRef(element);
							}}
							autoFocus
							autoComplete="off"
							label={<Trans>Username</Trans>}
							placeholder={user.username}
							maxLength={32}
							error={form.formState.errors.nickname?.message}
							data-flx="user.set-local-nickname-modal.nickname-input"
						/>
					</Modal.ContentLayout>
				</Modal.Content>
				<Modal.Footer data-flx="user.set-local-nickname-modal.footer">
					<Button type="submit" submitting={isSubmitting} data-flx="user.set-local-nickname-modal.save">
						<Trans>Save</Trans>
					</Button>
				</Modal.Footer>
			</Form>
		</Modal.Root>
	);
});

