// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import {useFormSubmit} from '@app/features/app/hooks/useFormSubmit';
import * as FavoriteItemCommands from '@app/features/favorites/commands/FavoriteItemCommands';
import {ADD_FROM_LINK_DESCRIPTOR} from '@app/features/favorites/components/FavoritesMessages';
import {filenameFromUrl} from '@app/features/favorites/utils/FavoriteAutofill';
import {CANCEL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {Form} from '@app/features/ui/components/form/Form';
import {Input} from '@app/features/ui/components/form/FormInput';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useForm} from 'react-hook-form';

const LINK_DESCRIPTOR = msg({
	message: 'Link',
	comment: 'Form field label for the address of a link to add to Favorites.',
});
const ADD_DESCRIPTOR = msg({
	message: 'Add',
	comment: 'Submit button in the dialog that adds a link to Favorites.',
});
const INVALID_LINK_DESCRIPTOR = msg({
	message: 'Enter a link that starts with http:// or https://.',
	comment: 'Error under the link field when the text is not a web address.',
});

interface FormInputs {
	url: string;
}

function parseLink(value: string): string | null {
	try {
		const url = new URL(value.trim());
		return url.protocol === 'http:' || url.protocol === 'https:' ? url.href : null;
	} catch {
		return null;
	}
}

const AddFavoriteLinkModal = observer(() => {
	const {i18n} = useLingui();
	const form = useForm<FormInputs>({defaultValues: {url: ''}});
	const onSubmit = async (data: FormInputs) => {
		const url = parseLink(data.url);
		if (url === null) {
			form.setError('url', {message: i18n._(INVALID_LINK_DESCRIPTOR)});
			return;
		}
		ModalCommands.pop();
		await FavoriteItemCommands.favorite(i18n, {
			type: 'url',
			url,
			proxyUrl: url,
			width: 0,
			height: 0,
			contentType: '',
			placeholder: null,
			name: filenameFromUrl(url) ?? '',
			nameGenerated: true,
			isGifv: false,
		});
	};
	const {handleSubmit} = useFormSubmit({form, onSubmit, defaultErrorField: 'url'});
	return (
		<Modal.Root size="small" centered data-flx="favorites.add-favorite-link-modal.modal-root">
			<Form
				form={form}
				onSubmit={handleSubmit}
				aria-label={i18n._(ADD_FROM_LINK_DESCRIPTOR)}
				data-flx="favorites.add-favorite-link-modal.form.submit"
			>
				<Modal.Header title={i18n._(ADD_FROM_LINK_DESCRIPTOR)} data-flx="favorites.add-favorite-link-modal.header" />
				<Modal.Content data-flx="favorites.add-favorite-link-modal.content">
					<Modal.ContentLayout data-flx="favorites.add-favorite-link-modal.content-layout">
						<Input
							{...form.register('url')}
							type="url"
							inputMode="url"
							autoComplete="off"
							autoFocus={true}
							required={true}
							label={i18n._(LINK_DESCRIPTOR)}
							error={form.formState.errors.url?.message}
							data-flx="favorites.add-favorite-link-modal.input"
						/>
					</Modal.ContentLayout>
				</Modal.Content>
				<Modal.Footer data-flx="favorites.add-favorite-link-modal.footer">
					<Button onClick={ModalCommands.pop} variant="secondary" data-flx="favorites.add-favorite-link-modal.cancel">
						{i18n._(CANCEL_DESCRIPTOR)}
					</Button>
					<Button
						type="submit"
						submitting={form.formState.isSubmitting}
						data-flx="favorites.add-favorite-link-modal.submit"
					>
						{i18n._(ADD_DESCRIPTOR)}
					</Button>
				</Modal.Footer>
			</Form>
		</Modal.Root>
	);
});

export function openAddFavoriteLink(): void {
	ModalCommands.push(ModalCommands.modal(() => <AddFavoriteLinkModal data-flx="favorites.add-favorite-link-modal" />));
}
