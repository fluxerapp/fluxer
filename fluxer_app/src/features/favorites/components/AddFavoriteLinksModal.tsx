// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import {useFormSubmit} from '@app/features/app/hooks/useFormSubmit';
import * as FavoriteItemCommands from '@app/features/favorites/commands/FavoriteItemCommands';
import {
	type LinkFailure,
	type LinkFailureReason,
	queueFavoriteLinks,
} from '@app/features/favorites/commands/FavoritesLinkCommands';
import styles from '@app/features/favorites/components/AddFavoriteLinksModal.module.css';
import {ADD_FROM_LINKS_DESCRIPTOR} from '@app/features/favorites/components/FavoritesMessages';
import {linkTarget, MAX_LINKS_PER_ADD, parseLinks} from '@app/features/favorites/utils/FavoriteLinks';
import {CANCEL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {Form} from '@app/features/ui/components/form/Form';
import {Textarea} from '@app/features/ui/components/form/FormInput';
import type {I18n, MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useMemo} from 'react';
import {useForm} from 'react-hook-form';

const LINKS_DESCRIPTOR = msg({
	message: 'Links',
	comment: 'Form field label for the web addresses to add to Favorites. People can paste one link or many.',
});
const LINKS_PLACEHOLDER_DESCRIPTOR = msg({
	message: 'Paste one or more links',
	comment:
		'Placeholder of the field where people paste links to add to Favorites. Links can be on separate lines or separated by spaces or commas.',
});
const LINK_COUNT_DESCRIPTOR = msg({
	message: '{count, plural, =0 {No links found} one {# link} other {# links}}',
	comment: 'Shown next to the Links label while typing, with how many web addresses were found in the text.',
});
const ADD_DESCRIPTOR = msg({
	message: 'Add',
	comment: 'Submit button in the dialog that adds links to Favorites.',
});
const INVALID_LINK_DESCRIPTOR = msg({
	message: 'Enter a link that starts with http:// or https://.',
	comment: 'Error under the links field when the text has no web address.',
});
const TOO_MANY_LINKS_DESCRIPTOR = msg({
	message: 'You can add up to {max, number} links at a time. Remove some and try again.',
	comment: 'Error under the links field when more links were pasted than can be added in one go. max is 100.',
});
const FAILED_INTRO_DESCRIPTOR = msg({
	message:
		"{count, plural, one {This link couldn't be added. Fix it or remove it, then try again.} other {These links couldn't be added. Fix them or remove them, then try again.}}",
	comment: 'Shown above the list of links that failed when the dialog for adding links to Favorites opens again.',
});
const FAILED_LIST_DESCRIPTOR = msg({
	message: "Links that couldn't be added",
	comment: 'Accessible label of the list of links that failed to be added to Favorites.',
});
const REASON_INVALID_DESCRIPTOR = msg({
	message: 'This is not a valid link.',
	comment: 'Reason under a link that could not be added to Favorites because the address is not valid.',
});
const REASON_UNSUPPORTED_DESCRIPTOR = msg({
	message: "Fluxer couldn't open this link.",
	comment: 'Reason under a link that could not be added to Favorites because the media behind it could not be loaded.',
});
const REASON_BLOCKED_DESCRIPTOR = msg({
	message: 'Blocked by our safety systems.',
	comment: 'Reason under a link that could not be added to Favorites because the safety systems flagged it.',
});
const REASON_FAILED_DESCRIPTOR = msg({
	message: 'Something went wrong. Try again.',
	comment: 'Reason under a link that could not be added to Favorites because of an error, such as a network problem.',
});

const REASON_DESCRIPTORS: Record<LinkFailureReason, MessageDescriptor> = {
	invalid: REASON_INVALID_DESCRIPTOR,
	unsupported: REASON_UNSUPPORTED_DESCRIPTOR,
	blocked: REASON_BLOCKED_DESCRIPTOR,
	failed: REASON_FAILED_DESCRIPTOR,
};

interface FormInputs {
	links: string;
}

interface AddFavoriteLinksModalProps {
	links: ReadonlyArray<string>;
	failures: ReadonlyArray<LinkFailure>;
}

const AddFavoriteLinksModal = observer(({links, failures}: AddFavoriteLinksModalProps) => {
	const {i18n} = useLingui();
	const form = useForm<FormInputs>({defaultValues: {links: links.join('\n')}});
	const text = form.watch('links');
	const parsed = useMemo(() => parseLinks(text), [text]);
	const tooMany = parsed.length > MAX_LINKS_PER_ADD;
	const pending = useMemo(() => {
		const present = new Set(parsed);
		return failures.filter((failure) => present.has(failure.url));
	}, [failures, parsed]);
	const onSubmit = async () => {
		if (parsed.length === 0) {
			form.setError('links', {message: i18n._(INVALID_LINK_DESCRIPTOR)});
			return;
		}
		if (tooMany) return;
		ModalCommands.pop();
		addFavoriteLinks(i18n, parsed);
	};
	const {handleSubmit} = useFormSubmit({form, onSubmit, defaultErrorField: 'links'});
	const error = tooMany
		? i18n._(TOO_MANY_LINKS_DESCRIPTOR, {max: MAX_LINKS_PER_ADD})
		: form.formState.errors.links?.message;
	return (
		<Modal.Root size="small" centered data-flx="favorites.add-favorite-links-modal.modal-root">
			<Form
				form={form}
				onSubmit={handleSubmit}
				aria-label={i18n._(ADD_FROM_LINKS_DESCRIPTOR)}
				data-flx="favorites.add-favorite-links-modal.form.submit"
			>
				<Modal.Header title={i18n._(ADD_FROM_LINKS_DESCRIPTOR)} data-flx="favorites.add-favorite-links-modal.header" />
				<Modal.Content data-flx="favorites.add-favorite-links-modal.content">
					<Modal.ContentLayout data-flx="favorites.add-favorite-links-modal.content-layout">
						<Textarea
							{...form.register('links', {onChange: () => form.clearErrors('links')})}
							value={text}
							inputMode="url"
							autoComplete="off"
							autoCapitalize="off"
							autoCorrect="off"
							spellCheck={false}
							autoFocus={true}
							minRows={4}
							maxRows={10}
							label={i18n._(LINKS_DESCRIPTOR)}
							placeholder={i18n._(LINKS_PLACEHOLDER_DESCRIPTOR)}
							actionButton={
								text.trim() === '' ? null : (
									<span className={styles.count} aria-live="polite" data-flx="favorites.add-favorite-links-modal.count">
										{i18n._(LINK_COUNT_DESCRIPTOR, {count: parsed.length})}
									</span>
								)
							}
							error={error}
							data-flx="favorites.add-favorite-links-modal.textarea"
						/>
						{pending.length > 0 && (
							<div className={styles.failures} data-flx="favorites.add-favorite-links-modal.failures">
								<p className={styles.failuresIntro} data-flx="favorites.add-favorite-links-modal.failures-intro">
									{i18n._(FAILED_INTRO_DESCRIPTOR, {count: pending.length})}
								</p>
								<ul
									className={styles.failureList}
									aria-label={i18n._(FAILED_LIST_DESCRIPTOR)}
									data-flx="favorites.add-favorite-links-modal.failure-list"
								>
									{pending.map((failure) => (
										<li
											key={failure.url}
											className={styles.failure}
											data-flx="favorites.add-favorite-links-modal.failure"
										>
											<span className={styles.failureUrl} data-flx="favorites.add-favorite-links-modal.failure-url">
												{failure.url}
											</span>
											<span
												className={styles.failureReason}
												data-flx="favorites.add-favorite-links-modal.failure-reason"
											>
												{i18n._(REASON_DESCRIPTORS[failure.reason])}
											</span>
										</li>
									))}
								</ul>
							</div>
						)}
					</Modal.ContentLayout>
				</Modal.Content>
				<Modal.Footer data-flx="favorites.add-favorite-links-modal.footer">
					<Button onClick={ModalCommands.pop} variant="secondary" data-flx="favorites.add-favorite-links-modal.cancel">
						{i18n._(CANCEL_DESCRIPTOR)}
					</Button>
					<Button
						type="submit"
						disabled={tooMany}
						submitting={form.formState.isSubmitting}
						data-flx="favorites.add-favorite-links-modal.submit"
					>
						{i18n._(ADD_DESCRIPTOR)}
					</Button>
				</Modal.Footer>
			</Form>
		</Modal.Root>
	);
});

function openWithLinks(links: ReadonlyArray<string>, failures: ReadonlyArray<LinkFailure> = []): void {
	ModalCommands.push(
		ModalCommands.modal(() => (
			<AddFavoriteLinksModal links={links} failures={failures} data-flx="favorites.add-favorite-links-modal" />
		)),
	);
}

export function openAddFavoriteLinks(): void {
	openWithLinks([]);
}

export function addFavoriteLinks(i18n: I18n, links: ReadonlyArray<string>): void {
	if (links.length === 1) {
		void FavoriteItemCommands.favorite(i18n, linkTarget(links[0]!));
		return;
	}
	if (links.length > MAX_LINKS_PER_ADD) {
		openWithLinks(links);
		return;
	}
	queueFavoriteLinks(i18n, links, (failures) =>
		openWithLinks(
			failures.map((failure) => failure.url),
			failures,
		),
	);
}
