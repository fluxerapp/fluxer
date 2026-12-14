// SPDX-License-Identifier: AGPL-3.0-or-later

import * as FavoriteItemCommands from '@app/features/favorites/commands/FavoriteItemCommands';
import {favoriteKeptLine, favoriteMetaLine, formatAddedDate} from '@app/features/favorites/components/FavoriteDisplay';
import {
	ADDED_ON_DESCRIPTOR,
	ALT_TEXT_DESCRIPTOR,
	ALT_TEXT_PLACEHOLDER_DESCRIPTOR,
	JUMP_TO_MESSAGE_DESCRIPTOR,
	NAME_DESCRIPTOR,
	REMOVE_FROM_FAVORITES_DESCRIPTOR,
	TAGS_DESCRIPTOR,
	TAGS_PLACEHOLDER_DESCRIPTOR,
	UPLOAD_AGAIN_DESCRIPTOR,
} from '@app/features/favorites/components/FavoritesMessages';
import styles from '@app/features/favorites/components/FavoritesSettings.module.css';
import type {FavoriteItem} from '@app/features/favorites/models/FavoriteItem';
import FavoriteItems from '@app/features/favorites/state/FavoriteItems';
import FavoritesCopies from '@app/features/favorites/state/FavoritesCopies';
import {parseTags, sameTags} from '@app/features/favorites/utils/FavoriteTags';
import {goToMessage} from '@app/features/messaging/utils/MessageNavigator';
import {BottomSheet} from '@app/features/ui/bottom_sheet/BottomSheet';
import {Button} from '@app/features/ui/button/Button';
import {Input} from '@app/features/ui/components/form/FormInput';
import {
	FAVORITE_ALT_TEXT_MAX_LENGTH,
	FAVORITE_NAME_MAX_LENGTH,
} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';
import {useLingui} from '@lingui/react/macro';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {useEffect, useRef, useState} from 'react';

const SAVE_DELAY_MS = 600;

export type EditorFocus = {field: 'name' | 'tags'} | null;

interface Draft {
	name: string;
	tags: string;
	alt: string;
}

export const FavoriteItemEditor = observer(
	({item, focus, compact = false}: {item: FavoriteItem; focus: EditorFocus; compact?: boolean}) => {
		const {i18n} = useLingui();
		const [draft, setDraft] = useState<Draft>({
			name: item.name,
			tags: item.tags.join(', '),
			alt: item.altText ?? '',
		});
		const draftRef = useRef(draft);
		const timer = useRef<ReturnType<typeof setTimeout> | null>(null);
		const commitRef = useRef<() => void>(() => {});
		const nameRef = useRef<HTMLInputElement>(null);
		const tagsRef = useRef<HTMLInputElement>(null);
		const itemId = item.id;
		useEffect(() => {
			if (focus?.field === 'name') {
				nameRef.current?.focus();
				nameRef.current?.select();
			}
			if (focus?.field === 'tags') tagsRef.current?.focus();
		}, [focus]);
		useEffect(() => {
			const commit = () => {
				const current = FavoriteItems.get(itemId);
				if (!current) return;
				const next = draftRef.current;
				const name = next.name.trim();
				const tags = parseTags(next.tags);
				const alt = next.alt.trim();
				const changes: FavoriteItemCommands.FavoriteEdit = {};
				if (name && name !== current.name) changes.name = name;
				if (!sameTags(tags, current.tags)) changes.tags = tags;
				if ((alt || null) !== current.altText) changes.altText = alt || null;
				if (Object.keys(changes).length > 0) void FavoriteItemCommands.edit(i18n, current, changes);
			};
			commitRef.current = commit;
			return () => {
				if (timer.current === null) return;
				clearTimeout(timer.current);
				timer.current = null;
				commit();
			};
		}, [i18n, itemId]);
		const update = (patch: Partial<Draft>) => {
			const next = {...draftRef.current, ...patch};
			draftRef.current = next;
			setDraft(next);
			if (timer.current) clearTimeout(timer.current);
			timer.current = setTimeout(() => {
				timer.current = null;
				commitRef.current();
			}, SAVE_DELAY_MS);
		};
		const origin = item.sourceMessageLink;
		const added = formatAddedDate(item);
		const kept = favoriteKeptLine(i18n, item);
		return (
			<div className={clsx(styles.editor, compact && styles.editorCompact)} data-flx="favorites.settings.editor">
				<div className={styles.editorFields} data-flx="favorites.settings.editor.fields">
					<Input
						ref={nameRef}
						label={i18n._(NAME_DESCRIPTOR)}
						value={draft.name}
						maxLength={FAVORITE_NAME_MAX_LENGTH}
						onChange={(event) => update({name: event.target.value})}
						data-flx="favorites.settings.editor.name-input"
					/>
					<Input
						ref={tagsRef}
						label={i18n._(TAGS_DESCRIPTOR)}
						value={draft.tags}
						placeholder={i18n._(TAGS_PLACEHOLDER_DESCRIPTOR)}
						onChange={(event) => update({tags: event.target.value})}
						data-flx="favorites.settings.editor.tags-input"
					/>
					<div className={styles.editorWide} data-flx="favorites.settings.editor.alt">
						<Input
							label={i18n._(ALT_TEXT_DESCRIPTOR)}
							value={draft.alt}
							maxLength={FAVORITE_ALT_TEXT_MAX_LENGTH}
							placeholder={i18n._(ALT_TEXT_PLACEHOLDER_DESCRIPTOR)}
							onChange={(event) => update({alt: event.target.value})}
							data-flx="favorites.settings.editor.alt-input"
						/>
					</div>
					<div className={styles.editorFooter} data-flx="favorites.settings.editor.footer">
						<span className={styles.editorMeta} data-flx="favorites.settings.editor.meta">
							{compact && <span data-flx="favorites.settings.editor.meta.kind">{favoriteMetaLine(i18n, item)}</span>}
							<span data-flx="favorites.settings.editor.meta.added">{i18n._(ADDED_ON_DESCRIPTOR, {date: added})}</span>
							{kept && <span data-flx="favorites.settings.editor.meta.kept">{kept}</span>}
						</span>
						<span className={styles.editorActions} data-flx="favorites.settings.editor.actions">
							{origin && (
								<Button
									variant="secondary"
									small
									onClick={() => goToMessage(origin.channelId, origin.messageId)}
									data-flx="favorites.settings.editor.jump"
								>
									{i18n._(JUMP_TO_MESSAGE_DESCRIPTOR)}
								</Button>
							)}
							{item.copyExpired && !FavoritesCopies.sendsFromLocalCopy(item) && (
								<Button
									variant="secondary"
									small
									onClick={() => void FavoritesCopies.uploadAgain(item)}
									data-flx="favorites.settings.editor.upload-again"
								>
									{i18n._(UPLOAD_AGAIN_DESCRIPTOR)}
								</Button>
							)}
							<Button
								variant="danger"
								small
								onClick={() => void FavoriteItemCommands.unfavorite(i18n, item)}
								data-flx="favorites.settings.editor.remove"
							>
								{i18n._(REMOVE_FROM_FAVORITES_DESCRIPTOR)}
							</Button>
						</span>
					</div>
				</div>
			</div>
		);
	},
);

export const FavoriteEditorSheet = observer(
	({item, focus, onClose}: {item: FavoriteItem | null; focus: EditorFocus; onClose: () => void}) => (
		<BottomSheet
			isOpen={item !== null}
			onClose={onClose}
			title={item?.name}
			fitContent
			data-flx="favorites.favorite-editor-sheet.sheet"
		>
			{item && (
				<FavoriteItemEditor
					key={item.renderKey}
					item={item}
					focus={focus}
					compact
					data-flx="favorites.favorite-editor-sheet.editor"
				/>
			)}
		</BottomSheet>
	),
);
