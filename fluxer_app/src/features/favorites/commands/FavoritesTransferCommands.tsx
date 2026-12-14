// SPDX-License-Identifier: AGPL-3.0-or-later

import * as FavoriteItemCommands from '@app/features/favorites/commands/FavoriteItemCommands';
import {
	RESTORED_FILES_DESCRIPTOR,
	RESTORED_FILES_SENTENCE_DESCRIPTOR,
	TRANSFER_PREPARING_DESCRIPTOR,
	TRANSFER_PROGRESS_DESCRIPTOR,
	TRANSFER_RUNNING_DESCRIPTOR,
} from '@app/features/favorites/components/FavoritesMessages';
import {ToastWithAction} from '@app/features/favorites/components/FavoritesToast';
import type {FavoriteItem} from '@app/features/favorites/models/FavoriteItem';
import FavoritesCopies, {maxUploadBytes} from '@app/features/favorites/state/FavoritesCopies';
import type {ImportResult} from '@app/features/favorites/utils/FavoritesArchive';
import {
	FavoritesTransfer,
	FavoritesTransferCancelled,
	type TransferKind,
} from '@app/features/favorites/utils/FavoritesFiles';
import {favoriteTagLimit} from '@app/features/favorites/utils/FavoriteTags';
import {CANCEL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {downloadBlob} from '@app/features/platform/utils/DownloadFile';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {observer} from 'mobx-react-lite';

const EXPORTED_DESCRIPTOR = msg({
	message: '{count, plural, one {Exported # favorite} other {Exported # favorites}}',
	comment: 'Toast after an export of favorites finished.',
});
const EXPORTED_WITH_MISSING_DESCRIPTOR = msg({
	message:
		'{count, plural, one {Exported # favorite.} other {Exported # favorites.}} {missing, plural, one {# file was no longer available.} other {# files were no longer available.}}',
	comment: 'Toast after an export of favorites finished where some files could not be fetched.',
});
const EXPORT_FAILED_DESCRIPTOR = msg({
	message: "Couldn't export your favorites. Try again.",
	comment: 'Toast when building the favorites archive failed.',
});
const NOTHING_TO_EXPORT_DESCRIPTOR = msg({
	message: 'There are no favorites to export yet',
	comment: 'Toast when someone exports favorites but has none.',
});
const IMPORTED_DESCRIPTOR = msg({
	message: '{count, plural, one {Imported # favorite} other {Imported # favorites}}',
	comment: 'Toast after an import of favorites finished.',
});
const IMPORTED_SENTENCE_DESCRIPTOR = msg({
	message:
		'{added, plural, one {Imported # favorite.} other {Imported # favorites.}} {existing, plural, =0 {} one {# was already in your favorites.} other {# were already in your favorites.}}',
	comment: 'Part of a longer toast after an import of favorites finished.',
});
const NOTHING_NEW_DESCRIPTOR = msg({
	message:
		'{count, plural, one {Nothing new to import. It is already in your favorites.} other {Nothing new to import. All # are already in your favorites.}}',
	comment: 'Toast after an import of favorites where every item in the file was already a favorite.',
});
const IMPORT_SKIPPED_DESCRIPTOR = msg({
	message: "{count, plural, one {# item couldn't be added} other {# items couldn't be added}}",
	comment: 'Second toast after an import when some items in the archive were damaged or refused.',
});
const IMPORT_UNREADABLE_DESCRIPTOR = msg({
	message: "That file can't be read. Choose a Fluxer favorites archive (.zip) or a list of links (.txt).",
	comment: 'Toast when the chosen import file is not a favorites archive.',
});
const IMPORT_NEWER_DESCRIPTOR = msg({
	message: 'This archive was made by a newer version of Fluxer. Update the app and try again.',
	comment: 'Toast when the favorites archive has a newer format version.',
});
const EXPORT_CANCELLED_DESCRIPTOR = msg({
	message: 'Export cancelled',
	comment: 'Toast after someone cancelled an export of favorites.',
});
const IMPORT_CANCELLED_DESCRIPTOR = msg({
	message: 'Import cancelled',
	comment: 'Toast after someone cancelled an import of favorites.',
});
const IMPORT_CANCELLED_SENTENCE_DESCRIPTOR = msg({
	message: 'Import cancelled.',
	comment:
		'First sentence of a toast after someone cancelled an import of favorites, followed by how many were imported before that.',
});
const SENTENCE_JOIN_DESCRIPTOR = msg({
	message: '{first} {second}',
	comment: 'Joins two sentences in one toast. Leave out the space in languages that do not put one between sentences.',
});
const BUSY_DESCRIPTOR = msg({
	message: 'An export or import is still running. Try again when it finishes.',
	comment: 'Toast when an export or import is started while another one runs.',
});

const logger = new Logger('FavoritesTransfer');

interface TransferOptions {
	progressToast?: boolean;
}

const TransferProgress = observer(({i18n, kind}: {i18n: I18n; kind: TransferKind}) => {
	const total = FavoritesTransfer.kind === kind ? FavoritesTransfer.total : 0;
	return (
		<ToastWithAction
			label={
				total > 0
					? i18n._(TRANSFER_PROGRESS_DESCRIPTOR, {kind, done: FavoritesTransfer.done, total})
					: i18n._(TRANSFER_PREPARING_DESCRIPTOR, {kind})
			}
			spokenLabel={i18n._(TRANSFER_RUNNING_DESCRIPTOR, {kind})}
			action={i18n._(CANCEL_DESCRIPTOR)}
			data-flx="favorites.favorites-transfer-commands.transfer-progress.toast-with-action"
		/>
	);
});

function showProgressToast(i18n: I18n, kind: TransferKind): () => void {
	const toastId = ToastCommands.createToast({
		type: 'info',
		persistent: true,
		children: (
			<TransferProgress
				i18n={i18n}
				kind={kind}
				data-flx="favorites.favorites-transfer-commands.show-progress-toast.transfer-progress"
			/>
		),
		onClick: () => FavoritesTransfer.cancel(),
	});
	return () => ToastCommands.destroyToast(toastId);
}

function loadArchiveCode() {
	return import('@app/features/favorites/utils/FavoritesArchive');
}

export async function exportFavorites(
	i18n: I18n,
	items?: ReadonlyArray<FavoriteItem>,
	options: TransferOptions = {},
): Promise<void> {
	const signal = FavoritesTransfer.start('export');
	if (signal === null) {
		ToastCommands.error(i18n._(BUSY_DESCRIPTOR));
		return;
	}
	const hideProgress = options.progressToast ? showProgressToast(i18n, 'export') : null;
	try {
		const wires = items
			? items.filter((item) => !item.optimistic).map((item) => item.wire)
			: await FavoriteItemCommands.fetchAllWires();
		if (signal.aborted) throw new FavoritesTransferCancelled();
		if (wires.length === 0) {
			ToastCommands.createToast({type: 'info', children: i18n._(NOTHING_TO_EXPORT_DESCRIPTOR)});
			return;
		}
		FavoritesTransfer.setTotal(wires.length);
		const {archiveFileName, buildArchive} = await loadArchiveCode();
		const readLocal = FavoritesCopies.available ? FavoritesCopies.readLocal : null;
		const result = await buildArchive(wires, readLocal, signal);
		downloadBlob(result.archive, archiveFileName());
		ToastCommands.success(
			result.missingFiles > 0
				? i18n._(EXPORTED_WITH_MISSING_DESCRIPTOR, {count: result.exported, missing: result.missingFiles})
				: i18n._(EXPORTED_DESCRIPTOR, {count: result.exported}),
		);
	} catch (error) {
		if (error instanceof FavoritesTransferCancelled) {
			ToastCommands.success(i18n._(EXPORT_CANCELLED_DESCRIPTOR));
			return;
		}
		logger.error('Failed to export favorites:', error);
		ToastCommands.error(i18n._(EXPORT_FAILED_DESCRIPTOR));
	} finally {
		hideProgress?.();
		FavoritesTransfer.finish(signal);
	}
}

function importSummary(i18n: I18n, result: ImportResult): string {
	const hasSummary = !result.cancelled || result.added > 0;
	const hasRestored = result.restored > 0;
	if (!result.cancelled && result.alreadyHere === 0 && !hasRestored) {
		return i18n._(IMPORTED_DESCRIPTOR, {count: result.added});
	}
	if (result.cancelled && !hasSummary && !hasRestored) return i18n._(IMPORT_CANCELLED_DESCRIPTOR);
	if (!result.cancelled && result.added === 0 && result.alreadyHere === 0) {
		return i18n._(RESTORED_FILES_DESCRIPTOR, {count: result.restored});
	}
	const nothingNew = !result.cancelled && result.added === 0;
	return [
		result.cancelled ? i18n._(IMPORT_CANCELLED_SENTENCE_DESCRIPTOR) : '',
		nothingNew ? i18n._(NOTHING_NEW_DESCRIPTOR, {count: result.alreadyHere}) : '',
		hasSummary && !nothingNew
			? i18n._(IMPORTED_SENTENCE_DESCRIPTOR, {added: result.added, existing: result.alreadyHere}).trim()
			: '',
		hasRestored ? i18n._(RESTORED_FILES_SENTENCE_DESCRIPTOR, {count: result.restored}) : '',
	]
		.filter(Boolean)
		.reduce((first, second) => i18n._(SENTENCE_JOIN_DESCRIPTOR, {first, second}));
}

async function importFavoritesFile(i18n: I18n, file: File, options: TransferOptions = {}): Promise<void> {
	const signal = FavoritesTransfer.start('import');
	if (signal === null) {
		ToastCommands.error(i18n._(BUSY_DESCRIPTOR));
		return;
	}
	const hideProgress = options.progressToast ? showProgressToast(i18n, 'import') : null;
	let archiveCode: Awaited<ReturnType<typeof loadArchiveCode>> | null = null;
	try {
		archiveCode = await loadArchiveCode();
		const parsed = await archiveCode.readArchive(file, favoriteTagLimit());
		if (signal.aborted) throw new FavoritesTransferCancelled();
		FavoritesTransfer.setTotal(parsed.items.length);
		const result = await archiveCode.importArchive(parsed, {maxUploadBytes: maxUploadBytes(), i18n, signal});
		ToastCommands.success(importSummary(i18n, result));
		if (result.failed > 0) ToastCommands.error(i18n._(IMPORT_SKIPPED_DESCRIPTOR, {count: result.failed}));
	} catch (error) {
		if (error instanceof FavoritesTransferCancelled) {
			ToastCommands.success(i18n._(IMPORT_CANCELLED_DESCRIPTOR));
			return;
		}
		logger.error('Failed to import favorites:', error);
		ToastCommands.error(
			i18n._(
				archiveCode !== null && error instanceof archiveCode.FavoritesArchiveError && error.reason === 'newer_version'
					? IMPORT_NEWER_DESCRIPTOR
					: IMPORT_UNREADABLE_DESCRIPTOR,
			),
		);
	} finally {
		hideProgress?.();
		FavoritesTransfer.finish(signal);
	}
}

export function pickAndImportFavorites(i18n: I18n, options: TransferOptions = {}): void {
	const input = document.createElement('input');
	input.type = 'file';
	input.accept = '.zip,application/zip,.txt,text/plain';
	input.addEventListener(
		'change',
		() => {
			const file = input.files?.[0];
			if (file) void importFavoritesFile(i18n, file, options);
		},
		{once: true},
	);
	input.click();
}
