// SPDX-License-Identifier: AGPL-3.0-or-later

import {MaxBookmarksModal} from '@app/features/app/components/alerts/MaxBookmarksModal';
import {Endpoints} from '@app/features/app/constants/Endpoints';
import * as InboxCommands from '@app/features/inbox/commands/InboxCommands';
import {SavedMessageEntry, type SavedMessageEntryWire} from '@app/features/messaging/models/SavedMessageEntry';
import MessageReferences from '@app/features/messaging/state/MessageReferences';
import SavedMessageState from '@app/features/messaging/state/SavedMessageState';
import SavedMessages from '@app/features/messaging/state/SavedMessages';
import {http} from '@app/features/platform/transport/RestTransport';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {failureCode} from '@app/features/platform/utils/ResponseInspection';
import {loadThreadsForMessages} from '@app/features/threads/commands/ThreadCommands';
import ThreadGuilds from '@app/features/threads/state/ThreadGuilds';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import Users from '@app/features/user/state/Users';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {SAVED_MESSAGES_PAGE_SIZE} from '@fluxer/constants/src/LimitConstants';
import type {Message as WireMessage} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const ADDED_TO_BOOKMARKS_DESCRIPTOR = msg({
	message: 'Added to bookmarks',
	comment: 'Button or menu action label in the messaging commands. Keep it concise.',
});
const REMOVED_FROM_BOOKMARKS_DESCRIPTOR = msg({
	message: 'Removed from bookmarks',
	comment: 'Button or menu action label in the messaging commands. Keep it concise. Keep the tone plain and specific.',
});
const logger = new Logger('SavedMessages');

interface SaveMessageRequest {
	channel_id: string;
	message_id: string;
}

interface SavedMessagesFetchOptions {
	before?: string;
}

async function requestSavedMessages(options: SavedMessagesFetchOptions = {}): Promise<Array<SavedMessageEntryWire>> {
	const response = await http.get<Array<SavedMessageEntryWire>>(Endpoints.USER_SAVED_MESSAGES, {
		query: {limit: SAVED_MESSAGES_PAGE_SIZE, ...options},
	});
	return response.body ?? [];
}

function savedMessageEntries(data: Array<SavedMessageEntryWire>): Array<SavedMessageEntry> {
	return data.map(SavedMessageEntry.fromResponse);
}

function saveMessageRequest(channelId: string, messageId: string): SaveMessageRequest {
	return {
		channel_id: channelId,
		message_id: messageId,
	};
}

async function requestSavedMessageCreate(channelId: string, messageId: string): Promise<void> {
	await http.post(Endpoints.USER_SAVED_MESSAGES, {body: saveMessageRequest(channelId, messageId)});
}

async function requestSavedMessageRemove(messageId: string): Promise<void> {
	await http.delete(Endpoints.USER_SAVED_MESSAGE(messageId));
}

function showBookmarkToast(children: string): void {
	ToastCommands.createToast({
		type: 'success',
		children,
	});
}

function showMaxBookmarksModal(): boolean {
	const currentUser = Users.currentUser;
	if (!currentUser) {
		return false;
	}
	ModalCommands.push(
		modal(() => (
			<MaxBookmarksModal
				user={currentUser}
				data-flx="messaging.saved-message-commands.show-max-bookmarks-modal.max-bookmarks-modal"
			/>
		)),
	);
	return true;
}

async function runSavedMessagesFetch(
	label: string,
	append: boolean,
	options: SavedMessagesFetchOptions = {},
): Promise<Array<SavedMessageEntry>> {
	const requestId = SavedMessages.handleFetchPending();
	try {
		logger.debug(label);
		const data = await requestSavedMessages(options);
		const messages = data.flatMap((entry) => entry.message ?? []);
		if (ThreadGuilds.anyActive) {
			await loadThreadsForMessages(messages);
		}
		MessageReferences.handleMessagesFetchSuccess(messages);
		const entries = savedMessageEntries(data);
		SavedMessages.fetchSuccess(requestId, entries, append);
		logger.debug(`Successfully fetched ${entries.length} saved messages`);
		return entries;
	} catch (error) {
		SavedMessages.fetchError(requestId, append);
		logger.error(`${label} failed:`, error);
		throw error;
	}
}

export async function fetch(): Promise<Array<SavedMessageEntry>> {
	return runSavedMessagesFetch('Fetching saved messages', false);
}

export async function loadMore(): Promise<Array<SavedMessageEntry>> {
	const before = SavedMessages.getCursor();
	if (!before || !SavedMessages.getHasMore() || SavedMessages.getIsLoadingMore()) {
		return [];
	}
	return runSavedMessagesFetch(`Loading more saved messages before ${before}`, true, {before});
}

let loadingAll: Promise<void> | null = null;

export function ensureAllLoaded(): Promise<void> {
	if (SavedMessages.fetched && !SavedMessages.getHasMore()) return Promise.resolve();
	loadingAll ??= (async () => {
		try {
			while (!SavedMessages.fetched || SavedMessages.getHasMore()) {
				const entries = SavedMessages.fetched ? await loadMore() : await fetch();
				if (entries.length === 0) break;
			}
		} catch {
		} finally {
			loadingAll = null;
		}
	})();
	return loadingAll;
}

const savedStateRefreshes = new Map<string, Promise<void>>();

async function requestSavedState(channelId: string, messageId: string): Promise<void> {
	const asOf = SavedMessageState.beginRead();
	const response = await http.get<WireMessage>(Endpoints.CHANNEL_MESSAGE(channelId, messageId), {
		query: {with_saved: true},
	});
	if (response.body) SavedMessageState.takeMessage(asOf, response.body);
}

export function refreshSavedState(channelId: string, messageId: string): Promise<void> {
	const inFlight = savedStateRefreshes.get(messageId);
	if (inFlight) return inFlight;
	const refresh = requestSavedState(channelId, messageId).finally(() => savedStateRefreshes.delete(messageId));
	savedStateRefreshes.set(messageId, refresh);
	return refresh;
}

export function refreshSavedStateIfStale(channelId: string, messageId: string): void {
	if (!SavedMessageState.needsRefresh(messageId)) return;
	refreshSavedState(channelId, messageId).catch((error) => {
		logger.warn(`Failed to refresh saved state of message ${messageId}:`, error);
	});
}

export async function create(i18n: I18n, channelId: string, messageId: string): Promise<void> {
	const optimisticAsOf = SavedMessageState.setOptimistic(messageId, channelId, true);
	try {
		logger.debug(`Saving message ${messageId} from channel ${channelId}`);
		await requestSavedMessageCreate(channelId, messageId);
		showBookmarkToast(i18n._(ADDED_TO_BOOKMARKS_DESCRIPTOR));
		InboxCommands.revealBookmarksPopoutForFirstSave();
		logger.debug(`Successfully saved message ${messageId}`);
	} catch (error) {
		SavedMessageState.rollback(messageId, false, optimisticAsOf);
		logger.error(`Failed to save message ${messageId}:`, error);
		if (failureCode(error) === APIErrorCodes.MAX_BOOKMARKS) {
			if (showMaxBookmarksModal()) return;
		}
		throw error;
	}
}

export async function remove(i18n: I18n, messageId: string): Promise<void> {
	const optimisticAsOf = SavedMessageState.setOptimistic(messageId, null, false);
	try {
		SavedMessages.handleMessageDelete(messageId);
		logger.debug(`Removing message ${messageId} from saved messages`);
		await requestSavedMessageRemove(messageId);
		showBookmarkToast(i18n._(REMOVED_FROM_BOOKMARKS_DESCRIPTOR));
		logger.debug(`Successfully removed message ${messageId} from saved messages`);
	} catch (error) {
		SavedMessageState.rollback(messageId, true, optimisticAsOf);
		logger.error(`Failed to remove message ${messageId} from saved messages:`, error);
		throw error;
	}
}
