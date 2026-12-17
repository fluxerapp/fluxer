// SPDX-License-Identifier: AGPL-3.0-or-later

import {Endpoints} from '@app/features/app/constants/Endpoints';
import * as InboxCommands from '@app/features/inbox/commands/InboxCommands';
import SavedMessageState from '@app/features/messaging/state/SavedMessageState';
import {http} from '@app/features/platform/transport/RestTransport';
import {Logger} from '@app/features/platform/utils/AppLogger';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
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
		throw error;
	}
}

export async function remove(i18n: I18n, messageId: string): Promise<void> {
	const optimisticAsOf = SavedMessageState.setOptimistic(messageId, null, false);
	try {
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
