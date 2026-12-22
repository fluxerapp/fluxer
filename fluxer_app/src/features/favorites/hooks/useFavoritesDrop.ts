// SPDX-License-Identifier: AGPL-3.0-or-later

import {uploadFavoriteFiles} from '@app/features/favorites/commands/FavoritesUploadCommands';
import {addFavoriteLinks} from '@app/features/favorites/components/AddFavoriteLinksModal';
import {parseLinks} from '@app/features/favorites/utils/FavoriteLinks';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import type React from 'react';
import {useEffect, useState} from 'react';

const NO_LINKS_DESCRIPTOR = msg({
	message: 'There are no links in that text',
	comment: 'Toast when someone drops text on Favorites that has no web address in it.',
});

export type FavoritesDropKind = 'files' | 'links';

const zones = new Set<HTMLElement>();
let dragFromZone = false;

function dropKind(event: DragEvent): FavoritesDropKind | null {
	const types = event.dataTransfer?.types;
	if (!types) return null;
	if (types.includes('Files')) return 'files';
	if (dragFromZone) return null;
	if (types.includes('text/uri-list') || types.includes('text/plain')) return 'links';
	return null;
}

function isOver(zone: HTMLElement, event: DragEvent): boolean {
	const rect = zone.getBoundingClientRect();
	return (
		rect.width > 0 &&
		event.clientX >= rect.left &&
		event.clientX <= rect.right &&
		event.clientY >= rect.top &&
		event.clientY <= rect.bottom
	);
}

export function isOverFavoritesDropZone(event: DragEvent): boolean {
	if (!event.dataTransfer?.types?.includes('Files')) return false;
	for (const zone of zones) if (isOver(zone, event)) return true;
	return false;
}

function droppedText(transfer: DataTransfer): string {
	return transfer.getData('text/uri-list') || transfer.getData('text/plain');
}

export function useFavoritesDrop(ref: React.RefObject<HTMLElement | null>, enabled = true): FavoritesDropKind | null {
	const {i18n} = useLingui();
	const [dragging, setDragging] = useState<FavoritesDropKind | null>(null);
	useEffect(() => {
		const zone = ref.current;
		if (!enabled || !zone) return;
		zones.add(zone);
		const onDragStart = () => {
			dragFromZone = true;
		};
		const onDragOver = (event: DragEvent) => {
			const kind = dropKind(event);
			if (kind === null) return;
			const over = isOver(zone, event);
			if (over) {
				event.preventDefault();
				if (event.dataTransfer) event.dataTransfer.dropEffect = 'copy';
			}
			setDragging(over ? kind : null);
		};
		const onDragLeave = (event: DragEvent) => {
			if (event.relatedTarget === null || !isOver(zone, event)) setDragging(null);
		};
		const onDrop = (event: DragEvent) => {
			setDragging(null);
			const kind = dropKind(event);
			if (kind === null || !event.dataTransfer || !isOver(zone, event)) return;
			event.preventDefault();
			if (kind === 'files') {
				uploadFavoriteFiles(i18n, Array.from(event.dataTransfer.files));
				return;
			}
			const links = parseLinks(droppedText(event.dataTransfer));
			if (links.length === 0) {
				ToastCommands.createToast({type: 'info', children: i18n._(NO_LINKS_DESCRIPTOR)});
				return;
			}
			addFavoriteLinks(i18n, links);
		};
		const onDragEnd = () => {
			dragFromZone = false;
			setDragging(null);
		};
		zone.addEventListener('dragstart', onDragStart);
		window.addEventListener('dragenter', onDragOver);
		window.addEventListener('dragover', onDragOver);
		window.addEventListener('dragleave', onDragLeave);
		window.addEventListener('drop', onDrop);
		window.addEventListener('dragend', onDragEnd);
		return () => {
			zones.delete(zone);
			setDragging(null);
			zone.removeEventListener('dragstart', onDragStart);
			window.removeEventListener('dragenter', onDragOver);
			window.removeEventListener('dragover', onDragOver);
			window.removeEventListener('dragleave', onDragLeave);
			window.removeEventListener('drop', onDrop);
			window.removeEventListener('dragend', onDragEnd);
		};
	}, [ref, enabled, i18n]);
	return dragging;
}
