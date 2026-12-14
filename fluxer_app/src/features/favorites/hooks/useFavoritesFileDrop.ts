// SPDX-License-Identifier: AGPL-3.0-or-later

import {uploadFavoriteFiles} from '@app/features/favorites/commands/FavoritesUploadCommands';
import {useLingui} from '@lingui/react/macro';
import type React from 'react';
import {useEffect, useState} from 'react';

const zones = new Set<HTMLElement>();

function hasFiles(event: DragEvent): boolean {
	return event.dataTransfer?.types?.includes('Files') ?? false;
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
	if (!hasFiles(event)) return false;
	for (const zone of zones) if (isOver(zone, event)) return true;
	return false;
}

export function useFavoritesFileDrop(ref: React.RefObject<HTMLElement | null>, enabled = true): boolean {
	const {i18n} = useLingui();
	const [dragging, setDragging] = useState(false);
	useEffect(() => {
		const zone = ref.current;
		if (!enabled || !zone) return;
		zones.add(zone);
		const onDragOver = (event: DragEvent) => {
			if (!hasFiles(event)) return;
			const over = isOver(zone, event);
			if (over) {
				event.preventDefault();
				if (event.dataTransfer) event.dataTransfer.dropEffect = 'copy';
			}
			setDragging(over);
		};
		const onDragLeave = (event: DragEvent) => {
			if (event.relatedTarget === null || !isOver(zone, event)) setDragging(false);
		};
		const onDrop = (event: DragEvent) => {
			setDragging(false);
			if (!hasFiles(event) || !isOver(zone, event)) return;
			event.preventDefault();
			uploadFavoriteFiles(i18n, Array.from(event.dataTransfer?.files ?? []));
		};
		const onDragEnd = () => setDragging(false);
		window.addEventListener('dragenter', onDragOver);
		window.addEventListener('dragover', onDragOver);
		window.addEventListener('dragleave', onDragLeave);
		window.addEventListener('drop', onDrop);
		window.addEventListener('dragend', onDragEnd);
		return () => {
			zones.delete(zone);
			setDragging(false);
			window.removeEventListener('dragenter', onDragOver);
			window.removeEventListener('dragover', onDragOver);
			window.removeEventListener('dragleave', onDragLeave);
			window.removeEventListener('drop', onDrop);
			window.removeEventListener('dragend', onDragEnd);
		};
	}, [ref, enabled, i18n]);
	return dragging;
}
