// SPDX-License-Identifier: AGPL-3.0-or-later

import {useAppRemScale} from '@app/features/ui/hooks/useAppRemScale';
import {resolveVoiceGridPageCapacity} from '@app/features/voice/components/VoiceGridLayoutMetrics';
import type {VoiceGridEntry} from '@app/features/voice/components/VoiceParticipantConsolidation';
import MediaEngine from '@app/features/voice/engine/MediaEngineFacade';
import {useVoiceSpeakingVersion} from '@app/features/voice/engine/VoiceSpeakingStore';
import ParticipantVolume from '@app/features/voice/state/ParticipantVolume';
import {voiceGalleryTiles} from '@app/features/voice/utils/VoiceGalleryPaging';
import {
	clampGalleryPage,
	EMPTY_GALLERY_PAGING_STATE,
	type GalleryPagingState,
	pageGallery,
} from '@fluxer/voice_client/policy';
import {useEffect, useMemo, useRef, useState} from 'react';

export interface VoiceGalleryViewport {
	readonly width: number;
	readonly height: number;
}

interface VoiceGalleryPaging {
	readonly entries: ReadonlyArray<VoiceGridEntry>;
	readonly page: number;
	readonly pageCount: number;
	readonly pageSize: number | null;
	readonly setPage: (page: number) => void;
}

export function useVoiceGalleryPaging({
	entries,
	enabled,
	viewport,
	compact,
}: {
	entries: ReadonlyArray<VoiceGridEntry>;
	enabled: boolean;
	viewport: VoiceGalleryViewport | null;
	compact: boolean;
}): VoiceGalleryPaging {
	const stateRef = useRef<GalleryPagingState>(EMPTY_GALLERY_PAGING_STATE);
	const [wokeAtMs, setWokeAtMs] = useState(0);
	const [requestedPage, setPage] = useState(0);
	const remScale = useAppRemScale();
	const pageSize =
		enabled && viewport != null && viewport.width > 0 && viewport.height > 0
			? resolveVoiceGridPageCapacity({
					containerWidth: viewport.width,
					containerHeight: viewport.height,
					compact,
					remScale,
				})
			: null;
	useVoiceSpeakingVersion(pageSize != null && entries.length > pageSize);
	const participants = MediaEngine.participants;
	const localMutes = ParticipantVolume.localMutes;
	const paged = useMemo(() => {
		if (pageSize == null) {
			stateRef.current = EMPTY_GALLERY_PAGING_STATE;
			return null;
		}
		const result = pageGallery(stateRef.current, {
			tiles: voiceGalleryTiles(entries, participants, localMutes),
			pageSize,
			nowMs: Math.max(Date.now(), wokeAtMs),
		});
		stateRef.current = result.state;
		return result;
	}, [entries, localMutes, pageSize, participants, wokeAtMs]);
	const wakeAtMs = paged?.wakeAtMs ?? null;
	useEffect(() => {
		if (wakeAtMs == null) return;
		const timeout = setTimeout(() => setWokeAtMs(wakeAtMs), Math.max(0, wakeAtMs - Date.now()));
		return () => clearTimeout(timeout);
	}, [wakeAtMs]);
	const pageCount = Math.max(1, paged?.pages.length ?? 1);
	const page = clampGalleryPage(requestedPage, pageCount);
	const pageEntriesRef = useRef<ReadonlyArray<VoiceGridEntry>>(entries);
	const pageEntries = useMemo(() => {
		if (paged == null) return entries;
		const byKey = new Map(entries.map((entry) => [entry.key, entry] as const));
		const next = (paged.pages[page] ?? []).flatMap((key) => {
			const entry = byKey.get(key);
			return entry == null ? [] : [entry];
		});
		const previous = pageEntriesRef.current;
		if (previous.length === next.length && previous.every((entry, index) => entry === next[index])) return previous;
		return next;
	}, [entries, page, paged]);
	pageEntriesRef.current = pageEntries;
	return {entries: pageEntries, page, pageCount, pageSize, setPage};
}
