// SPDX-License-Identifier: AGPL-3.0-or-later

import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import styles from '@app/features/voice/components/VoiceCallView.module.css';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {CaretLeftIcon, CaretRightIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';

const PREVIOUS_PAGE_DESCRIPTOR = msg({
	message: 'Previous page',
	comment:
		'Tooltip and label on the arrow that shows the previous page of video tiles when a call has more people than fit in the window.',
});
const NEXT_PAGE_DESCRIPTOR = msg({
	message: 'Next page',
	comment:
		'Tooltip and label on the arrow that shows the next page of video tiles when a call has more people than fit in the window.',
});
const PAGE_POSITION_DESCRIPTOR = msg({
	message: 'Page {page} of {pageCount}',
	comment:
		'Screen reader label for the page indicator of the call grid when a call has more people than fit in the window. {page} is the page shown, {pageCount} the number of pages.',
});

interface VoiceGalleryPageControlsProps {
	page: number;
	pageCount: number;
	onPage: (page: number) => void;
}

export function VoiceGalleryPageControls({page, pageCount, onPage}: VoiceGalleryPageControlsProps) {
	const {i18n} = useLingui();
	if (pageCount <= 1) return null;
	const previousLabel = i18n._(PREVIOUS_PAGE_DESCRIPTOR);
	const nextLabel = i18n._(NEXT_PAGE_DESCRIPTOR);
	return (
		<>
			{page > 0 && (
				<div
					className={clsx(styles.galleryPageArrow, styles.galleryPageArrowPrevious)}
					data-flx="voice.voice-gallery-page-controls.previous-wrap"
				>
					<FocusRing offset={-2} data-flx="voice.voice-gallery-page-controls.previous-focus-ring">
						<Tooltip text={previousLabel} data-flx="voice.voice-gallery-page-controls.previous-tooltip">
							<button
								type="button"
								className={styles.carouselToggle}
								onClick={() => onPage(page - 1)}
								aria-label={previousLabel}
								data-flx="voice.voice-gallery-page-controls.previous-button"
							>
								<CaretLeftIcon
									weight="bold"
									className={styles.iconMedium}
									data-flx="voice.voice-gallery-page-controls.previous-icon"
								/>
							</button>
						</Tooltip>
					</FocusRing>
				</div>
			)}
			{page < pageCount - 1 && (
				<div
					className={clsx(styles.galleryPageArrow, styles.galleryPageArrowNext)}
					data-flx="voice.voice-gallery-page-controls.next-wrap"
				>
					<FocusRing offset={-2} data-flx="voice.voice-gallery-page-controls.next-focus-ring">
						<Tooltip text={nextLabel} data-flx="voice.voice-gallery-page-controls.next-tooltip">
							<button
								type="button"
								className={styles.carouselToggle}
								onClick={() => onPage(page + 1)}
								aria-label={nextLabel}
								data-flx="voice.voice-gallery-page-controls.next-button"
							>
								<CaretRightIcon
									weight="bold"
									className={styles.iconMedium}
									data-flx="voice.voice-gallery-page-controls.next-icon"
								/>
							</button>
						</Tooltip>
					</FocusRing>
				</div>
			)}
			<div
				className={styles.galleryPagePosition}
				role="status"
				aria-label={i18n._(PAGE_POSITION_DESCRIPTOR, {page: page + 1, pageCount})}
				data-flx="voice.voice-gallery-page-controls.position"
			>
				{page + 1} / {pageCount}
			</div>
		</>
	);
}
