// SPDX-License-Identifier: AGPL-3.0-or-later

import {Scroller} from '@app/features/ui/components/Scroller';
import styles from '@app/features/voice/components/VoiceCallView.module.css';
import {clsx} from 'clsx';
import type React from 'react';

interface VoiceStageGridScrollerProps {
	compact: boolean;
	wrapScreenShare: boolean;
	children: React.ReactNode;
}

export function VoiceStageGridScroller({compact, wrapScreenShare, children}: VoiceStageGridScrollerProps) {
	return (
		<Scroller
			orientation="vertical"
			fade
			className={styles.gridLayoutScroller}
			contentClassName={styles.gridLayoutScrollerContent}
			overflow="hidden"
			data-flx="voice.voice-call-layout-content.grid-layout-node.grid-layout-scroller"
		>
			<div
				className={clsx(styles.gridLayoutScrollBody, compact && styles.gridLayoutScrollBodyCompact)}
				data-flx="voice.voice-call-layout-content.grid-layout-node.grid-layout-scroll-body"
			>
				<div
					className={clsx(styles.gridLayoutWrapper, compact && styles.gridLayoutWrapperCompact)}
					data-flx="voice.voice-call-layout-content.grid-layout-node.grid-layout-wrapper"
				>
					{wrapScreenShare ? (
						<div
							className={styles.screenshareGridLayout}
							data-flx="voice.voice-call-layout-content.grid-layout-node.screenshare-grid-layout"
						>
							{children}
						</div>
					) : (
						children
					)}
				</div>
			</div>
		</Scroller>
	);
}
