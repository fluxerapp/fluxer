// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Track} from '@app/features/voice/call/CallModel';
import type React from 'react';
import {useLayoutEffect} from 'react';

interface TrackVideoProps {
	ref: React.RefObject<HTMLVideoElement | null>;
	track: Track;
	className?: string;
	'data-flx'?: string;
}

export function TrackVideo({ref, track, className, 'data-flx': dataFlx}: TrackVideoProps) {
	useLayoutEffect(() => {
		const video = ref.current;
		if (video === null) return;
		track.attach(video);
		return () => {
			track.detach(video);
		};
	}, [ref, track]);
	return <video ref={ref} className={className} autoPlay muted playsInline data-flx={dataFlx} />;
}
