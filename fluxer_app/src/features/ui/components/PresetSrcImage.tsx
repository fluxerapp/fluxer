// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/ui/components/PresetSrcImage.module.css';
import {useLayoutEffect, useRef} from 'react';

interface PresetSrcImageProps {
	src: string;
	alt: string;
	className?: string;
	'data-flx': string;
}

export function PresetSrcImage({src, alt, className, 'data-flx': dataFlx}: PresetSrcImageProps) {
	const containerRef = useRef<HTMLSpanElement>(null);
	useLayoutEffect(() => {
		const container = containerRef.current;
		if (!container) return;
		const image = container.ownerDocument.createElement('img');
		image.alt = alt;
		image.draggable = false;
		if (className) image.className = className;
		image.dataset.flx = dataFlx;
		image.src = src;
		container.append(image);
		return () => image.remove();
	}, [src, alt, className, dataFlx]);
	return <span ref={containerRef} className={styles.container} data-flx="ui.preset-src-image.container" />;
}
