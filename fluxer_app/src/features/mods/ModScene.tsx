// SPDX-License-Identifier: AGPL-3.0-or-later

import {startCursorLight} from '@app/features/mods/CursorLight';
import styles from '@app/features/mods/ModScene.module.css';
import {LAYER_TRAVEL_PX, startParallax} from '@app/features/mods/Parallax';
import Mods from '@app/features/mods/state/Mods';
import {usePrefersReducedMotion} from '@app/features/ui/hooks/usePrefersReducedMotion';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useRef} from 'react';

/** Layers behind the whole app for mods that have a scene. The mod's theme draws them, this moves them. */
export const ModScene: React.FC = observer(() => {
	const ref = useRef<HTMLDivElement>(null);
	const reducedMotion = usePrefersReducedMotion();
	const {hasScene} = Mods;
	const moves = hasScene && Mods.settings.parallax && !reducedMotion;
	useEffect(() => {
		if (!moves || !ref.current) return;
		return startParallax(ref.current);
	}, [moves]);
	const shines = hasScene && Mods.settings.cursorLight && !reducedMotion;
	useEffect(() => (shines ? startCursorLight() : undefined), [shines]);
	if (!hasScene) return null;
	return (
		<div ref={ref} className={styles.scene} aria-hidden data-flx="mods.mod-scene.scene">
			<div className={styles.layer} data-travel={LAYER_TRAVEL_PX.far} data-flx="mods.mod-scene.far" />
			<div className={styles.layer} data-travel={LAYER_TRAVEL_PX.middle} data-flx="mods.mod-scene.middle" />
			<div className={styles.layer} data-travel={LAYER_TRAVEL_PX.near} data-flx="mods.mod-scene.near" />
		</div>
	);
});
