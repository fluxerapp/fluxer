// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/premium/components/plutonium_page/PlutoniumPage.module.css';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {ArrowLeftIcon} from '@app/features/ui/icons/DirectionalIcons';
import {clsx} from 'clsx';
import type React from 'react';
import {useEffect, useRef, useState} from 'react';

export interface PlutoniumPageBannerAction {
	label: string;
	onClick: () => void;
	disabled: boolean;
}

interface PlutoniumPageBannerProps {
	scrollerRef: React.RefObject<HTMLDivElement | null>;
	heroRef: React.RefObject<HTMLElement | null>;
	artSrc: string;
	title: string;
	status: string | null;
	action: PlutoniumPageBannerAction | null;
	back: {label: string; onClick: () => void} | null;
}

function useHeroPassed(
	scrollerRef: React.RefObject<HTMLDivElement | null>,
	heroRef: React.RefObject<HTMLElement | null>,
	barRef: React.RefObject<HTMLDivElement | null>,
): boolean {
	const [passed, setPassed] = useState(false);
	useEffect(() => {
		const root = scrollerRef.current;
		const hero = heroRef.current;
		const bar = barRef.current;
		if (!root || !hero || !bar) return;
		const observer = new IntersectionObserver(
			([entry]) => {
				const rootTop = entry.rootBounds?.top ?? root.getBoundingClientRect().top;
				setPassed(!entry.isIntersecting && entry.boundingClientRect.top < rootTop);
			},
			{root, rootMargin: `-${bar.offsetHeight}px 0px 0px 0px`, threshold: 0},
		);
		observer.observe(hero);
		return () => {
			observer.disconnect();
			setPassed(false);
		};
	}, [scrollerRef, heroRef, barRef]);
	return passed;
}

export function PlutoniumPageBanner({
	scrollerRef,
	heroRef,
	artSrc,
	title,
	status,
	action,
	back,
}: PlutoniumPageBannerProps) {
	const barRef = useRef<HTMLDivElement | null>(null);
	const shown = useHeroPassed(scrollerRef, heroRef, barRef);
	return (
		<div className={styles.bannerDock} data-flx="premium.plutonium-page.banner-dock">
			<div
				ref={barRef}
				className={clsx(styles.banner, shown && styles.bannerShown)}
				inert={!shown}
				data-flx="premium.plutonium-page.banner"
			>
				<div className={styles.bannerInner} data-flx="premium.plutonium-page.banner.inner">
					{back && (
						<FocusRing offset={-2} data-flx="premium.plutonium-page.banner.back-focus-ring">
							<button
								type="button"
								className={styles.bannerBack}
								onClick={back.onClick}
								aria-label={back.label}
								data-flx="premium.plutonium-page.banner.back"
							>
								<ArrowLeftIcon
									weight="bold"
									className={styles.bannerBackIcon}
									aria-hidden="true"
									data-flx="premium.plutonium-page.banner.back-icon"
								/>
							</button>
						</FocusRing>
					)}
					<img
						className={styles.bannerMark}
						src={artSrc}
						alt=""
						draggable={false}
						data-flx="premium.plutonium-page.banner.mark"
					/>
					<p className={styles.bannerText} data-flx="premium.plutonium-page.banner.text">
						<span className={styles.bannerTitle} data-flx="premium.plutonium-page.banner.title">
							{title}
						</span>
						{status && (
							<span className={styles.bannerStatus} data-flx="premium.plutonium-page.banner.status">
								{status}
							</span>
						)}
					</p>
					{action && (
						<FocusRing offset={-2} data-flx="premium.plutonium-page.banner.action-focus-ring">
							<button
								type="button"
								className={styles.bannerAction}
								onClick={action.onClick}
								disabled={action.disabled}
								data-flx="premium.plutonium-page.banner.action"
							>
								{action.label}
							</button>
						</FocusRing>
					)}
				</div>
			</div>
		</div>
	);
}
