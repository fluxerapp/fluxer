// SPDX-License-Identifier: AGPL-3.0-or-later

import i18n, {initI18n, isI18nInitialized} from '@app/app/I18n';
import styles from '@app/features/app/components/layout/AuthLayout.module.css';
import {AuthShell, resolveLayoutAuthBrand, useAuthLayoutVariant} from '@app/features/app/components/layout/AuthShell';
import {AuthShellHintKind, useAuthShellHintCapture} from '@app/features/app/components/skeleton/AuthShellHint';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import type {RuntimeConfigSnapshot} from '@app/features/app/state/RuntimeConfigSnapshot';
import {AuthBrandMark, useAuthBrandLogo} from '@app/features/auth/components/AuthBrandMark';
import {AccountRestrictionGate} from '@app/features/auth/flow/AccountRestrictionScreen';
import {AuthCardContainer} from '@app/features/auth/flow/AuthCardContainer';
import {AuthFooter} from '@app/features/auth/flow/AuthFooter';
import {AuthRuntimeTargetBoundary} from '@app/features/auth/flow/AuthRuntimeTargetBoundary';
import {AuthBrandMarkContext} from '@app/features/auth/flow/AuthStep';
import {AuthSurfaceMotionKind, AuthSurfaceTransition} from '@app/features/auth/flow/AuthSurfaceTransition';
import {useSplashImageLoader} from '@app/features/auth/hooks/useAuthBackground';
import {
	type AuthCardVariant,
	AuthLayoutContentMode,
	AuthLayoutContext,
	type AuthLayoutContextType,
} from '@app/features/auth/state/AuthLayoutContext';
import {AuthRegisterDraftContext, useAuthRegisterDraft} from '@app/features/auth/state/AuthRegisterDraftContext';
import {AppI18nProvider} from '@app/features/i18n/components/AppI18nProvider';
import {useLocation} from '@app/features/platform/components/router/RouterReact';
import type {ScrollerHandle} from '@app/features/ui/components/Scroller';
import {usePrefersReducedMotion} from '@app/features/ui/hooks/usePrefersReducedMotion';
import {isMobileExperienceEnabled} from '@app/features/ui/utils/MobileExperience';
import type {GuildSplashCardAlignmentValue} from '@fluxer/constants/src/GuildConstants';
import {GuildSplashCardAlignment} from '@fluxer/constants/src/GuildConstants';
import clsx from 'clsx';
import {observer} from 'mobx-react-lite';
import {
	type Dispatch,
	type ReactNode,
	type SetStateAction,
	useCallback,
	useEffect,
	useLayoutEffect,
	useMemo,
	useRef,
	useState,
} from 'react';

interface ResolveAuthLayoutContentModeRequest {
	current: AuthLayoutContentMode | null;
	value: SetStateAction<AuthLayoutContentMode>;
}

function authSurfaceMotionKind(contentMode: AuthLayoutContentMode): AuthSurfaceMotionKind {
	if (contentMode === AuthLayoutContentMode.FULL) {
		return AuthSurfaceMotionKind.FULLSCREEN;
	}
	return AuthSurfaceMotionKind.CARD;
}

const CARD_HEIGHT_DURATION_MS = 200;
const CARD_HEIGHT_EASING = 'cubic-bezier(0, 0, 0.2, 1)';
const CARD_FULL_BLEED_QUERY = '(max-width: 40rem)';
const CARD_OBSERVED_SELECTOR = ':scope > flx-auth-card-form-side > *, :scope > flx-auth-footer';

interface CardHeightTweenState {
	readonly surface: HTMLElement;
	height: number;
	step: Element | null;
	stepKey: string | null;
	animation: Animation | null;
}

function useCardHeightTween(mainRef: {readonly current: HTMLElement | null}, pathname: string, enabled: boolean): void {
	const stateRef = useRef<CardHeightTweenState | null>(null);
	useLayoutEffect(() => {
		const surface = enabled ? (mainRef.current?.querySelector<HTMLElement>('flx-auth-card-surface') ?? null) : null;
		if (stateRef.current !== null && stateRef.current.surface !== surface) {
			stateRef.current.animation?.cancel();
			stateRef.current = null;
		}
		if (surface === null) return;
		const state = stateRef.current ?? {
			surface,
			height: surface.getBoundingClientRect().height,
			step: surface.querySelector('[data-auth-step]'),
			stepKey: surface.querySelector('[data-auth-step]')?.getAttribute('data-flx') ?? null,
			animation: null,
		};
		stateRef.current = state;
		const fullBleed = window.matchMedia(CARD_FULL_BLEED_QUERY);
		const tween = () => {
			const running = state.animation;
			const previous = running === null ? state.height : surface.getBoundingClientRect().height;
			running?.cancel();
			state.animation = null;
			const next = surface.getBoundingClientRect().height;
			const step = surface.querySelector('[data-auth-step]');
			const stepKey = step?.getAttribute('data-flx') ?? null;
			const stepChanged = step !== state.step || stepKey !== state.stepKey;
			state.height = next;
			state.step = step;
			state.stepKey = stepKey;
			if (fullBleed.matches || Math.abs(previous - next) < 1) return;
			if (!stepChanged && running === null) return;
			const animation = surface.animate([{height: `${previous}px`}, {height: `${next}px`}], {
				duration: CARD_HEIGHT_DURATION_MS,
				easing: CARD_HEIGHT_EASING,
			});
			animation.addEventListener('finish', () => {
				if (state.animation === animation) state.animation = null;
			});
			state.animation = animation;
		};
		tween();
		const resizeObserver = new ResizeObserver(tween);
		const observeContent = () => {
			resizeObserver.disconnect();
			for (const element of surface.querySelectorAll(CARD_OBSERVED_SELECTOR)) resizeObserver.observe(element);
		};
		observeContent();
		const mutationObserver = new MutationObserver(observeContent);
		mutationObserver.observe(surface, {childList: true, subtree: false});
		const formSide = surface.querySelector(':scope > flx-auth-card-form-side');
		if (formSide !== null) mutationObserver.observe(formSide, {childList: true});
		return () => {
			resizeObserver.disconnect();
			mutationObserver.disconnect();
		};
	}, [enabled, mainRef, pathname]);
	useEffect(
		() => () => {
			stateRef.current?.animation?.cancel();
			stateRef.current = null;
		},
		[],
	);
}

function resolveAuthLayoutContentMode({current, value}: ResolveAuthLayoutContentModeRequest): AuthLayoutContentMode {
	const currentMode = current ?? AuthLayoutContentMode.CARD;
	if (typeof value === 'function') {
		return value(currentMode);
	}
	return value;
}

const AuthLayoutContent = observer(function AuthLayoutContent({children}: {children?: ReactNode}) {
	const [splashUrl, setSplashUrl] = useState<string | null>(null);
	const [brandSnapshot, setBrandSnapshot] = useState<RuntimeConfigSnapshot | null>(() =>
		RuntimeConfig.getSnapshotOrNull(),
	);
	const [cardVariant, setCardVariant] = useState<AuthCardVariant>('default');
	const [contentMode, setContentMode] = useState<AuthLayoutContentMode | null>(null);
	const [splashAlignment, setSplashAlignment] = useState<GuildSplashCardAlignmentValue>(
		GuildSplashCardAlignment.CENTER,
	);
	const splashUrlRef = useRef<string | null>(null);
	const scrollerRef = useRef<ScrollerHandle>(null);
	const mainRef = useRef<HTMLElement>(null);
	const location = useLocation();
	const {dimensions: splashDimensions} = useSplashImageLoader(splashUrl);
	const handleSetSplashUrl = useCallback(
		(url: string | null) => {
			if (splashUrlRef.current === url) return;
			splashUrlRef.current = url;
			setSplashUrl(url);
			if (!url) {
				setSplashAlignment(GuildSplashCardAlignment.CENTER);
			}
		},
		[setSplashAlignment],
	);
	useEffect(() => {
		scrollerRef.current?.jumpToStartEdge();
	}, [location.pathname]);
	useLayoutEffect(() => {
		setContentMode((current) => current ?? AuthLayoutContentMode.CARD);
	}, []);
	const handleSetContentMode = useCallback<Dispatch<SetStateAction<AuthLayoutContentMode>>>((value) => {
		setContentMode((current) => resolveAuthLayoutContentMode({current, value}));
	}, []);
	const authLayoutContextValue = useMemo<AuthLayoutContextType>(
		() => ({
			setSplashUrl: handleSetSplashUrl,
			setBrandSnapshot,
			setCardVariant,
			setContentMode: handleSetContentMode,
			setSplashCardAlignment: setSplashAlignment,
		}),
		[handleSetContentMode, handleSetSplashUrl],
	);
	const authRegisterDraftContextValue = useAuthRegisterDraft();
	const isMobileExperience = isMobileExperienceEnabled();
	const prefersReducedMotion = usePrefersReducedMotion();
	const isProbing = contentMode == null;
	const resolvedMode = contentMode ?? AuthLayoutContentMode.CARD;
	const isFullscreen = resolvedMode === AuthLayoutContentMode.FULL;
	useCardHeightTween(
		mainRef,
		location.pathname,
		!isMobileExperience && !isFullscreen && !isProbing && !prefersReducedMotion,
	);
	const surfaceKey = isFullscreen ? `${resolvedMode}:${location.pathname}` : resolvedMode;
	const brand = useMemo(() => resolveLayoutAuthBrand(brandSnapshot), [brandSnapshot]);
	const backdropUrl = brand?.backdropUrl ?? null;
	const footerAttached = splashUrl != null || backdropUrl != null;
	const {logo: brandLogo, onLogoError: handleBrandLogoError} = useAuthBrandLogo(brand);
	const brandMark = useMemo(
		() => (
			<AuthBrandMark
				logo={brandLogo}
				onLogoError={handleBrandLogoError}
				data-flx="app.auth-layout.brand-mark.auth-brand-mark"
			/>
		),
		[brandLogo, handleBrandLogoError],
	);
	const resolveAuthShellHintTarget = useCallback((): HTMLElement | null => {
		const main = mainRef.current;
		if (main == null || isMobileExperience || isFullscreen) {
			return main;
		}
		return main.querySelector<HTMLElement>('flx-auth-card-surface');
	}, [isFullscreen, isMobileExperience]);
	useAuthShellHintCapture({
		enabled: !isProbing,
		pathname: location.pathname,
		mobile: isMobileExperience,
		kind: isFullscreen ? AuthShellHintKind.FULL : AuthShellHintKind.CARD,
		split: false,
		resolveTarget: resolveAuthShellHintTarget,
	});
	return (
		<AuthRegisterDraftContext.Provider value={authRegisterDraftContextValue}>
			<AuthLayoutContext.Provider value={authLayoutContextValue}>
				<AuthBrandMarkContext.Provider value={brandLogo == null ? null : brandMark}>
					<AuthShell
						mobile={isMobileExperience}
						backdropUrl={backdropUrl}
						splashUrl={splashUrl}
						splashDimensions={isMobileExperience ? null : splashDimensions}
						splashAlignment={splashAlignment}
						scrollerRef={scrollerRef}
						mainRef={mainRef}
						data-flx="app.auth-layout.auth-layout-content.auth-shell"
					>
						{isMobileExperience ? (
							<>
								{splashUrl == null || isFullscreen ? null : (
									<img
										src={splashUrl}
										alt=""
										aria-hidden="true"
										draggable={false}
										className={styles.mobileSplash}
										data-flx="app.auth-layout.auth-layout-content.mobile-splash"
									/>
								)}
								<AuthSurfaceTransition
									surfaceKey={surfaceKey}
									motionKind={authSurfaceMotionKind(resolvedMode)}
									suppressed={isProbing}
									className={clsx(
										isProbing && styles.presentationProbe,
										!isProbing && isFullscreen && styles.mobileFullscreenContent,
										!isProbing && !isFullscreen && styles.mobileSurface,
									)}
									data-flx="app.auth-layout.auth-layout-content.auth-surface-transition"
								>
									{children}
								</AuthSurfaceTransition>
								{isFullscreen ? null : (
									<AuthFooter snapshot={brandSnapshot} data-flx="app.auth-layout.auth-layout-content.mobile-footer" />
								)}
							</>
						) : (
							<AuthSurfaceTransition
								surfaceKey={surfaceKey}
								motionKind={authSurfaceMotionKind(resolvedMode)}
								suppressed={isProbing}
								className={clsx(
									isProbing && styles.presentationProbe,
									!isProbing && isFullscreen && styles.fullscreenContent,
									!isProbing && !isFullscreen && styles.cardMotionWrap,
								)}
								data-flx="app.auth-layout.auth-layout-content.auth-surface-transition--2"
							>
								<AuthCardContainer
									variant={cardVariant}
									presentation={resolvedMode}
									isInert={false}
									className={clsx(!isFullscreen && styles.cardContainerInMotion)}
									footer={
										isFullscreen || !footerAttached ? null : (
											<AuthFooter
												snapshot={brandSnapshot}
												attached
												data-flx="app.auth-layout.auth-layout-content.attached-footer"
											/>
										)
									}
									data-flx="app.auth-layout.auth-layout-content.auth-card-container"
								>
									{children}
								</AuthCardContainer>
								{isFullscreen || footerAttached ? null : (
									<AuthFooter snapshot={brandSnapshot} data-flx="app.auth-layout.auth-layout-content.footer" />
								)}
							</AuthSurfaceTransition>
						)}
					</AuthShell>
				</AuthBrandMarkContext.Provider>
			</AuthLayoutContext.Provider>
		</AuthRegisterDraftContext.Provider>
	);
});
export const AuthLayout = observer(function AuthLayout({children}: {children?: ReactNode}) {
	const [i18nReady, setI18nReady] = useState(isI18nInitialized);
	useAuthLayoutVariant();
	useEffect(() => {
		if (i18nReady) {
			return;
		}
		initI18n().then(() => {
			setI18nReady(true);
		});
	}, [i18nReady]);
	if (!i18nReady) {
		return null;
	}
	return (
		<AppI18nProvider i18n={i18n}>
			<AuthLayoutContent data-flx="app.auth-layout.auth-layout-content">
				<AuthRuntimeTargetBoundary data-flx="app.auth-layout.auth-runtime-target-boundary">
					<AccountRestrictionGate data-flx="app.auth-layout.account-restriction-gate">
						{children}
					</AccountRestrictionGate>
				</AuthRuntimeTargetBoundary>
			</AuthLayoutContent>
		</AppI18nProvider>
	);
});
