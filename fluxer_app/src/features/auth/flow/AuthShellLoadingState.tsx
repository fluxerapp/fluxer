// SPDX-License-Identifier: AGPL-3.0-or-later

import {resolveLayoutAuthBrand} from '@app/features/app/components/layout/AuthShell';
import {welcomeTextForLocale} from '@app/features/app/components/setup/SetupWizardWelcomeRotation';
import {
	AuthShellHintKind,
	type AuthShellPlaceholder,
	readAuthShellPlaceholderEnvironment,
	resolveAuthShellPlaceholder,
	resolveAuthShellRowCount,
} from '@app/features/app/components/skeleton/AuthShellHint';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {AuthLoadingState} from '@app/features/auth/flow/AuthLoadingState';
import {AuthBrandMarkContext, authStepStyles} from '@app/features/auth/flow/AuthStep';
import {authBrandHasLogo} from '@app/features/auth/InstanceBranding';
import {AuthLayoutContentMode, useAuthLayoutContext} from '@app/features/auth/state/AuthLayoutContext';
import {useLocation} from '@app/features/platform/components/router/RouterReact';
import {getRemScaleForDocument} from '@app/features/theme/layout/RemFromPx';
import {isMobileExperienceEnabled} from '@app/features/ui/utils/MobileExperience';
import * as LocaleUtils from '@app/features/user/utils/LocaleUtils';
import {flxElementClassName} from '@app/lib/react';
import type React from 'react';
import {type JSX, useContext, useLayoutEffect, useState} from 'react';

const SHIMMER_DURATION_MS = 3200;
const BLOCK = 'fluxer-boot-block';

interface AuthShellLoadingModel {
	readonly mobile: boolean;
	readonly placeholder: AuthShellPlaceholder | null;
	readonly rows: number;
	readonly shimmerDelayMs: number;
}

function resolveModel(pathname: string): AuthShellLoadingModel {
	const mobile = isMobileExperienceEnabled();
	const environment = readAuthShellPlaceholderEnvironment(mobile);
	const brand = resolveLayoutAuthBrand(RuntimeConfig.getSnapshotOrNull());
	const placeholder = resolveAuthShellPlaceholder(
		pathname,
		brand == null ? environment : {...environment, narrowBrand: !authBrandHasLogo(brand)},
	);
	return {
		mobile,
		placeholder,
		rows:
			placeholder == null
				? 0
				: resolveAuthShellRowCount(placeholder, mobile, window.innerWidth, getRemScaleForDocument(document)),
		shimmerDelayMs: -(performance.now() % SHIMMER_DURATION_MS),
	};
}

export function AuthShellLoadingState(): JSX.Element {
	const location = useLocation();
	const {setContentMode} = useAuthLayoutContext();
	const [model] = useState(() => resolveModel(location.pathname));
	const brandMark = useContext(AuthBrandMarkContext);
	const full = model.placeholder?.kind === AuthShellHintKind.FULL;
	useLayoutEffect(() => {
		if (!full) {
			return;
		}
		setContentMode(AuthLayoutContentMode.FULL);
		return () => setContentMode(AuthLayoutContentMode.CARD);
	}, [full, setContentMode]);
	const placeholder = model.placeholder;
	if (placeholder == null) {
		return <AuthLoadingState data-flx="auth.flow.auth-shell-loading-state.auth-loading-state" />;
	}
	const shimmerStyle = {'--skeleton-shimmer-delay': `${model.shimmerDelayMs}ms`} as React.CSSProperties;
	if (full) {
		return (
			<div
				className="fluxer-boot-auth-full"
				style={shimmerStyle}
				aria-busy="true"
				data-flx="auth.flow.auth-shell-loading-state.full"
			>
				<div className="fluxer-boot-auth-word" data-flx="auth.flow.auth-shell-loading-state.word">
					<div className="fluxer-boot-auth-wtext" data-flx="auth.flow.auth-shell-loading-state.word-text">
						{welcomeTextForLocale(LocaleUtils.getCurrentOrDetectedLocale())}
					</div>
				</div>
				<div className="fluxer-boot-auth-foot" data-flx="auth.flow.auth-shell-loading-state.foot">
					<div
						className={`${BLOCK} fluxer-boot-rm`}
						style={{width: '10rem', height: '2.25rem'}}
						data-flx="auth.flow.auth-shell-loading-state.foot-block"
					/>
				</div>
			</div>
		);
	}
	return (
		<flx-auth-step
			className={flxElementClassName(authStepStyles.step)}
			style={shimmerStyle}
			aria-busy="true"
			data-auth-step="single"
			data-flx="auth.flow.auth-shell-loading-state.card"
		>
			<flx-auth-step-head
				className={flxElementClassName(authStepStyles.head)}
				data-flx="auth.flow.auth-shell-loading-state.head"
			>
				{brandMark === null ? null : (
					<flx-auth-step-slot
						className={flxElementClassName(authStepStyles.slot)}
						data-flx="auth.flow.auth-shell-loading-state.slot"
					>
						<flx-auth-step-mark
							className={flxElementClassName(authStepStyles.mark)}
							data-flx="auth.flow.auth-shell-loading-state.mark"
						>
							{brandMark}
						</flx-auth-step-mark>
					</flx-auth-step-slot>
				)}
				<div
					className={`${BLOCK} fluxer-boot-rp fluxer-boot-s`}
					style={{width: '60%', height: '2rem'}}
					data-flx="auth.flow.auth-shell-loading-state.title-block"
				/>
				<div
					className={`${BLOCK} fluxer-boot-rp fluxer-boot-s ${authStepStyles.subtitle}`}
					style={{width: '85%', height: '1.5rem'}}
					data-flx="auth.flow.auth-shell-loading-state.subtitle-block"
				/>
			</flx-auth-step-head>
			<flx-auth-step-body
				className={flxElementClassName(authStepStyles.body)}
				data-flx="auth.flow.auth-shell-loading-state.body"
			>
				{Array.from({length: Math.max(1, model.rows - 1)}, (_unused, index) => (
					<div
						key={index}
						className={`${BLOCK} fluxer-boot-rm fluxer-boot-m`}
						style={{width: '100%', height: '2.75rem'}}
						data-flx="auth.flow.auth-shell-loading-state.row"
					/>
				))}
				<div className={authStepStyles.actions} data-flx="auth.flow.auth-shell-loading-state.actions">
					<div
						className={`${BLOCK} fluxer-boot-rm fluxer-boot-m ${authStepStyles.primary}`}
						style={{width: '7.5rem', height: '2.75rem'}}
						data-flx="auth.flow.auth-shell-loading-state.button"
					/>
				</div>
			</flx-auth-step-body>
		</flx-auth-step>
	);
}
