// SPDX-License-Identifier: AGPL-3.0-or-later

import {resolveLayoutAuthBrand} from '@app/features/app/components/layout/AuthShell';
import {welcomeTextForLocale} from '@app/features/app/components/setup/SetupWizardWelcomeRotation';
import {
	AuthShellHintKind,
	type AuthShellPlaceholder,
	BRAND_ROW_MOBILE_PX,
	readAuthShellPlaceholderEnvironment,
	resolveAuthShellPlaceholder,
} from '@app/features/app/components/skeleton/AuthShellHint';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {AuthLoadingCubes, AuthLoadingState} from '@app/features/auth/flow/AuthLoadingState';
import {authStepStyles} from '@app/features/auth/flow/AuthStep';
import {authBrandHasLogo} from '@app/features/auth/InstanceBranding';
import {AuthLayoutContentMode, useAuthLayoutContext} from '@app/features/auth/state/AuthLayoutContext';
import {useLocation} from '@app/features/platform/components/router/RouterReact';
import {isMobileExperienceEnabled} from '@app/features/ui/utils/MobileExperience';
import * as LocaleUtils from '@app/features/user/utils/LocaleUtils';
import {flxElementClassName} from '@app/lib/react';
import {type JSX, useLayoutEffect, useState} from 'react';

const CARD_FRAME = 'calc(2 * var(--auth-card-padding-block, var(--auth-card-padding)) + 0.125rem)';

interface AuthShellLoadingModel {
	readonly placeholder: AuthShellPlaceholder | null;
	readonly minHeight: string;
}

function resolveModel(pathname: string): AuthShellLoadingModel {
	const mobile = isMobileExperienceEnabled();
	const environment = readAuthShellPlaceholderEnvironment(mobile);
	const brand = resolveLayoutAuthBrand(RuntimeConfig.getSnapshotOrNull());
	const placeholder = resolveAuthShellPlaceholder(
		pathname,
		brand == null ? environment : {...environment, narrowBrand: !authBrandHasLogo(brand)},
	);
	const frame = mobile ? `${BRAND_ROW_MOBILE_PX / 16}rem` : CARD_FRAME;
	return {
		placeholder,
		minHeight: placeholder == null ? '0' : `calc(${placeholder.heightPx / 16}rem - ${frame})`,
	};
}

export function AuthShellLoadingState(): JSX.Element {
	const location = useLocation();
	const {setContentMode} = useAuthLayoutContext();
	const [model] = useState(() => resolveModel(location.pathname));
	const full = model.placeholder?.kind === AuthShellHintKind.FULL;
	useLayoutEffect(() => {
		if (!full) {
			return;
		}
		setContentMode(AuthLayoutContentMode.FULL);
		return () => setContentMode(AuthLayoutContentMode.CARD);
	}, [full, setContentMode]);
	if (model.placeholder == null) {
		return <AuthLoadingState data-flx="auth.flow.auth-shell-loading-state.auth-loading-state" />;
	}
	if (full) {
		return (
			<div className="fluxer-boot-auth-full" aria-busy="true" data-flx="auth.flow.auth-shell-loading-state.full">
				<div className="fluxer-boot-auth-word" data-flx="auth.flow.auth-shell-loading-state.word">
					<div className="fluxer-boot-auth-wtext" data-flx="auth.flow.auth-shell-loading-state.word-text">
						{welcomeTextForLocale(LocaleUtils.getCurrentOrDetectedLocale())}
					</div>
				</div>
				<div className="fluxer-boot-auth-foot" data-flx="auth.flow.auth-shell-loading-state.foot">
					<AuthLoadingCubes data-flx="auth.flow.auth-shell-loading-state.foot-cubes" />
				</div>
			</div>
		);
	}
	return (
		<flx-auth-step
			className={flxElementClassName(authStepStyles.step, authStepStyles.loading)}
			style={{minHeight: model.minHeight}}
			aria-busy="true"
			data-auth-step="single"
			data-flx="auth.flow.auth-shell-loading-state.card"
		>
			<AuthLoadingCubes data-flx="auth.flow.auth-shell-loading-state.cubes" />
		</flx-auth-step>
	);
}
