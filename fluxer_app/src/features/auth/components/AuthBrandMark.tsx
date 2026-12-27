// SPDX-License-Identifier: AGPL-3.0-or-later

import type {AuthBrand} from '@app/features/auth/InstanceBranding';
import FluxerLogoAsset from '@app/media/images/fluxer-logo-color.svg?react';
import type React from 'react';
import {useCallback, useMemo, useState} from 'react';

type AuthBrandLogo = {readonly kind: 'image'; readonly url: string} | {readonly kind: 'bundled'};

interface AuthBrandLogoState {
	readonly logo: AuthBrandLogo | null;
	readonly onLogoError: () => void;
}

function resolveAuthBrandLogo(brand: AuthBrand | null, failedUrls: ReadonlySet<string>): AuthBrandLogo | null {
	if (brand == null) {
		return null;
	}
	for (const url of brand.logoCandidates) {
		if (!failedUrls.has(url)) {
			return {kind: 'image', url};
		}
	}
	return brand.usesDefaultName ? {kind: 'bundled'} : null;
}

export function useAuthBrandLogo(brand: AuthBrand | null): AuthBrandLogoState {
	const [failedUrls, setFailedUrls] = useState<ReadonlySet<string>>(() => new Set());
	const logo = useMemo(() => resolveAuthBrandLogo(brand, failedUrls), [brand, failedUrls]);
	const failingUrl = logo?.kind === 'image' ? logo.url : null;
	const onLogoError = useCallback(() => {
		if (failingUrl == null) {
			return;
		}
		setFailedUrls((current) => new Set(current).add(failingUrl));
	}, [failingUrl]);
	return {logo, onLogoError};
}

const MARK_BOX_PX = 40;

export function AuthBrandMark({
	logo,
	onLogoError,
}: {
	readonly logo: AuthBrandLogo | null;
	readonly onLogoError: () => void;
}): React.ReactElement | null {
	if (logo == null) {
		return null;
	}
	if (logo.kind === 'bundled') {
		return (
			<FluxerLogoAsset
				width={MARK_BOX_PX}
				height={MARK_BOX_PX}
				aria-hidden="true"
				data-flx="auth.components.auth-brand-panel.mark-bundled"
			/>
		);
	}
	return (
		<img
			src={logo.url}
			alt=""
			height={MARK_BOX_PX}
			draggable={false}
			decoding="async"
			referrerPolicy="no-referrer"
			onError={onLogoError}
			data-flx="auth.components.auth-brand-panel.mark"
		/>
	);
}
