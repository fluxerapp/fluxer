// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import {activeSnapshotUsesIdentifierFirst} from '@app/app/router/policy/AuthRouteRedirectPolicy';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import styles from '@app/features/auth/flow/DesktopDeepLinkPrompt.module.css';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {Platform} from '@app/features/platform/types/Platform';
import {buildAppProtocolUrl} from '@app/features/ui/utils/AppProtocol';
import {isDesktop, openExternalUrl} from '@app/features/ui/utils/NativeUtils';
import Window from '@app/features/window/state/Window';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {ArrowSquareOutIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useState} from 'react';

export type DesktopDeepLinkKind = 'invite' | 'gift' | 'theme';

interface DesktopDeepLinkPromptProps {
	code: string;
	kind: DesktopDeepLinkKind;
	preferLogin?: boolean;
}

const OPEN_IN_DESKTOP_PRODUCT_DESCRIPTOR = msg({
	message: 'Open in {productName} for desktop',
	comment: 'Title in a web prompt that opens the same flow in the desktop app. productName is the app name.',
});
const FAILED_TO_OPEN_IN_DESKTOP_APP_DESCRIPTOR = msg({
	message: 'Something went wrong. Try again.',
	comment: 'Inline error in the web deep-link prompt when opening the desktop app fails.',
});
const DESKTOP_PROMPT_MIN_WIDTH = 880;

function isTouchDevice(): boolean {
	if (Platform.isMobileBrowser) return true;
	if (/Macintosh/.test(navigator.userAgent) && navigator.maxTouchPoints > 1) return true;
	return window.matchMedia?.('(pointer: coarse)').matches === true;
}

export const DesktopDeepLinkPrompt: React.FC<DesktopDeepLinkPromptProps> = observer(function DesktopDeepLinkPrompt({
	code,
	kind,
	preferLogin = false,
}) {
	const {i18n} = useLingui();
	const [isLoading, setIsLoading] = useState(false);
	const [error, setError] = useState<string | null>(null);
	if (
		isDesktop() ||
		RuntimeConfig.isSelfHosted() ||
		isTouchDevice() ||
		Window.designSize.width < DESKTOP_PROMPT_MIN_WIDTH
	) {
		return null;
	}
	const signInPath = preferLogin && !activeSnapshotUsesIdentifierFirst();
	const getPath = (): string => {
		switch (kind) {
			case 'invite':
				return signInPath ? Routes.inviteLogin(code) : Routes.inviteRegister(code);
			case 'gift':
				return signInPath ? Routes.giftLogin(code) : Routes.giftRegister(code);
			case 'theme':
				return signInPath ? Routes.themeLogin(code) : Routes.themeRegister(code);
		}
	};
	const path = getPath();
	const handleOpen = async () => {
		setIsLoading(true);
		setError(null);
		try {
			await openExternalUrl(buildAppProtocolUrl(path));
		} catch {
			setError(i18n._(FAILED_TO_OPEN_IN_DESKTOP_APP_DESCRIPTOR));
		} finally {
			setIsLoading(false);
		}
	};
	return (
		<div className={styles.prompt} data-flx="auth.flow.desktop-deep-link-prompt.prompt">
			<QuietButton
				disabled={isLoading}
				onClick={() => void handleOpen()}
				data-flx="auth.flow.desktop-deep-link-prompt.cta.open"
			>
				<ArrowSquareOutIcon weight="bold" className={styles.icon} data-flx="auth.flow.desktop-deep-link-prompt.icon" />
				{i18n._(OPEN_IN_DESKTOP_PRODUCT_DESCRIPTOR, {productName: RuntimeConfig.productName})}
			</QuietButton>
			{error ? (
				<p className={styles.error} role="alert" data-flx="auth.flow.desktop-deep-link-prompt.error">
					{error}
				</p>
			) : null}
		</div>
	);
});
