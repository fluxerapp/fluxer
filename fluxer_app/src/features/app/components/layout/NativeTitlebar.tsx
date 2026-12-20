// SPDX-License-Identifier: AGPL-3.0-or-later

import {NativeDownloads} from '@app/features/app/components/layout/NativeDownloads';
import {NativeWindowControls} from '@app/features/app/components/layout/NativeWindowControls';
import Authentication from '@app/features/auth/state/Authentication';
import {LocationTabStrip} from '@app/features/desktop_tabs/components/LocationTabStrip';
import {PendingSignInCancel, showsPendingSignInCancel} from '@app/features/desktop_tabs/components/PendingSignInCancel';
import {startDesktopTabs} from '@app/features/desktop_tabs/state/DesktopTabsCommands';
import {
	desktopTabsLayout,
	isGlobalStripView,
	isTitlebarStripActive,
} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import {FluxerWordmark} from '@app/features/ui/components/icons/FluxerWordmark';
import FocusRingScope from '@app/features/ui/focus_ring/FocusRingScope';
import {getElectronAPI, type NativePlatform} from '@app/features/ui/utils/NativeUtils';
import {isSystemTitleBarActive} from '@app/features/window/hooks/useNativeTitleBar';
import {NATIVE_TITLEBAR_CLASS} from '@fluxer/desktop_ipc/src/NativeTitlebarShell';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useLayoutEffect, useRef} from 'react';

const STARTUP_NATIVE_TITLEBAR_ID = 'fluxer-startup-native-titlebar';

interface NativeTitlebarProps {
	platform: NativePlatform;
}

export const NativeTitlebar: React.FC<NativeTitlebarProps> = observer(({platform}) => {
	const isMacOS = platform === 'macos';
	const authenticated = Authentication.isAuthenticated;
	const showTabs = isTitlebarStripActive() && authenticated;
	const titlebarRef = useRef<HTMLDivElement>(null);
	useEffect(() => {
		if (authenticated) startDesktopTabs();
	}, [authenticated, showTabs]);
	useLayoutEffect(() => {
		const startupTitlebar = document.getElementById(STARTUP_NATIVE_TITLEBAR_ID);
		if (startupTitlebar != null) {
			startupTitlebar.remove();
		}
	}, []);
	if (isGlobalStripView()) return null;
	const handleDoubleClick = (event: React.MouseEvent<HTMLDivElement>) => {
		const target = event.target as Element;
		if (target.closest('button, a, input, [role="tab"]') !== null) return;
		const electronApi = getElectronAPI();
		if (!electronApi?.windowMaximize) return;
		electronApi.windowMaximize();
	};
	const brand = showTabs ? (
		<LocationTabStrip data-flx="app.native-titlebar.location-tab-strip" />
	) : (
		<div className={NATIVE_TITLEBAR_CLASS.left} data-flx="app.native-titlebar.left">
			<FluxerWordmark className={NATIVE_TITLEBAR_CLASS.wordmark} data-flx="app.native-titlebar.wordmark" />
		</div>
	);
	return (
		<div
			ref={titlebarRef}
			role="group"
			className={NATIVE_TITLEBAR_CLASS.root}
			onDoubleClick={isMacOS ? undefined : handleDoubleClick}
			data-platform={platform}
			data-rail-visible={desktopTabsLayout.railVisible ? '' : undefined}
			data-native-titlebar=""
			data-flx="app.native-titlebar.titlebar"
		>
			<FocusRingScope containerRef={titlebarRef} data-flx="app.native-titlebar.focus-ring-scope">
				{isMacOS ? (
					<>
						{!showTabs && <div className={NATIVE_TITLEBAR_CLASS.spacer} data-flx="app.native-titlebar.spacer" />}
						{(showTabs || !showsPendingSignInCancel()) && brand}
						<PendingSignInCancel data-flx="app.native-titlebar.pending-sign-in-cancel" />
						<NativeDownloads data-flx="app.native-titlebar.native-downloads" />
					</>
				) : (
					<>
						{brand}
						{!showTabs && <div className={NATIVE_TITLEBAR_CLASS.spacer} data-flx="app.native-titlebar.spacer" />}
						<PendingSignInCancel data-flx="app.native-titlebar.pending-sign-in-cancel" />
						<NativeDownloads data-flx="app.native-titlebar.native-downloads" />
						{!isSystemTitleBarActive() && <NativeWindowControls data-flx="app.native-titlebar.controls" />}
					</>
				)}
			</FocusRingScope>
		</div>
	);
});
