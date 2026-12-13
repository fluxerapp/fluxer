// SPDX-License-Identifier: AGPL-3.0-or-later

import {NativeTitlebar} from '@app/features/app/components/layout/NativeTitlebar';
import {useNativePlatform} from '@app/features/app/hooks/useNativePlatform';
import {getActiveInstanceProductName} from '@app/features/app/state/ActiveInstanceProductName';
import {CrashScreen} from '@app/features/platform/crash_reports/CrashScreen';
import {Logger} from '@app/features/platform/utils/AppLogger';
import LayerManager from '@app/features/ui/state/LayerManager';
import {useNativeTitleBar} from '@app/features/window/hooks/useNativeTitleBar';
import {Trans} from '@lingui/react/macro';
import type React from 'react';
import {useCallback, useEffect, useState} from 'react';

interface ErrorFallbackProps {
	error?: Error;
	reset?: () => void;
}

const logger = new Logger('ErrorFallback');

async function ensureLatestAssets(): Promise<{updateFound: boolean}> {
	const {ensureLatestAssets: ensure} = await import('@app/features/platform/types/Versioning');
	return await ensure({force: true});
}

async function cleanupRuntimeStateOnCrash(): Promise<void> {
	LayerManager.closeAll();
	const [{default: GatewaySessions}, {default: VoiceRuntime}] = await Promise.all([
		import('@app/features/gateway/transport/GatewaySessionPool'),
		import('@app/features/voice/engine/VoiceRuntime'),
	]);
	GatewaySessions.foregroundConnection.logout();
	VoiceRuntime.cleanup();
}

export const ErrorFallback: React.FC<ErrorFallbackProps> = () => {
	const {platform, isNative} = useNativePlatform();
	const useSystemTitleBar = useNativeTitleBar();
	const [updateAvailable, setUpdateAvailable] = useState(false);
	const [isUpdating, setIsUpdating] = useState(false);
	useEffect(() => {
		void cleanupRuntimeStateOnCrash().catch((error) => {
			logger.error('Failed to clean up runtime state on crash screen', error);
		});
	}, []);
	useEffect(() => {
		let isMounted = true;
		ensureLatestAssets()
			.then(({updateFound}) => {
				if (isMounted) setUpdateAvailable(updateFound);
			})
			.catch((error: unknown) => {
				logger.error('Failed to check for updates:', error);
			});
		return () => {
			isMounted = false;
		};
	}, []);
	const handleReload = useCallback(async () => {
		if (!updateAvailable) {
			window.location.reload();
			return;
		}
		setIsUpdating(true);
		try {
			const {updateFound} = await ensureLatestAssets();
			if (!updateFound) {
				window.location.reload();
			}
		} catch (error) {
			logger.error('Failed to apply update:', error);
			setIsUpdating(false);
		}
	}, [updateAvailable]);
	const productName = getActiveInstanceProductName();
	return (
		<CrashScreen
			titlebar={
				isNative && !useSystemTitleBar ? (
					<NativeTitlebar platform={platform} data-flx="app.error-fallback.native-titlebar" />
				) : undefined
			}
			title={
				<Trans comment="Title of the crash screen. productName is the app name, such as Fluxer.">
					{productName} crashed
				</Trans>
			}
			bodyWithReport={
				<Trans comment="Crash screen text when a crash report can be sent.">
					Reloading usually fixes it. Sending a report helps us find the cause.
				</Trans>
			}
			body={
				<Trans comment="Crash screen text when no crash report can be sent.">
					Something went wrong. Reloading usually fixes it.
				</Trans>
			}
			reloadLabel={<Trans comment="Button on the crash screen that reloads the app.">Reload</Trans>}
			onReload={() => void handleReload()}
			reloading={isUpdating}
			data-flx="app.error-fallback.crash-screen"
		/>
	);
};
