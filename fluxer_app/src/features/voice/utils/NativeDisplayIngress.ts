// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ScreenShareIngress} from '@app/features/voice/state/ActiveScreenShareSource';
import type {DisplayShareEnvironment} from '@app/features/voice/utils/ScreenShareEnvironment';

export const GAMESCOPE_NATIVE_SOURCE_ID = 'pipewire:gamescope:0';

type PortalSurface = 'monitor' | 'window' | 'any';

export interface NativeDisplaySession {
	platform: string;
	displayShareEnvironment: DisplayShareEnvironment;
	gamescopeSession: boolean;
	screenCastPortalMissing: boolean;
	activeIngress: ScreenShareIngress | null;
}

export function isX11PickerShare(
	platform: string,
	displayShareEnvironment: DisplayShareEnvironment,
	sourceId: string | null | undefined,
): sourceId is string {
	return (
		platform === 'linux' &&
		displayShareEnvironment === 'desktop-custom' &&
		(sourceId?.startsWith('window:') === true || sourceId?.startsWith('screen:') === true)
	);
}

export function selectNativeRoomDisplayIngress(
	session: NativeDisplaySession,
	sourceId: string | null | undefined,
	mode: 'start' | 'switch',
): ScreenShareIngress {
	if (mode === 'switch') return session.activeIngress === 'renderer' ? 'renderer' : 'native';
	if (session.platform === 'linux' && session.gamescopeSession) return 'native';
	if (
		session.screenCastPortalMissing &&
		isX11PickerShare(session.platform, session.displayShareEnvironment, sourceId)
	) {
		return 'renderer';
	}
	return 'native';
}

export function resolveNativeScreenSourceId(
	portalSourceId: (surface: PortalSurface) => string,
	session: Pick<NativeDisplaySession, 'platform' | 'gamescopeSession'>,
	sourceId: string | null | undefined,
	preferredDisplaySurface: 'window' | 'monitor' | undefined,
): string | null {
	if (session.platform !== 'linux') return sourceId ?? null;
	if (session.gamescopeSession) return GAMESCOPE_NATIVE_SOURCE_ID;
	if (sourceId?.startsWith('window:') || preferredDisplaySurface === 'window') {
		return portalSourceId('window');
	}
	if (sourceId?.startsWith('screen:') || preferredDisplaySurface === 'monitor') {
		return portalSourceId('monitor');
	}
	return portalSourceId('any');
}
