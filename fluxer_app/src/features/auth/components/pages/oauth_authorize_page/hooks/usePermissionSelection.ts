// SPDX-License-Identifier: AGPL-3.0-or-later

import {useOptOutSelection} from '@app/features/auth/components/pages/oauth_authorize_page/hooks/useOptOutSelection';

import {logger} from '@app/features/auth/components/pages/oauth_authorize_page/OAuthAuthorizePageShared';
import {
	type BotPermissionOption,
	formatBotPermissionsQuery,
	getAllBotPermissions,
	getPermissionFlagByKey,
} from '@app/features/permissions/utils/PermissionUtils';
import {isSoundboardEnabled} from '@app/features/voice/state/SoundboardSwitch';
import {normalizeBotInvitePermissions} from '@fluxer/constants/src/BotPermissionUtils';
import {ALL_PERMISSIONS, SOUNDBOARD_DEFAULT_PERMISSIONS} from '@fluxer/constants/src/ChannelConstants';
import {THREAD_AWARE_ALL_PERMISSIONS} from '@fluxer/constants/src/ThreadPermissionUtils';
import {useLingui} from '@lingui/react/macro';
import {useCallback, useMemo} from 'react';

export interface PermissionSelection {
	options: ReadonlyArray<BotPermissionOption>;
	requestedKeys: ReadonlyArray<string>;
	selected: ReadonlySet<string>;
	toggle: (permissionId: string) => void;
	adjusted: boolean;
	requestsAdmin: boolean;
	requestedBitfield: bigint;
	toBitfield: () => string | undefined;
}

export function parseRequestedBotPermissions(rawPermissions: string | null, threadsActive: boolean): bigint {
	if (!rawPermissions) return 0n;
	try {
		const parsed = BigInt(rawPermissions);
		if (parsed < 0n) return 0n;
		const mask = threadsActive ? THREAD_AWARE_ALL_PERMISSIONS : ALL_PERMISSIONS;
		return normalizeBotInvitePermissions(parsed, isSoundboardEnabled() ? mask : mask & ~SOUNDBOARD_DEFAULT_PERMISSIONS);
	} catch (err) {
		logger.warn('Failed to parse requested permissions', err);
		return 0n;
	}
}

export function usePermissionSelection(rawPermissions: string | null, threadsActive: boolean): PermissionSelection {
	const {i18n} = useLingui();
	const options = useMemo(() => getAllBotPermissions(i18n, {threads: threadsActive}), [i18n.locale, threadsActive]);
	const requestedBitfield = useMemo(
		() => parseRequestedBotPermissions(rawPermissions, threadsActive),
		[rawPermissions, threadsActive],
	);
	const requestedKeys = useMemo<ReadonlyArray<string>>(() => {
		if (!rawPermissions) return [];
		return options
			.filter((opt) => {
				const flag = getPermissionFlagByKey(opt.id);
				return flag != null && (requestedBitfield & flag) === flag;
			})
			.map((opt) => opt.id);
	}, [rawPermissions, requestedBitfield, options]);
	const {selected, toggle, adjusted} = useOptOutSelection(requestedKeys);
	const requestsAdmin = useMemo(() => requestedKeys.includes('ADMINISTRATOR'), [requestedKeys]);
	const toBitfield = useCallback(() => formatBotPermissionsQuery(Array.from(selected)), [selected]);
	return {options, requestedKeys, selected, toggle, adjusted, requestsAdmin, requestedBitfield, toBitfield};
}
