// SPDX-License-Identifier: AGPL-3.0-or-later

import MemberSidebar from '@app/features/member/state/MemberSidebar';
import {reaction, untracked} from 'mobx';
import {useCallback, useSyncExternalStore} from 'react';

interface UseMemberListMobileOptions {
	guildId: string;
	channelId: string;
	userId: string;
	enabled?: boolean;
}

export function resolveMemberListMobile({
	guildId,
	channelId,
	userId,
	enabled = true,
}: UseMemberListMobileOptions): boolean | undefined {
	if (!enabled) return undefined;
	return MemberSidebar.isMobile(guildId, channelId, userId) ?? undefined;
}

export function useMemberListMobile({
	guildId,
	channelId,
	userId,
	enabled = true,
}: UseMemberListMobileOptions): boolean | undefined {
	const read = useCallback(
		() => resolveMemberListMobile({guildId, channelId, userId, enabled}),
		[guildId, channelId, userId, enabled],
	);
	const subscribe = useCallback((listener: () => void) => reaction(read, listener), [read]);
	const getSnapshot = useCallback(() => untracked(read), [read]);
	return useSyncExternalStore(subscribe, getSnapshot, getSnapshot);
}
