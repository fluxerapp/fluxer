// SPDX-License-Identifier: AGPL-3.0-or-later

import MemberList, {MEMBER_LIST_FIT_MIN_WIDTH} from '@app/features/member/state/MemberList';
import Window from '@app/features/window/state/Window';

interface UseMemberListVisibleOptions {
	channelId?: string | null;
	defaultHiddenForChannel?: boolean;
}

export const useCanFitMemberList = (): boolean => Window.designSize.width >= MEMBER_LIST_FIT_MIN_WIDTH;

export const useMemberListVisible = (options: UseMemberListVisibleOptions = {}): boolean => {
	const canFit = useCanFitMemberList();
	return canFit && MemberList.isMembersVisible(options);
};
