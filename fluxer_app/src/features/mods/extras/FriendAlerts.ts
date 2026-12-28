// SPDX-License-Identifier: AGPL-3.0-or-later

import Extras from '@app/features/mods/extras/Extras';
import Relationships from '@app/features/relationship/state/Relationships';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import {RelationshipTypes} from '@fluxer/constants/src/UserConstants';

const OWN_REMOVAL_MS = 15_000;
const ownRemovals = new Map<string, number>();

/** Someone you removed yourself is no news to you. */
export function noteOwnRemoval(userId: string): void {
	ownRemovals.set(userId, Date.now());
}

/** Call this while the friendship that is about to go is still known. */
export function noteRelationshipRemoved(userId: string): void {
	const removedAt = ownRemovals.get(userId) ?? 0;
	ownRemovals.delete(userId);
	if (!Extras.isOn('friendAlerts') || Date.now() - removedAt < OWN_REMOVAL_MS) return;
	if (Relationships.getRelationship(userId)?.type !== RelationshipTypes.FRIEND) return;
	const user = Users.getUser(userId);
	if (user)
		ToastCommands.createToast({type: 'info', children: `${NicknameUtils.getNickname(user)} is no longer your friend.`});
}
