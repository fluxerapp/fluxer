// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Channel} from '@app/features/channel/models/Channel';
import Permission from '@app/features/permissions/state/Permission';
import {canModerateStage} from '@app/features/voice/utils/StageUtils';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';

export function canJoinPastUserLimit(channel: Channel): boolean {
	return Permission.can(Permissions.MOVE_MEMBERS, channel) || canModerateStage(channel);
}
