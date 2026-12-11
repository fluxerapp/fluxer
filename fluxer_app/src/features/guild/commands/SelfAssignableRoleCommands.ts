// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import SelfAssignableRoleEditor from '@app/features/guild/state/SelfAssignableRoleEditor';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import MobileLayout from '@app/features/ui/state/MobileLayout';

export function openSelfAssignableRolesPage(guildId: string, options?: {readonly edit?: boolean}): void {
	if (options?.edit) SelfAssignableRoleEditor.requestOpen(guildId);
	if (!MobileLayout.enabled) {
		RouterUtils.transitionTo(Routes.guildRoles(guildId));
		return;
	}
	void import('@app/features/guild/components/self_assignable_roles/SelfAssignableRolesModal').then(
		({openSelfAssignableRolesModal}) => openSelfAssignableRolesModal(guildId),
	);
}
