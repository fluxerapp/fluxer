// SPDX-License-Identifier: AGPL-3.0-or-later

import {resolveExperimentTargeting} from '@app/api/experiment/ExperimentTargeting';
import type {User} from '@app/api/models/User';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {
	type SelfAssignableRolesConfig,
	SelfAssignableRolesConfigSchema,
	selfAssignableRolesAccountActive,
} from '@fluxer/schema/src/domains/admin/SelfAssignableRolesSchemas';
import {experimentActiveForUserOrGuild} from '@fluxer/schema/src/domains/experiment/ExperimentBucket';

const DEFAULT_CONFIG: SelfAssignableRolesConfig = SelfAssignableRolesConfigSchema.parse({});

let cachedConfig: SelfAssignableRolesConfig = DEFAULT_CONFIG;

export function setCachedSelfAssignableRolesConfig(config: SelfAssignableRolesConfig | null): void {
	cachedConfig = config ?? DEFAULT_CONFIG;
}

export async function selfAssignableRolesActive(account: User, guildFeatures: Iterable<string>): Promise<boolean> {
	const config = cachedConfig;
	const targeting = await resolveExperimentTargeting(account, null, [config]);
	return experimentActiveForUserOrGuild({
		experimentEnabled: config.enabled,
		userAssigned: selfAssignableRolesAccountActive(
			config,
			{id: account.id.toString(), isBot: account.isBot},
			targeting,
		),
		guildFeatures,
		guildFeature: GuildFeatures.SELF_ASSIGNABLE_ROLES,
	});
}
