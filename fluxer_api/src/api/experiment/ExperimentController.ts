// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import {resolveExperimentTargeting} from '@app/api/experiment/ExperimentTargeting';
import {LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {entityTagMatches} from '@app/api/utils/EntityTag';
import {lookupGeoip} from '@app/api/utils/IpUtils';
import {Headers as HttpHeaders} from '@fluxer/constants/src/Headers';
import {resolveDomainMigrationAssignment} from '@fluxer/schema/src/domains/admin/DomainMigrationSchemas';
import {favoritesUserActive} from '@fluxer/schema/src/domains/admin/FavoritesConfigSchemas';
import {guildVisitsUserActive} from '@fluxer/schema/src/domains/admin/GuildVisitsSchemas';
import {pollsUserActive} from '@fluxer/schema/src/domains/admin/PollsSchemas';
import {selfAssignableRolesAccountActive} from '@fluxer/schema/src/domains/admin/SelfAssignableRolesSchemas';
import {resolveVoiceP2pAssignment} from '@fluxer/schema/src/domains/admin/VoiceP2pSchemas';
import {ExperimentAssignmentsResponse} from '@fluxer/schema/src/domains/experiment/ExperimentSchemas';

export function ExperimentController(app: HonoApp) {
	app.get(
		'/experiments',
		RateLimitMiddleware(RateLimitConfigs.DEFAULT),
		LoginRequired,
		OpenAPI({
			operationId: 'get_experiments',
			summary: 'Get the experiment assignments',
			description: 'Returns the experiment assignments for the current user.',
			responseSchema: ExperimentAssignmentsResponse,
			statusCode: [200, 304],
			security: ['bearerToken', 'sessionToken', 'botToken'],
			tags: ['Experiments'],
		}),
		async (ctx) => {
			const instanceConfigRepository = ctx.get('instanceConfigRepository');
			const [
				delivery,
				domainMigrationConfig,
				channelThreadsConfig,
				voiceP2pConfig,
				geoip,
				guildVisitsConfig,
				selfAssignableRolesConfig,
				pollsConfig,
				favoritesConfig,
			] = await Promise.all([
				instanceConfigRepository.getExperimentDeliveryConfig(),
				instanceConfigRepository.getDomainMigrationConfig(),
				instanceConfigRepository.getChannelThreadsConfig(),
				instanceConfigRepository.getVoiceP2pConfig(),
				lookupGeoip(ctx.req.raw),
				instanceConfigRepository.getGuildVisitsConfig(),
				instanceConfigRepository.getSelfAssignableRolesConfig(),
				instanceConfigRepository.getPollsConfig(),
				instanceConfigRepository.getFavoritesConfig(),
			]);
			const user = ctx.get('user');
			const userId = user.id.toString();
			const targeting = await resolveExperimentTargeting(user, geoip.countryCode, [
				domainMigrationConfig,
				voiceP2pConfig,
				selfAssignableRolesConfig,
				pollsConfig,
				favoritesConfig,
			]);
			const body: ExperimentAssignmentsResponse = {
				poll_interval_seconds: delivery.poll_interval_seconds,
				poll_jitter_percent: delivery.poll_jitter_percent,
				assignments: {
					domain_migration: resolveDomainMigrationAssignment(domainMigrationConfig, userId, targeting),
					plutonium_page: {enabled: true},
					voice_p2p: resolveVoiceP2pAssignment(voiceP2pConfig, userId, targeting),
					guild_visits: {enabled: guildVisitsUserActive(guildVisitsConfig, userId)},
					self_assignable_roles: {
						enabled: selfAssignableRolesAccountActive(
							selfAssignableRolesConfig,
							{id: userId, isBot: user.isBot},
							targeting,
						),
						experiment_enabled: selfAssignableRolesConfig.enabled,
					},
					polls: {enabled: pollsUserActive(pollsConfig, userId, targeting), experiment_enabled: pollsConfig.enabled},
					favorites: {
						enabled: favoritesUserActive(favoritesConfig, userId, targeting),
						experiment_enabled: favoritesConfig.enabled,
					},
				},
			};
			body.assignments.channel_threads = {active: true, config_version: channelThreadsConfig.config_version};
			const etag = `"${createHash('sha256').update(JSON.stringify(body)).digest('hex')}"`;
			ctx.header(HttpHeaders.ETAG, etag);
			ctx.header(HttpHeaders.CACHE_CONTROL, 'private, no-cache');
			ctx.header('Vary', 'Authorization');
			const ifNoneMatch = ctx.req.header(HttpHeaders.IF_NONE_MATCH);
			if (ifNoneMatch !== undefined && entityTagMatches(ifNoneMatch, etag)) {
				return ctx.body(null, 304);
			}
			return ctx.json(body);
		},
	);
}
