// SPDX-License-Identifier: AGPL-3.0-or-later

import {AdminAuditReadActions} from '@app/api/admin/AdminAuditActions';
import {recordAdminRead} from '@app/api/admin/AdminAuditRecorder';
import {hasAdminACL, requireAdminACL} from '@app/api/middleware/AdminMiddleware';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp, HonoEnv} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {AdminACLs} from '@fluxer/constants/src/AdminACLs';
import {Headers as HttpHeaders} from '@fluxer/constants/src/Headers';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {MissingACLError} from '@fluxer/errors/src/domains/core/MissingACLError';
import {
	CreateVoiceQosRuleRequest,
	DeleteVoiceQosRuleQuery,
	DeleteVoiceQosRuleResponse,
	GetVoiceQosRuleResponse,
	ListVoiceQosEventsQuery,
	ListVoiceQosEventsResponse,
	ListVoiceQosLiveRoomsQuery,
	ListVoiceQosLiveRoomsResponse,
	ListVoiceQosNodesResponse,
	ListVoiceQosPremiumStreamsResponse,
	ListVoiceQosRulesQuery,
	ListVoiceQosRulesResponse,
	PreviewVoiceQosRuleRequest,
	PreviewVoiceQosRuleResponse,
	PutVoiceQosProfileRequest,
	ReconcileVoiceQosRequest,
	ReconcileVoiceQosResponse,
	ResolveVoiceQosQuery,
	ResolveVoiceQosResponse,
	SaveVoiceQosRuleResponse,
	UpdateVoiceQosNodeRequest,
	UpdateVoiceQosNodeResponse,
	UpdateVoiceQosRuleRequest,
	VoiceQosLiveActionRequest,
	VoiceQosLiveActionResponse,
	VoiceQosLiveRoomParam,
	VoiceQosLiveSessionsResponse,
	VoiceQosLiveUserSessionsResponse,
	VoiceQosProfileResponse,
	VoiceQosRuleIdParam,
	VoiceQosServerIdParam,
	VoiceQosSummaryResponse,
	VoiceQosUserIdParam,
} from '@fluxer/schema/src/domains/voice/VoiceQosAdminSchemas';
import type {Context} from 'hono';
import {createMiddleware} from 'hono/factory';

const BASE = '/admin/voice/qos';

const requireAuditLogReason = createMiddleware<HonoEnv>(async (ctx, next) => {
	if (ctx.get('auditLogReason') === null) {
		throw InputValidationError.create(HttpHeaders.X_AUDIT_LOG_REASON, 'This route needs an audit log reason');
	}
	await next();
});

function canListDmRooms(ctx: Context<HonoEnv>): boolean {
	return hasAdminACL(ctx.get('adminUserAcls'), AdminACLs.VOICE_QOS_DM_LIST);
}

function requireDmListIfDmRoom(ctx: Context<HonoEnv>, room: string): void {
	if (room.startsWith('dm_channel_') && !canListDmRooms(ctx)) {
		throw new MissingACLError(AdminACLs.VOICE_QOS_DM_LIST);
	}
}

function voiceQosTargetLabel(target: {kind: string; id?: string | null}): string {
	return target.id === undefined || target.id === null ? target.kind : `${target.kind}:${target.id}`;
}

function qos(ctx: Context<HonoEnv>) {
	return ctx.get('adminService').voiceQosService;
}

export function VoiceQosAdminController(app: HonoApp) {
	app.get(
		`${BASE}/rules`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.VOICE_QOS_RULE_LIST),
		Validator('query', ListVoiceQosRulesQuery),
		OpenAPI({
			operationId: 'list_admin_voice_qos_rules',
			summary: 'List voice quality rules',
			responseSchema: ListVoiceQosRulesResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Lists staff voice quality rules by rule ID, filtered by subject, scope, effect and whether they expired. Rules scoped to a direct message channel are listed only with VOICE_QOS_DM_LIST, and hidden_dm_rules counts the ones left out. Requires VOICE_QOS_RULE_LIST permission.',
		}),
		async (ctx) => {
			const query = ctx.req.valid('query');
			const response = await qos(ctx).listRules(query, ctx.get('adminUserAcls'));
			await recordAdminRead(ctx, {
				targetType: 'voice_qos_rule',
				targetId: 0n,
				action: AdminAuditReadActions.LIST_VOICE_QOS_RULES,
				metadata: {
					subject: query.subject,
					scope: query.scope,
					effect: query.effect,
					active: query.active,
					result_count: response.rules.length,
					hidden_dm_rules: response.hidden_dm_rules,
				},
			});
			return ctx.json(response);
		},
	);
	app.post(
		`${BASE}/rules/preview`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.VOICE_QOS_RULE_LIST),
		Validator('json', PreviewVoiceQosRuleRequest),
		OpenAPI({
			operationId: 'preview_admin_voice_qos_rule',
			summary: 'Preview a voice quality rule',
			requestSchema: PreviewVoiceQosRuleRequest,
			responseSchema: PreviewVoiceQosRuleResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Shows which live sessions a rule change would affect and how their effective limits would change, without saving anything. Direct message calls are counted and shown only with VOICE_QOS_DM_LIST, which a rule scoped to a direct message channel also needs. Requires VOICE_QOS_RULE_LIST permission.',
		}),
		async (ctx) => {
			const body = ctx.req.valid('json');
			await recordAdminRead(ctx, {
				targetType: 'voice_qos_rule',
				targetId: body.replaces_rule_id === undefined ? 0n : BigInt(body.replaces_rule_id),
				action: AdminAuditReadActions.PREVIEW_VOICE_QOS_RULE,
				metadata: {
					subject: body.rule === undefined ? undefined : voiceQosTargetLabel(body.rule.subject),
					scope: body.rule === undefined ? undefined : voiceQosTargetLabel(body.rule.scope),
					effect: body.rule?.effect,
				},
			});
			return ctx.json(await qos(ctx).previewRule(body, ctx.get('adminUserAcls')));
		},
	);
	app.get(
		`${BASE}/rules/:rule_id`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.VOICE_QOS_RULE_LIST),
		Validator('param', VoiceQosRuleIdParam),
		OpenAPI({
			operationId: 'get_admin_voice_qos_rule',
			summary: 'Get a voice quality rule',
			responseSchema: GetVoiceQosRuleResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Gets one voice quality rule, expired or not. Fails with UNKNOWN_VOICE_QOS_RULE when it does not exist, or when it is scoped to a direct message channel and the caller lacks VOICE_QOS_DM_LIST. Requires VOICE_QOS_RULE_LIST permission.',
		}),
		async (ctx) => {
			const {rule_id} = ctx.req.valid('param');
			await recordAdminRead(ctx, {
				targetType: 'voice_qos_rule',
				targetId: rule_id,
				action: AdminAuditReadActions.GET_VOICE_QOS_RULE,
				metadata: {rule_id},
			});
			return ctx.json(await qos(ctx).getRule(rule_id, ctx.get('adminUserAcls')));
		},
	);
	app.post(
		`${BASE}/rules`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_QOS_RULE_CREATE),
		requireAuditLogReason,
		Validator('json', CreateVoiceQosRuleRequest),
		OpenAPI({
			operationId: 'create_admin_voice_qos_rule',
			summary: 'Create a voice quality rule',
			requestSchema: CreateVoiceQosRuleRequest,
			responseSchema: SaveVoiceQosRuleResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Creates a staff rule that raises or caps voice quality for a person, guild, channel or everyone, and pushes it to live sessions. A raise to class 3 or 4 on anything but a person also needs VOICE_QOS_PRIORITY_GRANT, and bypass_community needs VOICE_QOS_COMMUNITY_BYPASS. A rule scoped to a direct message channel needs VOICE_QOS_DM_LIST. Needs an X-Audit-Log-Reason header. Creates audit log entry. Requires VOICE_QOS_RULE_CREATE permission.',
		}),
		async (ctx) => {
			return ctx.json(
				await qos(ctx).createRule(ctx.req.valid('json'), {
					acls: ctx.get('adminUserAcls'),
					adminUserId: ctx.get('adminUserId'),
					auditLogReason: ctx.get('auditLogReason'),
				}),
			);
		},
	);
	app.patch(
		`${BASE}/rules/:rule_id`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_QOS_RULE_UPDATE),
		requireAuditLogReason,
		Validator('param', VoiceQosRuleIdParam),
		Validator('json', UpdateVoiceQosRuleRequest),
		OpenAPI({
			operationId: 'update_admin_voice_qos_rule',
			summary: 'Update a voice quality rule',
			requestSchema: UpdateVoiceQosRuleRequest,
			responseSchema: SaveVoiceQosRuleResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Changes a voice quality rule when its stored version still matches the version you send, and fails with VOICE_QOS_RULE_VERSION_CONFLICT otherwise. The same extra permissions as creating apply, and a rule scoped to a direct message channel, before or after the change, needs VOICE_QOS_DM_LIST. Needs an X-Audit-Log-Reason header. Creates audit log entry. Requires VOICE_QOS_RULE_UPDATE permission.',
		}),
		async (ctx) => {
			return ctx.json(
				await qos(ctx).updateRule(ctx.req.valid('param').rule_id, ctx.req.valid('json'), {
					acls: ctx.get('adminUserAcls'),
					adminUserId: ctx.get('adminUserId'),
					auditLogReason: ctx.get('auditLogReason'),
				}),
			);
		},
	);
	app.delete(
		`${BASE}/rules/:rule_id`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_QOS_RULE_DELETE),
		requireAuditLogReason,
		Validator('param', VoiceQosRuleIdParam),
		Validator('query', DeleteVoiceQosRuleQuery),
		OpenAPI({
			operationId: 'delete_admin_voice_qos_rule',
			summary: 'Delete a voice quality rule',
			responseSchema: DeleteVoiceQosRuleResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Deletes a voice quality rule when its stored version still matches the version query parameter, and fails with VOICE_QOS_RULE_VERSION_CONFLICT otherwise. A rule scoped to a direct message channel needs VOICE_QOS_DM_LIST. Needs an X-Audit-Log-Reason header. Creates audit log entry. Requires VOICE_QOS_RULE_DELETE permission.',
		}),
		async (ctx) => {
			return ctx.json(
				await qos(ctx).deleteRule(ctx.req.valid('param').rule_id, ctx.req.valid('query').version, {
					acls: ctx.get('adminUserAcls'),
					adminUserId: ctx.get('adminUserId'),
					auditLogReason: ctx.get('auditLogReason'),
				}),
			);
		},
	);
	app.get(
		`${BASE}/resolve`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.VOICE_QOS_RULE_LIST),
		Validator('query', ResolveVoiceQosQuery),
		OpenAPI({
			operationId: 'resolve_admin_voice_qos',
			summary: 'Explain voice quality limits',
			responseSchema: ResolveVoiceQosResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Resolves the effective voice quality policy of a person in a channel and explains which input decided each field. Requires VOICE_QOS_RULE_LIST permission.',
		}),
		async (ctx) => {
			const query = ctx.req.valid('query');
			if (query.guild_id === undefined) {
				requireDmListIfDmRoom(ctx, `dm_channel_${query.channel_id}`);
			}
			await recordAdminRead(ctx, {
				targetType: 'user',
				targetId: query.user_id,
				action: AdminAuditReadActions.RESOLVE_VOICE_QOS,
				metadata: {guild_id: query.guild_id, channel_id: query.channel_id},
			});
			return ctx.json(await qos(ctx).resolve(query));
		},
	);
	app.get(
		`${BASE}/profile`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.VOICE_QOS_PROFILE_LIST),
		OpenAPI({
			operationId: 'get_admin_voice_qos_profile',
			summary: 'Get the voice quality profile',
			responseSchema: VoiceQosProfileResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Gets the instance voice quality profile: the default mode, priority classes, priority by user trait, reserves, ladder timings, attestation and fallback limits. Requires VOICE_QOS_PROFILE_LIST permission.',
		}),
		async (ctx) => {
			const response = await qos(ctx).getProfile();
			await recordAdminRead(ctx, {
				targetType: 'voice_qos_profile',
				targetId: 0n,
				action: AdminAuditReadActions.GET_VOICE_QOS_PROFILE,
				metadata: {mode: response.profile.mode},
			});
			return ctx.json(response);
		},
	);
	app.put(
		`${BASE}/profile`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_QOS_PROFILE_UPDATE),
		requireAuditLogReason,
		Validator('json', PutVoiceQosProfileRequest),
		OpenAPI({
			operationId: 'put_admin_voice_qos_profile',
			summary: 'Replace the voice quality profile',
			requestSchema: PutVoiceQosProfileRequest,
			responseSchema: VoiceQosProfileResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Replaces the instance voice quality profile, fields left out taking their defaults, and resolves every live session again. Needs an X-Audit-Log-Reason header. Creates audit log entry. Requires VOICE_QOS_PROFILE_UPDATE permission.',
		}),
		async (ctx) => {
			return ctx.json(
				await qos(ctx).putProfile(ctx.req.valid('json'), {
					acls: ctx.get('adminUserAcls'),
					adminUserId: ctx.get('adminUserId'),
					auditLogReason: ctx.get('auditLogReason'),
				}),
			);
		},
	);
	app.get(
		`${BASE}/live/rooms`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.VOICE_QOS_LIVE_LIST),
		Validator('query', ListVoiceQosLiveRoomsQuery),
		OpenAPI({
			operationId: 'list_admin_voice_qos_live_rooms',
			summary: 'List live voice rooms with quality data',
			responseSchema: ListVoiceQosLiveRoomsResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Lists live rooms on voice servers with qos.v1, filtered on each server. A channel filter needs a channel that exists, and a guild ID sent with it must be its guild. Direct message calls are listed only with VOICE_QOS_DM_LIST. A server that cannot be reached is listed in nodes. Requires VOICE_QOS_LIVE_LIST permission.',
		}),
		async (ctx) => {
			const query = ctx.req.valid('query');
			const includeDm = query.include_dm === 'true';
			if (includeDm && !canListDmRooms(ctx)) {
				throw new MissingACLError(AdminACLs.VOICE_QOS_DM_LIST);
			}
			await recordAdminRead(ctx, {
				targetType: 'voice_qos_room',
				targetId: query.channel_id ?? query.guild_id ?? 0n,
				action: AdminAuditReadActions.LIST_VOICE_QOS_LIVE_ROOMS,
				metadata: {
					guild_id: query.guild_id,
					channel_id: query.channel_id,
					server_id: query.server_id,
					tier: query.tier,
					min_class: query.min_class,
					include_dm: includeDm,
				},
			});
			return ctx.json(await qos(ctx).listLiveRooms(query, includeDm));
		},
	);
	app.get(
		`${BASE}/live/rooms/:room`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.VOICE_QOS_LIVE_LIST),
		Validator('param', VoiceQosLiveRoomParam),
		OpenAPI({
			operationId: 'get_admin_voice_qos_live_room',
			summary: 'Get a live voice room with quality data',
			responseSchema: VoiceQosLiveSessionsResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Gets every session of one live room with its limits, measurements, grades, ladder levels and strikes. A direct message call also needs VOICE_QOS_DM_LIST. Requires VOICE_QOS_LIVE_LIST permission.',
		}),
		async (ctx) => {
			const {room} = ctx.req.valid('param');
			requireDmListIfDmRoom(ctx, room);
			await recordAdminRead(ctx, {
				targetType: 'voice_qos_room',
				targetId: 0n,
				action: AdminAuditReadActions.GET_VOICE_QOS_LIVE_ROOM,
				metadata: {room},
			});
			return ctx.json(await qos(ctx).getLiveRoom(room));
		},
	);
	app.get(
		`${BASE}/live/users/:user_id`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.VOICE_QOS_LIVE_LIST),
		Validator('param', VoiceQosUserIdParam),
		OpenAPI({
			operationId: 'get_admin_voice_qos_live_user',
			summary: "Get a person's live voice sessions",
			responseSchema: VoiceQosLiveUserSessionsResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Gets every live session of one person with limits, measurements, grades, ladder levels and strikes. Sessions in direct message calls are shown only with VOICE_QOS_DM_LIST and counted in hidden_dm_sessions otherwise. Requires VOICE_QOS_LIVE_LIST permission.',
		}),
		async (ctx) => {
			const {user_id} = ctx.req.valid('param');
			const includeDm = canListDmRooms(ctx);
			await recordAdminRead(ctx, {
				targetType: 'user',
				targetId: user_id,
				action: AdminAuditReadActions.GET_VOICE_QOS_LIVE_USER,
				metadata: {include_dm: includeDm},
			});
			return ctx.json(await qos(ctx).getLiveUser(user_id, includeDm));
		},
	);
	app.get(
		`${BASE}/live/premium-streams`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.VOICE_QOS_LIVE_LIST),
		OpenAPI({
			operationId: 'list_admin_voice_qos_premium_streams',
			summary: 'List live premium streams',
			responseSchema: ListVoiceQosPremiumStreamsResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Lists live screen shares and cameras that run above the standard tier, with what was granted and what the server measures. Direct message calls are listed only with VOICE_QOS_DM_LIST. Requires VOICE_QOS_LIVE_LIST permission.',
		}),
		async (ctx) => {
			const includeDm = canListDmRooms(ctx);
			await recordAdminRead(ctx, {
				targetType: 'voice_qos_room',
				targetId: 0n,
				action: AdminAuditReadActions.LIST_VOICE_QOS_PREMIUM_STREAMS,
				metadata: {include_dm: includeDm},
			});
			return ctx.json(await qos(ctx).listPremiumStreams(includeDm));
		},
	);
	app.post(
		`${BASE}/live/users/:user_id/actions`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_USER_MODIFY),
		requireAdminACL(AdminACLs.VOICE_QOS_LIVE_ACT),
		requireAuditLogReason,
		Validator('param', VoiceQosUserIdParam),
		Validator('json', VoiceQosLiveActionRequest),
		OpenAPI({
			operationId: 'act_admin_voice_qos_live_user',
			summary: "Reset a person's live voice quality state",
			requestSchema: VoiceQosLiveActionRequest,
			responseSchema: VoiceQosLiveActionResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Resets strikes or clears the enforcement ladder of a person on the voice servers they are on. This is transient, so use a rule for anything that must outlast a rejoin. Direct message calls need VOICE_QOS_DM_LIST: without it they are left alone and counted in hidden_dm_rooms, and a room that refers to one fails with MISSING_ACL. Needs an X-Audit-Log-Reason header. Creates audit log entry. Requires VOICE_QOS_LIVE_ACT permission.',
		}),
		async (ctx) => {
			return ctx.json(
				await qos(ctx).actOnLiveUser(
					ctx.req.valid('param').user_id,
					ctx.req.valid('json'),
					{
						acls: ctx.get('adminUserAcls'),
						adminUserId: ctx.get('adminUserId'),
						auditLogReason: ctx.get('auditLogReason'),
					},
					canListDmRooms(ctx),
				),
			);
		},
	);
	app.get(
		`${BASE}/events`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.VOICE_QOS_LIVE_LIST),
		Validator('query', ListVoiceQosEventsQuery),
		OpenAPI({
			operationId: 'list_admin_voice_qos_events',
			summary: 'List voice quality enforcement events',
			responseSchema: ListVoiceQosEventsResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Lists the enforcement history of the last 30 days for exactly one of user_id, guild_id or channel_id, oldest first. A guild lists only its own rooms. A person lists events in direct message calls only with VOICE_QOS_DM_LIST. A direct message channel, given as channel_id or guild_id, also needs VOICE_QOS_DM_LIST. An unknown channel_id fails with UNKNOWN_CHANNEL. Requires VOICE_QOS_LIVE_LIST permission.',
		}),
		async (ctx) => {
			const query = ctx.req.valid('query');
			const includeDm = canListDmRooms(ctx);
			const target = await qos(ctx).validateEventsQuery(query, includeDm);
			await recordAdminRead(ctx, {
				targetType: target.targetType,
				targetId: target.targetId,
				action: AdminAuditReadActions.LIST_VOICE_QOS_EVENTS,
				metadata: {
					since: query.since,
					limit: query.limit,
					...(target.targetType === 'user' && {include_dm: includeDm}),
				},
			});
			return ctx.json(await qos(ctx).listEvents(query, target));
		},
	);
	app.get(
		`${BASE}/nodes`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_VOICE_QOS_POLL),
		requireAdminACL(AdminACLs.VOICE_QOS_NODE_LIST),
		OpenAPI({
			operationId: 'list_admin_voice_qos_nodes',
			summary: 'List voice servers with quality state',
			responseSchema: ListVoiceQosNodesResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Lists every fluxer_voice server with its mode, freeze, capabilities, digests, drift, bounds, stored policy and session counts. Has no per-person data and is not audited. Requires VOICE_QOS_NODE_LIST permission.',
		}),
		async (ctx) => ctx.json(await qos(ctx).listNodes()),
	);
	app.get(
		`${BASE}/summary`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_VOICE_QOS_POLL),
		requireAdminACL(AdminACLs.VOICE_QOS_NODE_LIST),
		OpenAPI({
			operationId: 'get_admin_voice_qos_summary',
			summary: 'Get the voice quality summary',
			responseSchema: VoiceQosSummaryResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Gets fleet totals of voice quality: servers by mode, freezes, sessions by tier and class, sources by ladder level, drift, outbox depth and active rules. Has no per-person data and is not audited. Requires VOICE_QOS_NODE_LIST permission.',
		}),
		async (ctx) => ctx.json(await qos(ctx).getSummary()),
	);
	app.patch(
		`${BASE}/nodes/:server_id`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_QOS_NODE_UPDATE),
		requireAuditLogReason,
		Validator('param', VoiceQosServerIdParam),
		Validator('json', UpdateVoiceQosNodeRequest),
		OpenAPI({
			operationId: 'update_admin_voice_qos_node',
			summary: 'Update the quality policy of a voice server',
			requestSchema: UpdateVoiceQosNodeRequest,
			responseSchema: UpdateVoiceQosNodeResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Changes the mode, freeze, budgets, thresholds or reserves of one fluxer_voice server, stores them and pushes them to the server, which clamps them to its env bounds. A local freeze stays until it is lifted on the server. Needs an X-Audit-Log-Reason header. Creates audit log entry. Requires VOICE_QOS_NODE_UPDATE permission.',
		}),
		async (ctx) => {
			return ctx.json(
				await qos(ctx).updateNode(ctx.req.valid('param').server_id, ctx.req.valid('json'), {
					acls: ctx.get('adminUserAcls'),
					adminUserId: ctx.get('adminUserId'),
					auditLogReason: ctx.get('auditLogReason'),
				}),
			);
		},
	);
	app.post(
		`${BASE}/reconcile`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_QOS_NODE_UPDATE),
		requireAuditLogReason,
		Validator('json', ReconcileVoiceQosRequest),
		OpenAPI({
			operationId: 'reconcile_admin_voice_qos',
			summary: 'Reconcile voice quality now',
			requestSchema: ReconcileVoiceQosRequest,
			responseSchema: ReconcileVoiceQosResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Resolves the sessions of a scope again and pushes every policy whose digest differs, without waiting for the next reconcile round. A channel scope needs a channel that exists, and a direct message channel also needs VOICE_QOS_DM_LIST. Needs an X-Audit-Log-Reason header. Creates audit log entry. Requires VOICE_QOS_NODE_UPDATE permission.',
		}),
		async (ctx) => {
			return ctx.json(
				await qos(ctx).reconcile(ctx.req.valid('json'), {
					acls: ctx.get('adminUserAcls'),
					adminUserId: ctx.get('adminUserId'),
					auditLogReason: ctx.get('auditLogReason'),
				}),
			);
		},
	);
}
