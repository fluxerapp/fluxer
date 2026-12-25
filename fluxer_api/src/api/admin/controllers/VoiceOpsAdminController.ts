// SPDX-License-Identifier: AGPL-3.0-or-later

import {AdminAuditReadActions} from '@app/api/admin/AdminAuditActions';
import {recordAdminRead} from '@app/api/admin/AdminAuditRecorder';
import type {VoiceOpsAdminActor} from '@app/api/admin/services/AdminVoiceOpsService';
import {isVoiceOpsDmRoom} from '@app/api/admin/services/AdminVoiceOpsService';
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
	AdminVoiceOpsAutobalanceRequest,
	AdminVoiceOpsAutobalanceResponse,
	AdminVoiceOpsCanaryRequest,
	AdminVoiceOpsCanaryResponse,
	AdminVoiceOpsCancelRequest,
	AdminVoiceOpsDeletePinQuery,
	AdminVoiceOpsDrainRequest,
	AdminVoiceOpsDrainResponse,
	AdminVoiceOpsEvacuateResponse,
	AdminVoiceOpsExplainQuery,
	AdminVoiceOpsExplainResponse,
	AdminVoiceOpsJobCreateRequest,
	AdminVoiceOpsJobIdParam,
	AdminVoiceOpsJobResponse,
	AdminVoiceOpsJobResult,
	AdminVoiceOpsJobRoomsResponse,
	AdminVoiceOpsListJobsQuery,
	AdminVoiceOpsListJobsResponse,
	AdminVoiceOpsListNodesResponse,
	AdminVoiceOpsListPinsResponse,
	AdminVoiceOpsMovesRequest,
	AdminVoiceOpsMovesResponse,
	AdminVoiceOpsNodePatchRequest,
	AdminVoiceOpsNodeResponse,
	AdminVoiceOpsPaceLimitsRequest,
	AdminVoiceOpsPaceLimitsResponse,
	AdminVoiceOpsPinCreateRequest,
	AdminVoiceOpsPinIdParam,
	AdminVoiceOpsPinResponse,
	AdminVoiceOpsPinUpdateRequest,
	AdminVoiceOpsRevertRequest,
	AdminVoiceOpsRoomParam,
	AdminVoiceOpsServerIdParam,
	AdminVoiceOpsTopologyResponse,
	AdminVoiceOpsUndrainRequest,
	AdminVoiceOpsWeightsRequest,
	AdminVoiceOpsWeightsResponse,
} from '@fluxer/schema/src/domains/voice/VoiceOpsAdminSchemas';
import type {Context} from 'hono';
import {createMiddleware} from 'hono/factory';

const BASE = '/admin/voice/ops';

const REASON_NOTE = 'Needs an X-Audit-Log-Reason header. Creates audit log entry.';

const requireAuditLogReason = createMiddleware<HonoEnv>(async (ctx, next) => {
	if (ctx.get('auditLogReason') === null) {
		throw InputValidationError.create(HttpHeaders.X_AUDIT_LOG_REASON, 'This route needs an audit log reason');
	}
	await next();
});

function canListDm(ctx: Context<HonoEnv>): boolean {
	return hasAdminACL(ctx.get('adminUserAcls'), AdminACLs.VOICE_QOS_DM_LIST);
}

function actor(ctx: Context<HonoEnv>): VoiceOpsAdminActor {
	return {
		adminUserId: ctx.get('adminUserId'),
		auditLogReason: ctx.get('auditLogReason'),
		canListDm: canListDm(ctx),
	};
}

function ops(ctx: Context<HonoEnv>) {
	return ctx.get('adminService').voiceOpsService;
}

function requireDmAcl(ctx: Context<HonoEnv>): void {
	if (!canListDm(ctx)) throw new MissingACLError(AdminACLs.VOICE_QOS_DM_LIST);
}

function selectorNamesDmCalls(selector: {dm_calls?: unknown; exclude?: {dm_calls?: unknown}}): boolean {
	return selector.dm_calls !== undefined || selector.exclude?.dm_calls !== undefined;
}

export function VoiceOpsAdminController(app: HonoApp) {
	app.get(
		`${BASE}/nodes`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_VOICE_OPS_POLL),
		requireAdminACL(AdminACLs.VOICE_OPS_NODE_LIST),
		OpenAPI({
			operationId: 'list_admin_voice_ops_nodes',
			summary: 'List voice servers for operations',
			responseSchema: AdminVoiceOpsListNodesResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Lists fluxer_voice servers with their operator state, build, labels, capabilities, use, rooms, spanned rooms, links and the jobs running on them, and whether calls can be moved at all. Has no per-person data and is not audited. Requires VOICE_OPS_NODE_LIST permission.',
		}),
		async (ctx) => ctx.json(await ops(ctx).listNodes()),
	);
	app.patch(
		`${BASE}/nodes/:server_id`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_NODE_UPDATE),
		requireAuditLogReason,
		Validator('param', AdminVoiceOpsServerIdParam),
		Validator('json', AdminVoiceOpsNodePatchRequest),
		OpenAPI({
			operationId: 'update_admin_voice_ops_node',
			summary: 'Change the operator state of a voice server',
			requestSchema: AdminVoiceOpsNodePatchRequest,
			responseSchema: AdminVoiceOpsNodeResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Cordons, reactivates or puts a fluxer_voice server into maintenance, and changes its labels and migration mode. Maintenance is allowed only from drained. Fails with VOICE_OPS_STATE_TRANSITION_INVALID for any other step. ${REASON_NOTE} Requires VOICE_OPS_NODE_UPDATE permission.`,
		}),
		async (ctx) =>
			ctx.json(await ops(ctx).patchNode(ctx.req.valid('param').server_id, ctx.req.valid('json'), actor(ctx))),
	);
	app.post(
		`${BASE}/nodes/:server_id/drain`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_DRAIN_RUN),
		requireAuditLogReason,
		Validator('param', AdminVoiceOpsServerIdParam),
		Validator('json', AdminVoiceOpsDrainRequest),
		OpenAPI({
			operationId: 'drain_admin_voice_ops_node',
			summary: 'Drain a voice server',
			requestSchema: AdminVoiceOpsDrainRequest,
			responseSchema: AdminVoiceOpsDrainResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Stops new calls on a fluxer_voice server and either waits for its calls to end or moves every call off it, direct message calls included. dry_run plans the drain and saves nothing. Direct message calls in the plan are shown only with VOICE_QOS_DM_LIST. Fails with VOICE_MOVES_DISABLED, VOICE_MIGRATION_API_NOT_READY or VOICE_OPS_TABLES_MISSING when a move drain can't start. ${REASON_NOTE} Requires VOICE_OPS_DRAIN_RUN permission.`,
		}),
		async (ctx) => ctx.json(await ops(ctx).drain(ctx.req.valid('param').server_id, ctx.req.valid('json'), actor(ctx))),
	);
	app.post(
		`${BASE}/nodes/:server_id/evacuate`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_DRAIN_RUN),
		requireAuditLogReason,
		Validator('param', AdminVoiceOpsServerIdParam),
		OpenAPI({
			operationId: 'evacuate_admin_voice_ops_node',
			summary: 'Evacuate a voice server now',
			responseSchema: AdminVoiceOpsEvacuateResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Asks a fluxer_voice server over its signed control call to close every call at once and stop, as fluxer-voice drain --now does on the host. Clients rejoin elsewhere. Drain with mode move first to move calls without a rejoin. ${REASON_NOTE} Requires VOICE_OPS_DRAIN_RUN permission.`,
		}),
		async (ctx) => ctx.json(await ops(ctx).evacuateNode(ctx.req.valid('param').server_id, actor(ctx))),
	);
	app.put(
		`${BASE}/moves`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_NODE_UPDATE),
		requireAuditLogReason,
		Validator('json', AdminVoiceOpsMovesRequest),
		OpenAPI({
			operationId: 'put_admin_voice_ops_moves',
			summary: 'Turn moving calls on or off',
			requestSchema: AdminVoiceOpsMovesRequest,
			responseSchema: AdminVoiceOpsMovesResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Turns moving calls between voice servers on or off for the whole fleet. While it is off, move jobs and move drains are refused and a stopping server waits for its calls to end. Moves already running finish. ${REASON_NOTE} Requires VOICE_OPS_NODE_UPDATE permission.`,
		}),
		async (ctx) => ctx.json(await ops(ctx).putMoves(ctx.req.valid('json'), actor(ctx))),
	);
	app.post(
		`${BASE}/nodes/:server_id/undrain`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_DRAIN_RUN),
		requireAuditLogReason,
		Validator('param', AdminVoiceOpsServerIdParam),
		Validator('json', AdminVoiceOpsUndrainRequest),
		OpenAPI({
			operationId: 'undrain_admin_voice_ops_node',
			summary: 'Undrain a voice server',
			requestSchema: AdminVoiceOpsUndrainRequest,
			responseSchema: AdminVoiceOpsDrainResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Sets a fluxer_voice server back to active. rebalance back moves home the calls its last drain moved away, and fleet fills it from its region. dry_run plans that move and saves nothing. ${REASON_NOTE} Requires VOICE_OPS_DRAIN_RUN permission.`,
		}),
		async (ctx) =>
			ctx.json(await ops(ctx).undrain(ctx.req.valid('param').server_id, ctx.req.valid('json'), actor(ctx))),
	);
	app.post(
		`${BASE}/jobs`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_MOVE_RUN),
		requireAuditLogReason,
		Validator('json', AdminVoiceOpsJobCreateRequest),
		OpenAPI({
			operationId: 'create_admin_voice_ops_job',
			summary: 'Move, rebalance or gather calls',
			requestSchema: AdminVoiceOpsJobCreateRequest,
			responseSchema: AdminVoiceOpsJobResult,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Starts a job that moves the calls or people a selector picks onto a target, evens out load, or gathers a call onto one server. options.dry_run returns the plan with targets and warnings and saves nothing. options.action_id makes a retry return the first job. Without VOICE_QOS_DM_LIST a selector matches guild calls only and dm_calls is refused. Fails with VOICE_MIGRATION_CONFLICT when every selected call is already moving, VOICE_MIGRATION_API_NOT_READY, VOICE_MOVES_DISABLED or VOICE_OPS_TABLES_MISSING. ${REASON_NOTE} Requires VOICE_OPS_MOVE_RUN permission.`,
		}),
		async (ctx) => {
			const body = ctx.req.valid('json');
			if (selectorNamesDmCalls(body.selector)) requireDmAcl(ctx);
			return ctx.json(await ops(ctx).createJob(body, actor(ctx)));
		},
	);
	app.get(
		`${BASE}/jobs`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.VOICE_OPS_JOB_LIST),
		Validator('query', AdminVoiceOpsListJobsQuery),
		OpenAPI({
			operationId: 'list_admin_voice_ops_jobs',
			summary: 'List voice operations jobs',
			responseSchema: AdminVoiceOpsListJobsResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Lists voice operations jobs, newest first, filtered by state, kind and server. Selectors are shown as field names and counts. Requires VOICE_OPS_JOB_LIST permission.',
		}),
		async (ctx) => {
			const query = ctx.req.valid('query');
			const response = await ops(ctx).listJobs(query);
			await recordAdminRead(ctx, {
				targetType: 'voice_ops_job',
				targetId: 0n,
				action: AdminAuditReadActions.LIST_VOICE_OPS_JOBS,
				metadata: {
					state: query.state,
					kind: query.kind,
					node: query.node,
					active: query.active,
					result_count: response.jobs.length,
				},
			});
			return ctx.json(response);
		},
	);
	app.get(
		`${BASE}/jobs/:job_id`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_VOICE_OPS_POLL),
		requireAdminACL(AdminACLs.VOICE_OPS_JOB_LIST),
		Validator('param', AdminVoiceOpsJobIdParam),
		OpenAPI({
			operationId: 'get_admin_voice_ops_job',
			summary: 'Get a voice operations job',
			responseSchema: AdminVoiceOpsJobResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Gets the progress, counters and breaker state of one job. The selector is shown as field names and counts only, so this has no per-person data and is not audited. Fails with UNKNOWN_VOICE_OPS_JOB. Requires VOICE_OPS_JOB_LIST permission.',
		}),
		async (ctx) => ctx.json(await ops(ctx).getJob(ctx.req.valid('param').job_id)),
	);
	app.get(
		`${BASE}/jobs/:job_id/rooms`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.VOICE_OPS_JOB_LIST),
		Validator('param', AdminVoiceOpsJobIdParam),
		OpenAPI({
			operationId: 'list_admin_voice_ops_job_rooms',
			summary: 'List the calls of a voice operations job',
			responseSchema: AdminVoiceOpsJobRoomsResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Lists every call in a job with its step and outcome, and the full selector. Direct message calls and dm_calls values are shown only with VOICE_QOS_DM_LIST. Requires VOICE_OPS_JOB_LIST permission.',
		}),
		async (ctx) => {
			const {job_id} = ctx.req.valid('param');
			await recordAdminRead(ctx, {
				targetType: 'voice_ops_job',
				targetId: job_id,
				action: AdminAuditReadActions.GET_VOICE_OPS_JOB_ROOMS,
				metadata: {job_id: job_id.toString(), include_dm: canListDm(ctx)},
			});
			return ctx.json(await ops(ctx).jobRooms(job_id, canListDm(ctx)));
		},
	);
	app.post(
		`${BASE}/jobs/:job_id/pause`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_JOB_CONTROL),
		requireAuditLogReason,
		Validator('param', AdminVoiceOpsJobIdParam),
		OpenAPI({
			operationId: 'pause_admin_voice_ops_job',
			summary: 'Pause a voice operations job',
			responseSchema: AdminVoiceOpsJobResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Lets the people already moving finish and starts no new moves. The job keeps its calls for up to 10 minutes. Fails with VOICE_OPS_JOB_STATE_CONFLICT unless the job is planned or running. ${REASON_NOTE} Requires VOICE_OPS_JOB_CONTROL permission.`,
		}),
		async (ctx) => ctx.json(await ops(ctx).controlJob(ctx.req.valid('param').job_id, 'pause', actor(ctx))),
	);
	app.post(
		`${BASE}/jobs/:job_id/resume`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_JOB_CONTROL),
		requireAuditLogReason,
		Validator('param', AdminVoiceOpsJobIdParam),
		OpenAPI({
			operationId: 'resume_admin_voice_ops_job',
			summary: 'Resume a voice operations job',
			responseSchema: AdminVoiceOpsJobResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Starts a paused job again and clears its breaker. Fails with VOICE_OPS_JOB_STATE_CONFLICT unless the job is paused. ${REASON_NOTE} Requires VOICE_OPS_JOB_CONTROL permission.`,
		}),
		async (ctx) => ctx.json(await ops(ctx).controlJob(ctx.req.valid('param').job_id, 'resume', actor(ctx))),
	);
	app.post(
		`${BASE}/jobs/:job_id/cancel`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_JOB_CONTROL),
		requireAuditLogReason,
		Validator('param', AdminVoiceOpsJobIdParam),
		Validator('json', AdminVoiceOpsCancelRequest),
		OpenAPI({
			operationId: 'cancel_admin_voice_ops_job',
			summary: 'Cancel a voice operations job',
			requestSchema: AdminVoiceOpsCancelRequest,
			responseSchema: AdminVoiceOpsJobResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Stops a job. Calls it is in the middle of moving are taken back to where they were. Fails with VOICE_OPS_JOB_STATE_CONFLICT when the job already ended. ${REASON_NOTE} Requires VOICE_OPS_JOB_CONTROL permission.`,
		}),
		async (ctx) =>
			ctx.json(
				await ops(ctx).controlJob(
					ctx.req.valid('param').job_id,
					'cancel',
					actor(ctx),
					ctx.req.valid('json').finish_in_flight ?? true,
				),
			),
	);
	app.post(
		`${BASE}/jobs/:job_id/revert`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_JOB_CONTROL),
		requireAuditLogReason,
		Validator('param', AdminVoiceOpsJobIdParam),
		Validator('json', AdminVoiceOpsRevertRequest),
		OpenAPI({
			operationId: 'revert_admin_voice_ops_job',
			summary: 'Revert a voice operations job',
			requestSchema: AdminVoiceOpsRevertRequest,
			responseSchema: AdminVoiceOpsJobResult,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Starts a job that moves every call or person a finished job moved back to where it came from. dry_run returns the plan and saves nothing. Fails with VOICE_OPS_JOB_STATE_CONFLICT while the job still runs. ${REASON_NOTE} Requires VOICE_OPS_JOB_CONTROL permission.`,
		}),
		async (ctx) => ctx.json(await ops(ctx).revertJob(ctx.req.valid('param').job_id, ctx.req.valid('json'), actor(ctx))),
	);
	app.get(
		`${BASE}/rooms/:room/topology`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.VOICE_OPS_JOB_LIST),
		Validator('param', AdminVoiceOpsRoomParam),
		OpenAPI({
			operationId: 'get_admin_voice_ops_room_topology',
			summary: 'Get the servers of a call',
			responseSchema: AdminVoiceOpsTopologyResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Gets the home and satellites of a call, the job that has locked it, and what each server reports about its role, owners and links. A direct message call also needs VOICE_QOS_DM_LIST. Requires VOICE_OPS_JOB_LIST permission.',
		}),
		async (ctx) => {
			const {room} = ctx.req.valid('param');
			if (isVoiceOpsDmRoom(room)) requireDmAcl(ctx);
			await recordAdminRead(ctx, {
				targetType: 'voice_ops_room',
				targetId: 0n,
				action: AdminAuditReadActions.GET_VOICE_OPS_ROOM_TOPOLOGY,
				metadata: {room},
			});
			return ctx.json(await ops(ctx).topology(room));
		},
	);
	app.get(
		`${BASE}/placement/explain`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.VOICE_OPS_PIN_LIST),
		Validator('query', AdminVoiceOpsExplainQuery),
		OpenAPI({
			operationId: 'explain_admin_voice_ops_placement',
			summary: 'Explain voice server placement',
			responseSchema: AdminVoiceOpsExplainResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Scores every voice server for a new call, or for moving a live call, and shows the filters each one failed and the score terms. A direct message call, also one given by a channel_id without a guild, needs VOICE_QOS_DM_LIST too. Requires VOICE_OPS_PIN_LIST permission.',
		}),
		async (ctx) => {
			const query = ctx.req.valid('query');
			const subject = await ops(ctx).explainSubject(query);
			if (subject.dm) requireDmAcl(ctx);
			await recordAdminRead(ctx, {
				targetType: 'voice_ops_room',
				targetId: query.channel_id ?? query.guild_id ?? 0n,
				action: AdminAuditReadActions.EXPLAIN_VOICE_OPS_PLACEMENT,
				metadata: {
					room: query.room,
					guild_id: query.guild_id,
					channel_id: query.channel_id,
					region_id: query.region_id,
				},
			});
			return ctx.json(await ops(ctx).explain(query, subject));
		},
	);
	app.get(
		`${BASE}/pins`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.VOICE_OPS_PIN_LIST),
		OpenAPI({
			operationId: 'list_admin_voice_ops_pins',
			summary: 'List placement pins',
			responseSchema: AdminVoiceOpsListPinsResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Lists the placement pins that keep a guild, channel or direct message call on a server, pool or region, and the placement weights. Pins on direct message calls are shown only with VOICE_QOS_DM_LIST. Requires VOICE_OPS_PIN_LIST permission.',
		}),
		async (ctx) => {
			const response = await ops(ctx).listPins(canListDm(ctx));
			await recordAdminRead(ctx, {
				targetType: 'voice_ops_pin',
				targetId: 0n,
				action: AdminAuditReadActions.LIST_VOICE_OPS_PINS,
				metadata: {result_count: response.pins.length},
			});
			return ctx.json(response);
		},
	);
	app.get(
		`${BASE}/pins/:rule_id`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.VOICE_OPS_PIN_LIST),
		Validator('param', AdminVoiceOpsPinIdParam),
		OpenAPI({
			operationId: 'get_admin_voice_ops_pin',
			summary: 'Get a placement pin',
			responseSchema: AdminVoiceOpsPinResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Gets one placement pin. Fails with UNKNOWN_VOICE_OPS_PIN, also for a pin on a direct message call without VOICE_QOS_DM_LIST. Requires VOICE_OPS_PIN_LIST permission.',
		}),
		async (ctx) => {
			const {rule_id} = ctx.req.valid('param');
			await recordAdminRead(ctx, {
				targetType: 'voice_ops_pin',
				targetId: rule_id,
				action: AdminAuditReadActions.GET_VOICE_OPS_PIN,
				metadata: {rule_id: rule_id.toString()},
			});
			return ctx.json(await ops(ctx).getPin(rule_id, canListDm(ctx)));
		},
	);
	app.post(
		`${BASE}/pins`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_PIN_UPDATE),
		requireAuditLogReason,
		Validator('json', AdminVoiceOpsPinCreateRequest),
		OpenAPI({
			operationId: 'create_admin_voice_ops_pin',
			summary: 'Create a placement pin',
			requestSchema: AdminVoiceOpsPinCreateRequest,
			responseSchema: AdminVoiceOpsPinResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Keeps new calls of a guild, channel or direct message call on a server, pool or region, as a preference or a requirement. enforce_now on a requirement starts a job that moves live calls that break it. A pin on a direct message call also needs VOICE_QOS_DM_LIST. ${REASON_NOTE} Requires VOICE_OPS_PIN_UPDATE permission.`,
		}),
		async (ctx) => {
			const body = ctx.req.valid('json');
			if (body.subject.kind === 'dm_call') requireDmAcl(ctx);
			return ctx.json(await ops(ctx).createPin(body, actor(ctx)));
		},
	);
	app.patch(
		`${BASE}/pins/:rule_id`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_PIN_UPDATE),
		requireAuditLogReason,
		Validator('param', AdminVoiceOpsPinIdParam),
		Validator('json', AdminVoiceOpsPinUpdateRequest),
		OpenAPI({
			operationId: 'update_admin_voice_ops_pin',
			summary: 'Update a placement pin',
			requestSchema: AdminVoiceOpsPinUpdateRequest,
			responseSchema: AdminVoiceOpsPinResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Changes a placement pin when its stored version still matches version, and fails with VOICE_OPS_PIN_VERSION_CONFLICT otherwise. ${REASON_NOTE} Requires VOICE_OPS_PIN_UPDATE permission.`,
		}),
		async (ctx) =>
			ctx.json(await ops(ctx).updatePin(ctx.req.valid('param').rule_id, ctx.req.valid('json'), actor(ctx))),
	);
	app.delete(
		`${BASE}/pins/:rule_id`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_PIN_UPDATE),
		requireAuditLogReason,
		Validator('param', AdminVoiceOpsPinIdParam),
		Validator('query', AdminVoiceOpsDeletePinQuery),
		OpenAPI({
			operationId: 'delete_admin_voice_ops_pin',
			summary: 'Delete a placement pin',
			responseSchema: AdminVoiceOpsPinResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Deletes a placement pin when its stored version still matches the version query parameter, and fails with VOICE_OPS_PIN_VERSION_CONFLICT otherwise. Calls already placed stay where they are. ${REASON_NOTE} Requires VOICE_OPS_PIN_UPDATE permission.`,
		}),
		async (ctx) =>
			ctx.json(await ops(ctx).deletePin(ctx.req.valid('param').rule_id, ctx.req.valid('query').version, actor(ctx))),
	);
	app.put(
		`${BASE}/placement/weights`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_PIN_UPDATE),
		requireAuditLogReason,
		Validator('json', AdminVoiceOpsWeightsRequest),
		OpenAPI({
			operationId: 'put_admin_voice_ops_placement_weights',
			summary: 'Replace the placement weights',
			requestSchema: AdminVoiceOpsWeightsRequest,
			responseSchema: AdminVoiceOpsWeightsResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Replaces the weights of the placement score. A weight left out goes back to its default. ${REASON_NOTE} Requires VOICE_OPS_PIN_UPDATE permission.`,
		}),
		async (ctx) => ctx.json(await ops(ctx).putWeights(ctx.req.valid('json'), actor(ctx))),
	);
	app.get(
		`${BASE}/canary`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_VOICE_OPS_POLL),
		requireAdminACL(AdminACLs.VOICE_OPS_NODE_LIST),
		OpenAPI({
			operationId: 'get_admin_voice_ops_canary',
			summary: 'Get the voice server canary',
			responseSchema: AdminVoiceOpsCanaryResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Gets the running canary, the share of new calls it takes, its guard and who set it. Has no per-person data and is not audited. Requires VOICE_OPS_NODE_LIST permission.',
		}),
		async (ctx) => ctx.json(await ops(ctx).getCanary()),
	);
	app.put(
		`${BASE}/canary`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_CANARY_UPDATE),
		requireAuditLogReason,
		Validator('json', AdminVoiceOpsCanaryRequest),
		OpenAPI({
			operationId: 'put_admin_voice_ops_canary',
			summary: 'Start or change the voice server canary',
			requestSchema: AdminVoiceOpsCanaryRequest,
			responseSchema: AdminVoiceOpsCanaryResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Sends weight_percent of new calls to the canary servers and keeps every other new call off them. fill_rooms also moves that share of live calls in their regions onto them. When moved people fall back or calls fail past the guard, the canary stops by itself. ${REASON_NOTE} Requires VOICE_OPS_CANARY_UPDATE permission.`,
		}),
		async (ctx) => ctx.json(await ops(ctx).putCanary(ctx.req.valid('json'), actor(ctx))),
	);
	app.post(
		`${BASE}/canary/promote`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_CANARY_UPDATE),
		requireAuditLogReason,
		OpenAPI({
			operationId: 'promote_admin_voice_ops_canary',
			summary: 'Promote the voice server canary',
			responseSchema: AdminVoiceOpsCanaryResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Ends the canary and lets its servers take new calls like any other. Fails with VOICE_OPS_CANARY_NOT_RUNNING. ${REASON_NOTE} Requires VOICE_OPS_CANARY_UPDATE permission.`,
		}),
		async (ctx) => ctx.json(await ops(ctx).promoteCanary(actor(ctx))),
	);
	app.post(
		`${BASE}/canary/abort`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_CANARY_UPDATE),
		requireAuditLogReason,
		OpenAPI({
			operationId: 'abort_admin_voice_ops_canary',
			summary: 'Abort the voice server canary',
			responseSchema: AdminVoiceOpsCanaryResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Ends the canary, stops its fill job and drains its servers, moving their calls off when moves are on and waiting for them to end otherwise. Fails with VOICE_OPS_CANARY_NOT_RUNNING. ${REASON_NOTE} Requires VOICE_OPS_CANARY_UPDATE permission.`,
		}),
		async (ctx) => ctx.json(await ops(ctx).abortCanary(actor(ctx))),
	);
	app.get(
		`${BASE}/autobalance`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_LOOKUP),
		requireAdminACL(AdminACLs.VOICE_OPS_NODE_LIST),
		OpenAPI({
			operationId: 'get_admin_voice_ops_autobalance',
			summary: 'Get the automatic balance policy',
			responseSchema: AdminVoiceOpsAutobalanceResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description:
				'Gets the policy that evens out voice servers on a schedule, its last job and the pace limits. Requires VOICE_OPS_NODE_LIST permission.',
		}),
		async (ctx) => {
			const response = await ops(ctx).getAutobalance();
			await recordAdminRead(ctx, {
				targetType: 'voice_ops_policy',
				targetId: 0n,
				action: AdminAuditReadActions.GET_VOICE_OPS_AUTOBALANCE,
				metadata: {enabled: response.autobalance?.enabled ?? false},
			});
			return ctx.json(response);
		},
	);
	app.put(
		`${BASE}/autobalance`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_AUTOBALANCE_UPDATE),
		requireAuditLogReason,
		Validator('json', AdminVoiceOpsAutobalanceRequest),
		OpenAPI({
			operationId: 'put_admin_voice_ops_autobalance',
			summary: 'Replace the automatic balance policy',
			requestSchema: AdminVoiceOpsAutobalanceRequest,
			responseSchema: AdminVoiceOpsAutobalanceResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Turns the scheduled rebalance on or off and sets its scope, band, interval and move limit. It moves nothing while moving calls is turned off. ${REASON_NOTE} Requires VOICE_OPS_AUTOBALANCE_UPDATE permission.`,
		}),
		async (ctx) => ctx.json(await ops(ctx).putAutobalance(ctx.req.valid('json'), actor(ctx))),
	);
	app.put(
		`${BASE}/pace-limits`,
		RateLimitMiddleware(RateLimitConfigs.ADMIN_GUILD_MODIFY),
		requireAdminACL(AdminACLs.VOICE_OPS_AUTOBALANCE_UPDATE),
		requireAuditLogReason,
		Validator('json', AdminVoiceOpsPaceLimitsRequest),
		OpenAPI({
			operationId: 'put_admin_voice_ops_pace_limits',
			summary: 'Replace the pace limits',
			requestSchema: AdminVoiceOpsPaceLimitsRequest,
			responseSchema: AdminVoiceOpsPaceLimitsResponse,
			statusCode: 200,
			security: 'adminApiKey',
			tags: 'Admin',
			description: `Replaces the ceilings a job's pace is clamped to. A limit left out goes back to its maximum. ${REASON_NOTE} Requires VOICE_OPS_AUTOBALANCE_UPDATE permission.`,
		}),
		async (ctx) => ctx.json(await ops(ctx).putPaceLimits(ctx.req.valid('json'), actor(ctx))),
	);
}
