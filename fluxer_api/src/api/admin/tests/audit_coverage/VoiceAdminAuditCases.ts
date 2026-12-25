// SPDX-License-Identifier: AGPL-3.0-or-later

import type {AdminAuditCoverageCase} from '@app/api/admin/tests/audit_coverage/AdminAuditCoverage';
import {createTestAccount, type TestAccount} from '@app/api/auth/tests/AuthTestUtils';
import {createDmChannel, createFriendship} from '@app/api/channel/tests/ChannelTestUtils';
import {createChannel, createGuild} from '@app/api/guild/tests/GuildTestUtils';
import {ensureSessionStarted} from '@app/api/message/tests/MessageTestUtils';
import type {ApiTestHarness} from '@app/api/test/ApiTestHarness';
import {HTTP_STATUS} from '@app/api/test/TestConstants';
import {createBuilder} from '@app/api/test/TestRequestBuilder';
import {VoiceOpsJobRepository} from '@app/api/voice/ops/VoiceOpsJobRepository';
import {AdminACLs} from '@fluxer/constants/src/AdminACLs';
import {expect} from 'vitest';

const REGION_ID = 'coverage-region';
const REGION_NAME = 'Coverage Region';
const SERVER_ID = 'coverage-server';
const SERVER_ENDPOINT = 'wss://voice-coverage.example.com/livekit';

async function createRegion(harness: ApiTestHarness, admin: TestAccount): Promise<void> {
	await createBuilder(harness, admin.token)
		.post('/admin/voice/regions')
		.body({id: REGION_ID, name: REGION_NAME, emoji: ':earth_africa:', latitude: 1, longitude: 2})
		.expect(HTTP_STATUS.OK)
		.execute();
}

async function createRegionWithServer(harness: ApiTestHarness, admin: TestAccount): Promise<void> {
	await createRegion(harness, admin);
	await createBuilder(harness, admin.token)
		.post(`/admin/voice/regions/${REGION_ID}/servers`)
		.body({
			server_id: SERVER_ID,
			endpoint: SERVER_ENDPOINT,
			api_key: 'coverage-api-key',
			api_secret: 'coverage-api-secret',
		})
		.expect(HTTP_STATUS.OK)
		.execute();
}

const QOS_BASE = '/admin/voice/qos';
const QOS_REASON = 'Voice quality coverage';
const QOS_SERVER_ID = 'coverage-fluxer-voice';

interface CoverageQosRule {
	rule: {rule_id: string; version: number};
}

async function createQosRule(harness: ApiTestHarness, admin: TestAccount, userId: string): Promise<CoverageQosRule> {
	return createBuilder<CoverageQosRule>(harness, admin.token)
		.post(`${QOS_BASE}/rules`)
		.header('X-Audit-Log-Reason', QOS_REASON)
		.body(qosCapBody(userId))
		.expect(HTTP_STATUS.OK)
		.execute();
}

function qosCapBody(userId: string) {
	return {
		subject: {kind: 'user', id: userId},
		scope: {kind: 'global'},
		effect: 'cap',
		cap_class: 'staff',
		fields: {screen_max_bitrate_bps: 2_500_000},
	};
}

async function createFluxerVoiceServer(harness: ApiTestHarness, admin: TestAccount): Promise<void> {
	await createRegion(harness, admin);
	await createBuilder(harness, admin.token)
		.post(`/admin/voice/regions/${REGION_ID}/servers`)
		.body({
			server_id: QOS_SERVER_ID,
			endpoint: 'wss://voice-qos.invalid',
			api_key: 'coverage-qos-api-key',
			api_secret: 'coverage-qos-api-secret',
			backend: 'fluxer_voice',
			media_origin: 'https://voice-qos.invalid:7900',
		})
		.expect(HTTP_STATUS.OK)
		.execute();
	await opsWrite(harness, admin, 'post', `${OPS_BASE}/nodes/${QOS_SERVER_ID}/undrain`, {});
}

const VoiceQosAdminAuditCases: ReadonlyArray<AdminAuditCoverageCase> = [
	{
		method: 'GET',
		route: `${QOS_BASE}/rules`,
		async prepare({harness, admin}) {
			const target = await createTestAccount(harness);
			await createQosRule(harness, admin, target.userId);
			return {
				request: {path: `${QOS_BASE}/rules?effect=cap&active=true`},
				expected: {
					action: 'list_voice_qos_rules',
					targetType: 'voice_qos_rule',
					targetId: '0',
					metadata: {effect: 'cap', active: 'true', result_count: '1', hidden_dm_rules: '0'},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${QOS_BASE}/rules/preview`,
		access: 'read',
		async prepare({harness}) {
			const target = await createTestAccount(harness);
			return {
				request: {path: `${QOS_BASE}/rules/preview`, body: {rule: qosCapBody(target.userId)}},
				expected: {
					action: 'preview_voice_qos_rule',
					targetType: 'voice_qos_rule',
					targetId: '0',
					metadata: {subject: `user:${target.userId}`, scope: 'global', effect: 'cap'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${QOS_BASE}/rules/:rule_id`,
		async prepare({harness, admin}) {
			const target = await createTestAccount(harness);
			const created = await createQosRule(harness, admin, target.userId);
			return {
				request: {path: `${QOS_BASE}/rules/${created.rule.rule_id}`},
				expected: {
					action: 'get_voice_qos_rule',
					targetType: 'voice_qos_rule',
					targetId: created.rule.rule_id,
					metadata: {rule_id: created.rule.rule_id},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${QOS_BASE}/rules`,
		async prepare({harness}) {
			const target = await createTestAccount(harness);
			return {
				request: {path: `${QOS_BASE}/rules`, body: qosCapBody(target.userId)},
				expected: {
					action: 'create_voice_qos_rule',
					targetType: 'voice_qos_rule',
					targetId: expect.any(String),
					metadata: {
						subject: `user:${target.userId}`,
						scope: 'global',
						effect: 'cap',
						version: '1',
						after: expect.any(String),
					},
				},
			};
		},
	},
	{
		method: 'PATCH',
		route: `${QOS_BASE}/rules/:rule_id`,
		async prepare({harness, admin}) {
			const target = await createTestAccount(harness);
			const created = await createQosRule(harness, admin, target.userId);
			return {
				request: {
					path: `${QOS_BASE}/rules/${created.rule.rule_id}`,
					body: {version: created.rule.version, note: 'Reported for flashing'},
				},
				expected: {
					action: 'update_voice_qos_rule',
					targetType: 'voice_qos_rule',
					targetId: created.rule.rule_id,
					metadata: {
						subject: `user:${target.userId}`,
						scope: 'global',
						effect: 'cap',
						version: '2',
						changed: 'note',
						before: expect.any(String),
						after: expect.any(String),
					},
				},
			};
		},
	},
	{
		method: 'DELETE',
		route: `${QOS_BASE}/rules/:rule_id`,
		async prepare({harness, admin}) {
			const target = await createTestAccount(harness);
			const created = await createQosRule(harness, admin, target.userId);
			return {
				request: {path: `${QOS_BASE}/rules/${created.rule.rule_id}?version=${created.rule.version}`},
				expected: {
					action: 'delete_voice_qos_rule',
					targetType: 'voice_qos_rule',
					targetId: created.rule.rule_id,
					metadata: {
						subject: `user:${target.userId}`,
						scope: 'global',
						effect: 'cap',
						version: '1',
						before: expect.any(String),
					},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${QOS_BASE}/resolve`,
		async prepare({harness, admin}) {
			const guild = await createGuild(harness, admin.token, 'Coverage voice quality');
			const channel = await createChannel(harness, admin.token, guild.id, 'coverage-voice', 2);
			return {
				request: {path: `${QOS_BASE}/resolve?user_id=${admin.userId}&guild_id=${guild.id}&channel_id=${channel.id}`},
				expected: {
					action: 'resolve_voice_qos',
					targetType: 'user',
					targetId: admin.userId,
					metadata: {guild_id: guild.id, channel_id: channel.id},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${QOS_BASE}/profile`,
		async prepare() {
			return {
				request: {path: `${QOS_BASE}/profile`},
				expected: {
					action: 'get_voice_qos_profile',
					targetType: 'voice_qos_profile',
					targetId: '0',
					metadata: {mode: 'observe'},
				},
			};
		},
	},
	{
		method: 'PUT',
		route: `${QOS_BASE}/profile`,
		async prepare() {
			return {
				request: {path: `${QOS_BASE}/profile`, body: {mode: 'hint'}},
				expected: {
					action: 'update_voice_qos_profile',
					targetType: 'voice_qos_profile',
					targetId: '0',
					metadata: {changed: 'mode', before: expect.any(String), after: expect.any(String)},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${QOS_BASE}/live/rooms`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			return {
				request: {path: `${QOS_BASE}/live/rooms`},
				expected: {
					action: 'list_voice_qos_live_rooms',
					targetType: 'voice_qos_room',
					targetId: '0',
					metadata: {include_dm: 'false'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${QOS_BASE}/live/rooms/:room`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			return {
				request: {path: `${QOS_BASE}/live/rooms/guild_1_channel_2`},
				expected: {
					action: 'get_voice_qos_live_room',
					targetType: 'voice_qos_room',
					targetId: '0',
					metadata: {room: 'guild_1_channel_2'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${QOS_BASE}/live/users/:user_id`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			const target = await createTestAccount(harness);
			return {
				request: {path: `${QOS_BASE}/live/users/${target.userId}`},
				expected: {
					action: 'get_voice_qos_live_user',
					targetType: 'user',
					targetId: target.userId,
					metadata: {include_dm: 'true'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${QOS_BASE}/live/users/:user_id`,
		name: 'without voice:qos_dm:list',
		callerAcls: [AdminACLs.VOICE_QOS_LIVE_LIST],
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			const target = await createTestAccount(harness);
			return {
				request: {path: `${QOS_BASE}/live/users/${target.userId}`},
				expected: {
					action: 'get_voice_qos_live_user',
					targetType: 'user',
					targetId: target.userId,
					metadata: {include_dm: 'false'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${QOS_BASE}/live/premium-streams`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			return {
				request: {path: `${QOS_BASE}/live/premium-streams`},
				expected: {
					action: 'list_voice_qos_premium_streams',
					targetType: 'voice_qos_room',
					targetId: '0',
					metadata: {include_dm: 'true'},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${QOS_BASE}/live/users/:user_id/actions`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			const target = await createTestAccount(harness);
			return {
				request: {path: `${QOS_BASE}/live/users/${target.userId}/actions`, body: {action: 'reset_strikes'}},
				expected: {
					action: 'reset_voice_qos_strikes',
					targetType: 'user',
					targetId: target.userId,
					metadata: {rooms: '0', applied: '0', unreachable_nodes: '1', include_dm: 'true', hidden_dm_rooms: '0'},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${QOS_BASE}/live/users/:user_id/actions`,
		name: 'without voice:qos_dm:list',
		callerAcls: [AdminACLs.VOICE_QOS_LIVE_ACT],
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			const target = await createTestAccount(harness);
			return {
				request: {path: `${QOS_BASE}/live/users/${target.userId}/actions`, body: {action: 'clear_ladder'}},
				expected: {
					action: 'clear_voice_qos_ladder',
					targetType: 'user',
					targetId: target.userId,
					metadata: {rooms: '0', applied: '0', unreachable_nodes: '1', include_dm: 'false', hidden_dm_rooms: '0'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${QOS_BASE}/events`,
		async prepare({harness}) {
			const target = await createTestAccount(harness);
			return {
				request: {path: `${QOS_BASE}/events?user_id=${target.userId}`},
				expected: {
					action: 'list_voice_qos_events',
					targetType: 'user',
					targetId: target.userId,
					metadata: {limit: '100', include_dm: 'true'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${QOS_BASE}/events`,
		name: 'person without voice:qos_dm:list',
		callerAcls: [AdminACLs.VOICE_QOS_LIVE_LIST],
		async prepare({harness}) {
			const target = await createTestAccount(harness);
			return {
				request: {path: `${QOS_BASE}/events?user_id=${target.userId}`},
				expected: {
					action: 'list_voice_qos_events',
					targetType: 'user',
					targetId: target.userId,
					metadata: {limit: '100', include_dm: 'false'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${QOS_BASE}/events`,
		name: 'direct message channel given as guild_id',
		async prepare({harness}) {
			const caller = await createTestAccount(harness);
			const friend = await createTestAccount(harness);
			await ensureSessionStarted(harness, caller.token);
			await ensureSessionStarted(harness, friend.token);
			await createFriendship(harness, caller, friend);
			const dm = await createDmChannel(harness, caller.token, friend.userId);
			return {
				request: {path: `${QOS_BASE}/events?guild_id=${dm.id}`},
				expected: {
					action: 'list_voice_qos_events',
					targetType: 'channel',
					targetId: dm.id,
					metadata: {limit: '100'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${QOS_BASE}/nodes`,
		exempt: true,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			return {request: {path: `${QOS_BASE}/nodes`}};
		},
	},
	{
		method: 'GET',
		route: `${QOS_BASE}/summary`,
		exempt: true,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			return {request: {path: `${QOS_BASE}/summary`}};
		},
	},
	{
		method: 'PATCH',
		route: `${QOS_BASE}/nodes/:server_id`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			return {
				request: {path: `${QOS_BASE}/nodes/${QOS_SERVER_ID}`, body: {mode: 'observe', freeze: true}},
				expected: {
					action: 'update_voice_qos_node',
					targetType: 'voice_qos_node',
					targetId: '0',
					metadata: {
						server_id: QOS_SERVER_ID,
						region_id: REGION_ID,
						changed: 'frozen,mode',
						before: expect.any(String),
						after: expect.any(String),
					},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${QOS_BASE}/reconcile`,
		async prepare() {
			return {
				request: {path: `${QOS_BASE}/reconcile`, body: {scope: 'all'}},
				expected: {
					action: 'reconcile_voice_qos',
					targetType: 'voice_qos_node',
					targetId: '0',
					metadata: {scope: 'all', queued: 'false'},
				},
			};
		},
	},
];

const OPS_BASE = '/admin/voice/ops';
const OPS_GUILD_ID = '1234567890123456';
const OPS_CANARY = {
	build: 'voice-2026.11.27',
	nodes: [QOS_SERVER_ID],
	weight_percent: 10,
	fill_rooms: false,
	guard: {fell_back_permille: 50, failure_permille: 100},
};

interface CoverageOpsJob {
	job: {job_id: string; state: string} | null;
}

interface CoverageOpsPin {
	pin: {rule_id: string; version: number};
}

async function opsWrite<T>(
	harness: ApiTestHarness,
	admin: TestAccount,
	method: 'post' | 'put',
	path: string,
	body: unknown,
): Promise<T> {
	return createBuilder<T>(harness, admin.token)
		[method](path)
		.header('X-Audit-Log-Reason', 'Voice operations coverage')
		.body(body)
		.expect(HTTP_STATUS.OK)
		.execute();
}

async function createOpsJob(harness: ApiTestHarness, admin: TestAccount): Promise<string> {
	await createFluxerVoiceServer(harness, admin);
	const created = await opsWrite<CoverageOpsJob>(harness, admin, 'post', `${OPS_BASE}/jobs`, {
		kind: 'move',
		selector: {guilds: [OPS_GUILD_ID]},
		target: {auto: true},
	});
	return created.job!.job_id;
}

async function finishOpsJob(jobId: string): Promise<void> {
	const store = new VoiceOpsJobRepository();
	const job = await store.get(jobId);
	await store.update({...job!, state: 'done', version: job!.version + 1, finishedAt: Date.now()});
}

async function createOpsPin(harness: ApiTestHarness, admin: TestAccount): Promise<CoverageOpsPin['pin']> {
	const created = await opsWrite<CoverageOpsPin>(harness, admin, 'post', `${OPS_BASE}/pins`, {
		subject: {kind: 'guild', id: OPS_GUILD_ID},
		target: {region: REGION_ID},
		mode: 'prefer',
	});
	return created.pin;
}

const VoiceOpsAdminAuditCases: ReadonlyArray<AdminAuditCoverageCase> = [
	{
		method: 'GET',
		route: `${OPS_BASE}/nodes`,
		exempt: true,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			return {request: {path: `${OPS_BASE}/nodes`}};
		},
	},
	{
		method: 'PATCH',
		route: `${OPS_BASE}/nodes/:server_id`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			return {
				request: {path: `${OPS_BASE}/nodes/${QOS_SERVER_ID}`, body: {state: 'cordoned'}},
				expected: {
					action: 'update_voice_ops_node',
					targetType: 'voice_ops_node',
					targetId: '0',
					metadata: {
						server_id: QOS_SERVER_ID,
						region_id: REGION_ID,
						changed: 'admin_state',
						before: expect.any(String),
						after: expect.any(String),
					},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${OPS_BASE}/nodes/:server_id/drain`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			return {
				request: {path: `${OPS_BASE}/nodes/${QOS_SERVER_ID}/drain`, body: {mode: 'wait'}},
				expected: {
					action: 'drain_voice_ops_node',
					targetType: 'voice_ops_node',
					targetId: '0',
					metadata: {
						server_id: QOS_SERVER_ID,
						region_id: REGION_ID,
						mode: 'wait',
						job_id: expect.any(String),
						existing: 'false',
						rooms: '0',
					},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${OPS_BASE}/nodes/:server_id/drain`,
		name: 'dry run',
		access: 'read',
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			return {
				request: {path: `${OPS_BASE}/nodes/${QOS_SERVER_ID}/drain`, body: {mode: 'move', dry_run: true}},
				expected: {
					action: 'preview_voice_ops_drain',
					targetType: 'voice_ops_node',
					targetId: '0',
					metadata: {server_id: QOS_SERVER_ID, mode: 'move'},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${OPS_BASE}/nodes/:server_id/evacuate`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			return {
				request: {path: `${OPS_BASE}/nodes/${QOS_SERVER_ID}/evacuate`},
				expected: {
					action: 'evacuate_voice_ops_node',
					targetType: 'voice_ops_node',
					targetId: '0',
					metadata: {server_id: QOS_SERVER_ID, region_id: REGION_ID, outcome: expect.any(String)},
				},
			};
		},
	},
	{
		method: 'PUT',
		route: `${OPS_BASE}/moves`,
		async prepare() {
			return {
				request: {path: `${OPS_BASE}/moves`, body: {enabled: true}},
				expected: {
					action: 'update_voice_ops_moves',
					targetType: 'voice_ops_policy',
					targetId: '0',
					metadata: {before: 'false', after: 'true'},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${OPS_BASE}/nodes/:server_id/undrain`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			return {
				request: {path: `${OPS_BASE}/nodes/${QOS_SERVER_ID}/undrain`, body: {}},
				expected: {
					action: 'undrain_voice_ops_node',
					targetType: 'voice_ops_node',
					targetId: '0',
					metadata: {server_id: QOS_SERVER_ID, region_id: REGION_ID, rebalance: 'none'},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${OPS_BASE}/nodes/:server_id/undrain`,
		name: 'dry run',
		access: 'read',
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			return {
				request: {
					path: `${OPS_BASE}/nodes/${QOS_SERVER_ID}/undrain`,
					body: {rebalance: 'fleet', dry_run: true},
				},
				expected: {
					action: 'preview_voice_ops_undrain',
					targetType: 'voice_ops_node',
					targetId: '0',
					metadata: {server_id: QOS_SERVER_ID, rebalance: 'fleet'},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${OPS_BASE}/jobs`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			const selector = {guilds: [OPS_GUILD_ID]};
			return {
				request: {path: `${OPS_BASE}/jobs`, body: {kind: 'move', selector, target: {region: REGION_ID}}},
				expected: {
					action: 'create_voice_ops_job',
					targetType: 'voice_ops_job',
					targetId: expect.any(String),
					metadata: {
						kind: 'move',
						granularity: 'room',
						selector_fields: 'guilds',
						target: `region:${REGION_ID}`,
						selector: JSON.stringify(selector),
						existing: 'false',
						rooms: '0',
					},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${OPS_BASE}/jobs`,
		name: 'dry run',
		access: 'read',
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			return {
				request: {
					path: `${OPS_BASE}/jobs`,
					body: {kind: 'rebalance', selector: {regions: [REGION_ID]}, options: {dry_run: true}},
				},
				expected: {
					action: 'preview_voice_ops_job',
					targetType: 'voice_ops_job',
					targetId: '0',
					metadata: {kind: 'rebalance', granularity: 'room', selector_fields: 'regions'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${OPS_BASE}/jobs`,
		async prepare({harness, admin}) {
			await createOpsJob(harness, admin);
			return {
				request: {path: `${OPS_BASE}/jobs?kind=move`},
				expected: {
					action: 'list_voice_ops_jobs',
					targetType: 'voice_ops_job',
					targetId: '0',
					metadata: {kind: 'move', result_count: '1'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${OPS_BASE}/jobs/:job_id`,
		exempt: true,
		async prepare({harness, admin}) {
			const jobId = await createOpsJob(harness, admin);
			return {request: {path: `${OPS_BASE}/jobs/${jobId}`}};
		},
	},
	{
		method: 'GET',
		route: `${OPS_BASE}/jobs/:job_id/rooms`,
		async prepare({harness, admin}) {
			const jobId = await createOpsJob(harness, admin);
			return {
				request: {path: `${OPS_BASE}/jobs/${jobId}/rooms`},
				expected: {
					action: 'get_voice_ops_job_rooms',
					targetType: 'voice_ops_job',
					targetId: jobId,
					metadata: {job_id: jobId, include_dm: 'true'},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${OPS_BASE}/jobs/:job_id/pause`,
		async prepare({harness, admin}) {
			const jobId = await createOpsJob(harness, admin);
			return {
				request: {path: `${OPS_BASE}/jobs/${jobId}/pause`},
				expected: {
					action: 'pause_voice_ops_job',
					targetType: 'voice_ops_job',
					targetId: jobId,
					metadata: {job_id: jobId, kind: 'move', before: 'planned', after: 'paused'},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${OPS_BASE}/jobs/:job_id/resume`,
		async prepare({harness, admin}) {
			const jobId = await createOpsJob(harness, admin);
			await opsWrite(harness, admin, 'post', `${OPS_BASE}/jobs/${jobId}/pause`, undefined);
			return {
				request: {path: `${OPS_BASE}/jobs/${jobId}/resume`},
				expected: {
					action: 'resume_voice_ops_job',
					targetType: 'voice_ops_job',
					targetId: jobId,
					metadata: {job_id: jobId, kind: 'move', before: 'paused', after: 'running'},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${OPS_BASE}/jobs/:job_id/cancel`,
		async prepare({harness, admin}) {
			const jobId = await createOpsJob(harness, admin);
			return {
				request: {path: `${OPS_BASE}/jobs/${jobId}/cancel`, body: {finish_in_flight: false}},
				expected: {
					action: 'cancel_voice_ops_job',
					targetType: 'voice_ops_job',
					targetId: jobId,
					metadata: {
						job_id: jobId,
						kind: 'move',
						before: 'planned',
						after: 'cancelling',
						finish_in_flight: 'false',
					},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${OPS_BASE}/jobs/:job_id/revert`,
		async prepare({harness, admin}) {
			const jobId = await createOpsJob(harness, admin);
			await finishOpsJob(jobId);
			return {
				request: {path: `${OPS_BASE}/jobs/${jobId}/revert`, body: {}},
				expected: {
					action: 'revert_voice_ops_job',
					targetType: 'voice_ops_job',
					targetId: jobId,
					metadata: {job_id: jobId, revert_job_id: expect.any(String), existing: 'false', rooms: '0'},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${OPS_BASE}/jobs/:job_id/revert`,
		name: 'dry run',
		access: 'read',
		async prepare({harness, admin}) {
			const jobId = await createOpsJob(harness, admin);
			await finishOpsJob(jobId);
			return {
				request: {path: `${OPS_BASE}/jobs/${jobId}/revert`, body: {dry_run: true}},
				expected: {
					action: 'preview_voice_ops_revert',
					targetType: 'voice_ops_job',
					targetId: jobId,
					metadata: {job_id: jobId},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${OPS_BASE}/rooms/:room/topology`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			return {
				request: {path: `${OPS_BASE}/rooms/guild_1_channel_2/topology`},
				expected: {
					action: 'get_voice_ops_room_topology',
					targetType: 'voice_ops_room',
					targetId: '0',
					metadata: {room: 'guild_1_channel_2'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${OPS_BASE}/placement/explain`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			return {
				request: {path: `${OPS_BASE}/placement/explain?region_id=${REGION_ID}`},
				expected: {
					action: 'explain_voice_ops_placement',
					targetType: 'voice_ops_room',
					targetId: '0',
					metadata: {region_id: REGION_ID},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${OPS_BASE}/pins`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			await createOpsPin(harness, admin);
			return {
				request: {path: `${OPS_BASE}/pins`},
				expected: {
					action: 'list_voice_ops_pins',
					targetType: 'voice_ops_pin',
					targetId: '0',
					metadata: {result_count: '1'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${OPS_BASE}/pins/:rule_id`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			const pin = await createOpsPin(harness, admin);
			return {
				request: {path: `${OPS_BASE}/pins/${pin.rule_id}`},
				expected: {
					action: 'get_voice_ops_pin',
					targetType: 'voice_ops_pin',
					targetId: pin.rule_id,
					metadata: {rule_id: pin.rule_id},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${OPS_BASE}/pins`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			return {
				request: {
					path: `${OPS_BASE}/pins`,
					body: {subject: {kind: 'channel', id: OPS_GUILD_ID}, target: {nodes: [QOS_SERVER_ID]}, mode: 'prefer'},
				},
				expected: {
					action: 'create_voice_ops_pin',
					targetType: 'voice_ops_pin',
					targetId: expect.any(String),
					metadata: {
						rule_id: expect.any(String),
						subject: `channel:${OPS_GUILD_ID}`,
						target: `nodes:${QOS_SERVER_ID}`,
						mode: 'prefer',
					},
				},
			};
		},
	},
	{
		method: 'PATCH',
		route: `${OPS_BASE}/pins/:rule_id`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			const pin = await createOpsPin(harness, admin);
			return {
				request: {path: `${OPS_BASE}/pins/${pin.rule_id}`, body: {version: pin.version, mode: 'require'}},
				expected: {
					action: 'update_voice_ops_pin',
					targetType: 'voice_ops_pin',
					targetId: pin.rule_id,
					metadata: {
						rule_id: pin.rule_id,
						changed: 'mode',
						before: expect.any(String),
						after: expect.any(String),
					},
				},
			};
		},
	},
	{
		method: 'DELETE',
		route: `${OPS_BASE}/pins/:rule_id`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			const pin = await createOpsPin(harness, admin);
			return {
				request: {path: `${OPS_BASE}/pins/${pin.rule_id}?version=${pin.version}`},
				expected: {
					action: 'delete_voice_ops_pin',
					targetType: 'voice_ops_pin',
					targetId: pin.rule_id,
					metadata: {rule_id: pin.rule_id, before: expect.any(String)},
				},
			};
		},
	},
	{
		method: 'PUT',
		route: `${OPS_BASE}/placement/weights`,
		async prepare() {
			return {
				request: {path: `${OPS_BASE}/placement/weights`, body: {rtt: 2}},
				expected: {
					action: 'update_voice_ops_weights',
					targetType: 'voice_ops_policy',
					targetId: '0',
					metadata: {changed: 'rtt', before: expect.any(String), after: expect.any(String)},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${OPS_BASE}/canary`,
		exempt: true,
		async prepare() {
			return {request: {path: `${OPS_BASE}/canary`}};
		},
	},
	{
		method: 'PUT',
		route: `${OPS_BASE}/canary`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			return {
				request: {path: `${OPS_BASE}/canary`, body: OPS_CANARY},
				expected: {
					action: 'update_voice_ops_canary',
					targetType: 'voice_ops_policy',
					targetId: '0',
					metadata: {
						build: OPS_CANARY.build,
						nodes: QOS_SERVER_ID,
						weight_percent: '10',
						fill_rooms: 'false',
						before: 'null',
						after: JSON.stringify(OPS_CANARY),
					},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${OPS_BASE}/canary/promote`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			await opsWrite(harness, admin, 'put', `${OPS_BASE}/canary`, OPS_CANARY);
			return {
				request: {path: `${OPS_BASE}/canary/promote`},
				expected: {
					action: 'promote_voice_ops_canary',
					targetType: 'voice_ops_policy',
					targetId: '0',
					metadata: {build: OPS_CANARY.build, nodes: QOS_SERVER_ID},
				},
			};
		},
	},
	{
		method: 'POST',
		route: `${OPS_BASE}/canary/abort`,
		async prepare({harness, admin}) {
			await createFluxerVoiceServer(harness, admin);
			await opsWrite(harness, admin, 'put', `${OPS_BASE}/canary`, OPS_CANARY);
			return {
				request: {path: `${OPS_BASE}/canary/abort`},
				expected: {
					action: 'abort_voice_ops_canary',
					targetType: 'voice_ops_policy',
					targetId: '0',
					metadata: {build: OPS_CANARY.build, nodes: `${QOS_SERVER_ID}:cordoned`},
				},
			};
		},
	},
	{
		method: 'GET',
		route: `${OPS_BASE}/autobalance`,
		async prepare() {
			return {
				request: {path: `${OPS_BASE}/autobalance`},
				expected: {
					action: 'get_voice_ops_autobalance',
					targetType: 'voice_ops_policy',
					targetId: '0',
					metadata: {enabled: 'false'},
				},
			};
		},
	},
	{
		method: 'PUT',
		route: `${OPS_BASE}/autobalance`,
		async prepare() {
			const policy = {enabled: false, interval_s: 600};
			return {
				request: {path: `${OPS_BASE}/autobalance`, body: policy},
				expected: {
					action: 'update_voice_ops_autobalance',
					targetType: 'voice_ops_policy',
					targetId: '0',
					metadata: {enabled: 'false', version: '1', before: 'null', after: JSON.stringify(policy)},
				},
			};
		},
	},
	{
		method: 'PUT',
		route: `${OPS_BASE}/pace-limits`,
		async prepare() {
			return {
				request: {path: `${OPS_BASE}/pace-limits`, body: {source_room_moves: 4}},
				expected: {
					action: 'update_voice_ops_pace_limits',
					targetType: 'voice_ops_policy',
					targetId: '0',
					metadata: {changed: 'source_room_moves', before: expect.any(String), after: expect.any(String)},
				},
			};
		},
	},
];

export const VoiceAdminAuditCases: ReadonlyArray<AdminAuditCoverageCase> = [
	{
		method: 'GET',
		route: '/admin/voice/regions',
		async prepare({harness, admin}) {
			await createRegionWithServer(harness, admin);
			return {
				request: {path: '/admin/voice/regions?include_servers=true'},
				expected: {
					action: 'list_voice_regions',
					targetType: 'voice_region',
					targetId: '0',
					metadata: {include_servers: 'true', result_count: '1'},
				},
			};
		},
	},
	{
		method: 'POST',
		route: '/admin/voice/regions',
		async prepare() {
			return {
				request: {
					path: '/admin/voice/regions',
					body: {id: REGION_ID, name: REGION_NAME, emoji: ':earth_africa:', latitude: 1, longitude: 2},
				},
				expected: {
					action: 'create_voice_region',
					targetType: 'voice_region',
					targetId: '0',
					metadata: {region_id: REGION_ID, name: REGION_NAME, hidden: 'false'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: '/admin/voice/regions/:region_id',
		name: 'found',
		async prepare({harness, admin}) {
			await createRegionWithServer(harness, admin);
			return {
				request: {path: `/admin/voice/regions/${REGION_ID}`},
				expected: {
					action: 'get_voice_region',
					targetType: 'voice_region',
					targetId: '0',
					metadata: {region_id: REGION_ID, include_servers: 'true', found: 'true'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: '/admin/voice/regions/:region_id',
		name: 'missing',
		async prepare() {
			return {
				request: {path: '/admin/voice/regions/missing-region?include_servers=false'},
				expected: {
					action: 'get_voice_region',
					targetType: 'voice_region',
					targetId: '0',
					metadata: {region_id: 'missing-region', include_servers: 'false', found: 'false'},
				},
			};
		},
	},
	{
		method: 'PATCH',
		route: '/admin/voice/regions/:region_id',
		async prepare({harness, admin}) {
			await createRegion(harness, admin);
			return {
				request: {path: `/admin/voice/regions/${REGION_ID}`, body: {name: 'Renamed Region', hidden: true}},
				expected: {
					action: 'update_voice_region',
					targetType: 'voice_region',
					targetId: '0',
					metadata: {region_id: REGION_ID, hidden: 'true'},
				},
			};
		},
	},
	{
		method: 'DELETE',
		route: '/admin/voice/regions/:region_id',
		async prepare({harness, admin}) {
			await createRegion(harness, admin);
			return {
				request: {path: `/admin/voice/regions/${REGION_ID}`},
				expected: {
					action: 'delete_voice_region',
					targetType: 'voice_region',
					targetId: '0',
					metadata: {region_id: REGION_ID, name: REGION_NAME},
				},
			};
		},
	},
	{
		method: 'GET',
		route: '/admin/voice/regions/:region_id/servers',
		async prepare({harness, admin}) {
			await createRegionWithServer(harness, admin);
			return {
				request: {path: `/admin/voice/regions/${REGION_ID}/servers`},
				expected: {
					action: 'list_voice_servers',
					targetType: 'voice_server',
					targetId: '0',
					metadata: {region_id: REGION_ID, result_count: '1'},
				},
			};
		},
	},
	{
		method: 'POST',
		route: '/admin/voice/regions/:region_id/servers',
		async prepare({harness, admin}) {
			await createRegion(harness, admin);
			return {
				request: {
					path: `/admin/voice/regions/${REGION_ID}/servers`,
					body: {
						server_id: SERVER_ID,
						endpoint: SERVER_ENDPOINT,
						api_key: 'coverage-api-key',
						api_secret: 'coverage-api-secret',
					},
				},
				expected: {
					action: 'create_voice_server',
					targetType: 'voice_server',
					targetId: '0',
					metadata: {region_id: REGION_ID, server_id: SERVER_ID, endpoint: SERVER_ENDPOINT},
				},
			};
		},
	},
	{
		method: 'GET',
		route: '/admin/voice/regions/:region_id/servers/:server_id',
		name: 'found',
		async prepare({harness, admin}) {
			await createRegionWithServer(harness, admin);
			return {
				request: {path: `/admin/voice/regions/${REGION_ID}/servers/${SERVER_ID}`},
				expected: {
					action: 'get_voice_server',
					targetType: 'voice_server',
					targetId: '0',
					metadata: {region_id: REGION_ID, server_id: SERVER_ID, found: 'true'},
				},
			};
		},
	},
	{
		method: 'GET',
		route: '/admin/voice/regions/:region_id/servers/:server_id',
		name: 'missing',
		async prepare({harness, admin}) {
			await createRegion(harness, admin);
			return {
				request: {path: `/admin/voice/regions/${REGION_ID}/servers/missing-server`},
				expected: {
					action: 'get_voice_server',
					targetType: 'voice_server',
					targetId: '0',
					metadata: {region_id: REGION_ID, server_id: 'missing-server', found: 'false'},
				},
			};
		},
	},
	{
		method: 'PATCH',
		route: '/admin/voice/regions/:region_id/servers/:server_id',
		async prepare({harness, admin}) {
			await createRegionWithServer(harness, admin);
			return {
				request: {path: `/admin/voice/regions/${REGION_ID}/servers/${SERVER_ID}`, body: {is_active: false}},
				expected: {
					action: 'update_voice_server',
					targetType: 'voice_server',
					targetId: '0',
					metadata: {region_id: REGION_ID, server_id: SERVER_ID},
				},
			};
		},
	},
	{
		method: 'DELETE',
		route: '/admin/voice/regions/:region_id/servers/:server_id',
		async prepare({harness, admin}) {
			await createRegionWithServer(harness, admin);
			return {
				request: {path: `/admin/voice/regions/${REGION_ID}/servers/${SERVER_ID}`},
				expected: {
					action: 'delete_voice_server',
					targetType: 'voice_server',
					targetId: '0',
					metadata: {region_id: REGION_ID, server_id: SERVER_ID, endpoint: SERVER_ENDPOINT},
				},
			};
		},
	},
	{
		method: 'POST',
		route: '/admin/voice/regions/:region_id/servers/:server_id/test-token',
		async prepare({harness, admin}) {
			await createRegionWithServer(harness, admin);
			return {
				request: {path: `/admin/voice/regions/${REGION_ID}/servers/${SERVER_ID}/test-token`},
				expected: {
					action: 'create_voice_server_test_token',
					targetType: 'voice_server',
					targetId: '0',
					metadata: {region_id: REGION_ID, server_id: SERVER_ID},
				},
			};
		},
	},
	{
		method: 'POST',
		route: '/admin/voice/join-tokens',
		async prepare({harness, admin}) {
			await createRegion(harness, admin);
			return {
				request: {path: '/admin/voice/join-tokens', body: {region_id: REGION_ID}},
				expected: {
					action: 'create_voice_join_token',
					targetType: 'voice_join_token',
					targetId: '0',
					metadata: {token_id: expect.any(String), region_id: REGION_ID},
				},
			};
		},
	},
	{
		method: 'GET',
		route: '/admin/voice/join-tokens',
		async prepare() {
			return {
				request: {path: '/admin/voice/join-tokens'},
				expected: {
					action: 'list_voice_join_tokens',
					targetType: 'voice_join_token',
					targetId: '0',
					metadata: {result_count: '0'},
				},
			};
		},
	},
	{
		method: 'DELETE',
		route: '/admin/voice/join-tokens/:token_id',
		async prepare({harness, admin}) {
			const created = await createBuilder<{token_id: string}>(harness, admin.token)
				.post('/admin/voice/join-tokens')
				.body({})
				.expect(HTTP_STATUS.OK)
				.execute();
			return {
				request: {path: `/admin/voice/join-tokens/${created.token_id}`},
				expected: {
					action: 'revoke_voice_join_token',
					targetType: 'voice_join_token',
					targetId: '0',
					metadata: {token_id: created.token_id},
				},
			};
		},
	},
	...VoiceQosAdminAuditCases,
	...VoiceOpsAdminAuditCases,
];
