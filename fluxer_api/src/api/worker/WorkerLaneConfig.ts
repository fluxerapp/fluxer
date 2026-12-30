// SPDX-License-Identifier: AGPL-3.0-or-later

import type {APIWorkerLaneName, APIWorkerMode} from '@app/api/config/APIConfig';

interface LaneSettings {
	readonly consumerName: string;
	readonly tasks: ReadonlyArray<string>;
	readonly retiredTasks: ReadonlyArray<string>;
	readonly concurrency: number;
	readonly maxAckPending: number;
	readonly ackWaitMs: number;
	readonly maxDeliver: number;
	readonly transientRetryDelaysMs: ReadonlyArray<number>;
	readonly eraseHandledMessages: boolean;
}

const LANE_CONFIG = {
	realtime: {
		consumerName: 'workers_realtime',
		tasks: ['handleMentions', 'handleMentionChunk', 'mentionFanoutSnapshot'] as const,
		retiredTasks: [],
		concurrency: 10,
		maxAckPending: 50,
		ackWaitMs: 15000,
		maxDeliver: 6,
		transientRetryDelaysMs: [5000, 15_000, 30_000, 60_000, 120_000],
		eraseHandledMessages: false,
	},
	unfurl: {
		consumerName: 'workers_unfurl',
		tasks: ['extractEmbeds', 'favoritesResolveItem'] as const,
		retiredTasks: [],
		concurrency: 20,
		maxAckPending: 200,
		ackWaitMs: 30000,
		maxDeliver: 6,
		transientRetryDelaysMs: [5000, 15_000, 30_000, 60_000, 120_000],
		eraseHandledMessages: false,
	},
	lifecycle: {
		consumerName: 'workers_lifecycle',
		tasks: [
			'processStripeWebhook',
			'relayBillingEvent',
			'sendBillingEmail',
			'closePaymentDisputeAccounts',
			'deleteExtensionUserData',
			'sendSystemDm',
			'migrateTagStyle',
			'notifyRegistrationApprovers',
			'userProcessPendingDeletion',
			'userProcessPendingDeletions',
			'applicationProcessDeletion',
			'guildProcessDeletion',
			'bulkDeleteSelfMessagesImmediate',
			'countBulkMessageDeletionTargets',
			'bulkDeleteUserMessages',
			'deleteUserMessagesInGuildByTime',
			'deleteUserMessagesInScope',
			'messageShred',
			'harvestGuildData',
			'harvestUserData',
			'batchGuildAuditLogMessageDeletes',
			'reconcileUserPayments',
			'syncStripeCustomerEmail',
			'bulkUpdateUserFlags',
			'bulkUpdateUserBadges',
			'bulkScheduleUserDeletion',
			'bulkUpdateGuildFeatures',
			'bulkAddGuildMembers',
			'joinSingleCommunityMembers',
			'bulkBanFileShas',
			'bulkDeleteMessagesForUsers',
			'drainProductEventSpool',
			'syncStageRelays',
			'liftExpiredGuildInvitePauses',
			'endExpiredPlannedJoinWaves',
			'endGuildVisitsForCode',
			'pruneGuildVisits',
			'endUnassignedGuildVisits',
			'favoritesBackfillUser',
			'favoritesCheckSources',
			'favoritesSourcesGone',
			'savedMessageIndex',
			'recordPublicStats',
		] as const,
		retiredTasks: [
			'sendScheduledMessage',
			'finalizeNcmecAttachmentReport',
			'processAppStoreNotification',
			'processGooglePlayNotification',
			'refreshStorePurchase',
			'sendOperatorPassWithdrawalReceipt',
			'recordOperatorPassDelivery',
			'drainActivitySpool',
			'restatePlannedJoinWaves',
			'favoritesApplyGifSync',
			'favoritesGifMirror',
		],
		concurrency: 8,
		maxAckPending: 50,
		ackWaitMs: 60000,
		maxDeliver: 25,
		transientRetryDelaysMs: [],
		eraseHandledMessages: false,
	},
	batch: {
		consumerName: 'workers_batch',
		tasks: [
			'expireAttachments',
			'reconcileAttachmentDecay',
			'backfillFavoriteCopyDecay',
			'expireReportSnapshots',
			'expireStaleJobs',
			'indexChannelMessages',
			'indexGuildMembers',
			'processAssetDeletionQueue',
			'processCachePurgeQueue',
			'processExpiredPremiumSweep',
			'processInactivityDeletions',
			'processPendingBulkMessageDeletions',
			'processPremiumStateReconciliationQueue',
			'prunePostgresKvTtl',
			'sweepFilesystemStorage',
			'sweepVoiceParticipants',
			'retryFluxerVoiceRemovals',
			'retryVoiceQosPushes',
			'reconcileVoiceQos',
			'expireVoiceQosRules',
			'refreshSearchIndex',
			'seedThreadPermissions',
			'archiveInactiveThreads',
			'repairThreadIndexes',
			'deleteChannelThreads',
			'purgeChannelMessages',
			'sweepOrphanAttachments',
			'dropDeletedReplyPings',
			'removeThreadMembershipsForGuildMember',
			'syncThreadSearchDocument',
			'backfillThreadSearch',
			'reconcileThreadSearch',
			'backfillSendPolls',
			'backfillSoundboardPermissions',
			'rearmSoundboardPermissionBackfill',
			'sweepSoundboardSlots',
			'syncDiscoveryIndex',
			'syncFileShaBlocklists',
			'flushUserActivityBuffer',
			'scanBillingNotices',
			'mentionGuildRunner',
			'mentionFanoutReaper',
			'finalizePoll',
			'removeOpenPollVotes',
			'scanPollExpiries',
			'favoritesBackfillSweep',
			'favoritesReindexUser',
			'savedMessagesBackfillSweep',
		] as const,
		retiredTasks: [
			'operatorPassWallAutoApprove',
			'operatorPassSaleBroadcast',
			'operatorPassVisionaryNotice',
			'processStorePurchaseRefreshQueue',
			'pollGooglePlayVoidedPurchases',
			'pollAppStoreNotificationHistory',
			'operatorPassWaitlistCleanup',
			'operatorPassRemovalExpiry',
			'operatorPassOfferCompletion',
			'operatorPassWallRetention',
			'operatorPassConsentRetention',
			'operatorPassFulfilmentSweep',
			'operatorPassLabsVisionaryRoleSync',
			'operatorPassLabsGreeting',
			'operatorPassLabsDelivery',
			'syncUrlBlocklists',
			'backfillStageRequestToSpeak',
		],
		concurrency: 12,
		maxAckPending: 100,
		ackWaitMs: 120000,
		maxDeliver: 25,
		transientRetryDelaysMs: [],
		eraseHandledMessages: false,
	},
	crosspost: {
		consumerName: 'workers_crosspost',
		tasks: [
			'crosspostMessage',
			'crosspostMessageChunk',
			'syncCrosspostedMessage',
			'syncCrosspostCopies',
			'removeChannelFollowers',
		] as const,
		retiredTasks: [],
		concurrency: 8,
		maxAckPending: 64,
		ackWaitMs: 60000,
		maxDeliver: 25,
		transientRetryDelaysMs: [],
		eraseHandledMessages: false,
	},
	email: {
		consumerName: 'workers_email',
		tasks: ['sendEmail'] as const,
		retiredTasks: [],
		concurrency: 10,
		maxAckPending: 250000,
		ackWaitMs: 30000,
		maxDeliver: 10,
		transientRetryDelaysMs: [],
		eraseHandledMessages: true,
	},
} satisfies Record<APIWorkerLaneName, LaneSettings>;

export type WorkerTaskName = (typeof LANE_CONFIG)[keyof typeof LANE_CONFIG]['tasks'][number];

interface WorkerLaneDefinition {
	name: APIWorkerLaneName;
	consumerName: string;
	taskTypes: ReadonlyArray<WorkerTaskName>;
	retiredTaskTypes: ReadonlyArray<string>;
	concurrency: number;
	maxAckPending: number;
	ackWaitMs: number;
	maxDeliver: number;
	transientRetryDelaysMs: ReadonlyArray<number>;
	eraseHandledMessages: boolean;
}

interface WorkerLaneRuntimeConfig {
	mode: APIWorkerMode;
	laneName?: APIWorkerLaneName;
	taskName?: WorkerTaskName;
	laneConcurrencyOverrides: Partial<Record<APIWorkerLaneName, number>>;
	availableParallelism: number;
}

const FULL_CONCURRENCY_CORES = 4;

function scaleLaneToCores(lane: WorkerLaneDefinition, cores: number): WorkerLaneDefinition {
	const concurrency = Math.max(
		1,
		Math.min(lane.concurrency, Math.ceil((lane.concurrency * cores) / FULL_CONCURRENCY_CORES)),
	);
	return {...lane, concurrency};
}

function makeLane(name: APIWorkerLaneName): WorkerLaneDefinition {
	const config = LANE_CONFIG[name];
	return {
		name,
		consumerName: config.consumerName,
		taskTypes: config.tasks,
		retiredTaskTypes: config.retiredTasks,
		concurrency: config.concurrency,
		maxAckPending: config.maxAckPending,
		ackWaitMs: config.ackWaitMs,
		maxDeliver: config.maxDeliver,
		transientRetryDelaysMs: config.transientRetryDelaysMs,
		eraseHandledMessages: config.eraseHandledMessages,
	};
}

const WORKER_LANES: ReadonlyArray<WorkerLaneDefinition> = [
	makeLane('realtime'),
	makeLane('unfurl'),
	makeLane('lifecycle'),
	makeLane('batch'),
	makeLane('crosspost'),
	makeLane('email'),
];
const WORKER_LANE_MAP = buildWorkerLaneMap();
const WORKER_LANE_NAMES = Object.freeze(WORKER_LANES.map((lane) => lane.name));

function buildWorkerLaneMap(): Record<APIWorkerLaneName, WorkerLaneDefinition> {
	const laneMap = {} as Record<APIWorkerLaneName, WorkerLaneDefinition>;
	for (const lane of WORKER_LANES) {
		laneMap[lane.name] = lane;
	}
	return laneMap;
}

function resolveLaneName(laneName: APIWorkerLaneName | undefined): APIWorkerLaneName {
	if (!laneName) {
		throw new Error(
			`Worker lane name is required when worker mode is "single_lane". Available lanes: ${WORKER_LANE_NAMES.join(', ')}`,
		);
	}
	if (!Object.hasOwn(WORKER_LANE_MAP, laneName)) {
		throw new Error(`Unknown worker lane "${laneName}". Available lanes: ${WORKER_LANE_NAMES.join(', ')}`);
	}
	return laneName;
}

function resolveSingleTaskLane(taskName: WorkerTaskName | undefined): WorkerLaneDefinition {
	if (!taskName) {
		throw new Error('Worker task name is required when worker mode is "single_task"');
	}
	const parentLane = WORKER_LANES.find((lane) => lane.taskTypes.includes(taskName));
	if (!parentLane) {
		const allTaskNames = WORKER_LANES.flatMap<string>((lane) => [...lane.taskTypes]);
		throw new Error(`Task "${taskName}" is not assigned to any lane. Known tasks: ${allTaskNames.join(', ')}`);
	}
	return {
		name: parentLane.name,
		consumerName: `worker_${taskName}`,
		taskTypes: [taskName],
		retiredTaskTypes: [],
		concurrency: parentLane.concurrency,
		maxAckPending: parentLane.maxAckPending,
		ackWaitMs: parentLane.ackWaitMs,
		maxDeliver: parentLane.maxDeliver,
		transientRetryDelaysMs: parentLane.transientRetryDelaysMs,
		eraseHandledMessages: parentLane.eraseHandledMessages,
	};
}

function resolveLaneNames(config: WorkerLaneRuntimeConfig): Array<APIWorkerLaneName> {
	if (config.mode === 'single_lane') {
		return [resolveLaneName(config.laneName)];
	}
	return [...WORKER_LANE_NAMES];
}

function resolveLaneByName(laneName: APIWorkerLaneName): WorkerLaneDefinition {
	const lane = WORKER_LANE_MAP[laneName];
	if (!lane) {
		throw new Error(`Unknown worker lane "${laneName}". Available lanes: ${WORKER_LANE_NAMES.join(', ')}`);
	}
	return lane;
}

function applyLaneConcurrencyOverride(
	lane: WorkerLaneDefinition,
	laneConcurrencyOverrides: Partial<Record<APIWorkerLaneName, number>>,
): WorkerLaneDefinition {
	const overrideConcurrency = laneConcurrencyOverrides[lane.name];
	if (overrideConcurrency === undefined) {
		return lane;
	}
	if (!Number.isInteger(overrideConcurrency) || overrideConcurrency < 1) {
		throw new Error(
			`Invalid concurrency override for lane "${lane.name}": ${overrideConcurrency}. Expected an integer >= 1.`,
		);
	}
	return {
		...lane,
		concurrency: overrideConcurrency,
	};
}

function resolveWorkerLanes(config: WorkerLaneRuntimeConfig): Array<WorkerLaneDefinition> {
	if (config.mode === 'single_task') {
		return [scaleLaneToCores(resolveSingleTaskLane(config.taskName), config.availableParallelism)];
	}
	const laneNames = resolveLaneNames(config);
	return laneNames.map((laneName) => {
		const lane = scaleLaneToCores(resolveLaneByName(laneName), config.availableParallelism);
		return applyLaneConcurrencyOverride(lane, config.laneConcurrencyOverrides);
	});
}

function resolveCronSchedulerEnabled(mode: APIWorkerMode, configuredValue: boolean | undefined): boolean {
	if (configuredValue !== undefined) {
		return configuredValue;
	}
	return mode === 'all_lanes';
}

function validateLaneCompleteness(registeredTasks: Record<string, unknown>): void {
	const registeredTaskNames = new Set(Object.keys(registeredTasks));
	const laneTaskNames = new Set<string>(WORKER_LANES.flatMap<string>((lane) => [...lane.taskTypes]));
	const missingFromLanes = [...registeredTaskNames].filter((task) => !laneTaskNames.has(task));
	const missingFromRegistry = [...laneTaskNames].filter((task) => !registeredTaskNames.has(task));
	const errors: Array<string> = [];
	if (missingFromLanes.length > 0) {
		errors.push(`Registered tasks not assigned to any lane: ${missingFromLanes.join(', ')}`);
	}
	if (missingFromRegistry.length > 0) {
		errors.push(`Lane tasks not found in registry: ${missingFromRegistry.join(', ')}`);
	}
	const retiredCollisions = WORKER_LANES.flatMap<string>((lane) => [...lane.retiredTaskTypes]).filter((task) =>
		registeredTaskNames.has(task),
	);
	if (retiredCollisions.length > 0) {
		errors.push(`Retired tasks registered again: ${retiredCollisions.join(', ')}`);
	}
	if (errors.length > 0) {
		throw new Error(`Worker lane configuration mismatch:\n${errors.join('\n')}`);
	}
}

export function findLaneForTask(taskName: string): APIWorkerLaneName | null {
	for (const [laneName, lane] of Object.entries(LANE_CONFIG) as Array<[APIWorkerLaneName, LaneSettings]>) {
		if ((lane.tasks as ReadonlyArray<string>).includes(taskName)) return laneName;
	}
	return null;
}

export type {WorkerLaneDefinition};
export {resolveCronSchedulerEnabled, resolveWorkerLanes, validateLaneCompleteness};
