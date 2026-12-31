// SPDX-License-Identifier: AGPL-3.0-or-later

import backfillSoundboardPermissions, {
	rearmSoundboardPermissionBackfill,
} from '@app/api/guild/SoundboardPermissionBackfill';
import sweepSoundboardSlots from '@app/api/guild/SoundboardSlotsSweep';
import backfillSendPolls from '@app/api/guild/services/PollPermissionBackfill';
import applicationProcessDeletion from '@app/api/worker/tasks/ApplicationProcessDeletion';
import bulkAddGuildMembers from '@app/api/worker/tasks/admin_bulk/BulkAddGuildMembers';
import bulkBanFileShas from '@app/api/worker/tasks/admin_bulk/BulkBanFileShas';
import bulkDeleteMessagesForUsers from '@app/api/worker/tasks/admin_bulk/BulkDeleteMessagesForUsers';
import bulkScheduleUserDeletion from '@app/api/worker/tasks/admin_bulk/BulkScheduleUserDeletion';
import bulkUpdateGuildFeatures from '@app/api/worker/tasks/admin_bulk/BulkUpdateGuildFeatures';
import bulkUpdateUserBadges from '@app/api/worker/tasks/admin_bulk/BulkUpdateUserBadges';
import bulkUpdateUserFlags from '@app/api/worker/tasks/admin_bulk/BulkUpdateUserFlags';
import backfillFavoriteCopyDecay from '@app/api/worker/tasks/BackfillFavoriteCopyDecay';
import batchGuildAuditLogMessageDeletes from '@app/api/worker/tasks/BatchGuildAuditLogMessageDeletes';
import bulkDeleteSelfMessagesImmediate from '@app/api/worker/tasks/BulkDeleteSelfMessagesImmediate';
import bulkDeleteUserMessages from '@app/api/worker/tasks/BulkDeleteUserMessages';
import closePaymentDisputeAccounts from '@app/api/worker/tasks/ClosePaymentDisputeAccounts';
import countBulkMessageDeletionTargets from '@app/api/worker/tasks/CountBulkMessageDeletionTargets';
import crosspostMessage from '@app/api/worker/tasks/CrosspostMessage';
import crosspostMessageChunk from '@app/api/worker/tasks/CrosspostMessageChunk';
import deleteExtensionUserData from '@app/api/worker/tasks/DeleteExtensionUserData';
import deleteUserMessagesInGuildByTime from '@app/api/worker/tasks/DeleteUserMessagesInGuildByTime';
import deleteUserMessagesInScope from '@app/api/worker/tasks/DeleteUserMessagesInScope';
import drainProductEventSpool from '@app/api/worker/tasks/DrainProductEventSpool';
import dropDeletedReplyPings from '@app/api/worker/tasks/DropDeletedReplyPings';
import endExpiredPlannedJoinWaves from '@app/api/worker/tasks/EndExpiredPlannedJoinWaves';
import expireAttachments from '@app/api/worker/tasks/ExpireAttachments';
import expireReportSnapshots from '@app/api/worker/tasks/ExpireReportSnapshots';
import expireStaleJobs from '@app/api/worker/tasks/ExpireStaleJobs';
import expireVoiceQosRules from '@app/api/worker/tasks/ExpireVoiceQosRules';
import extractEmbeds from '@app/api/worker/tasks/ExtractEmbeds';
import {
	favoritesBackfillSweep,
	favoritesBackfillUser,
	favoritesCheckSources,
	favoritesReindexUser,
	favoritesResolveItem,
	favoritesSourcesGone,
} from '@app/api/worker/tasks/FavoritesTasks';
import flushUserActivityBuffer from '@app/api/worker/tasks/FlushUserActivityBuffer';
import guildProcessDeletion from '@app/api/worker/tasks/GuildProcessDeletion';
import {
	endGuildVisitsForCodeTask,
	endUnassignedGuildVisitsTask,
	pruneGuildVisitsTask,
} from '@app/api/worker/tasks/GuildVisitTasks';
import handleMentionChunk from '@app/api/worker/tasks/HandleMentionChunk';
import handleMentions from '@app/api/worker/tasks/HandleMentions';
import harvestGuildData from '@app/api/worker/tasks/HarvestGuildData';
import harvestUserData from '@app/api/worker/tasks/HarvestUserData';
import indexChannelMessages from '@app/api/worker/tasks/IndexChannelMessages';
import indexGuildMembers from '@app/api/worker/tasks/IndexGuildMembers';
import joinSingleCommunityMembers from '@app/api/worker/tasks/JoinSingleCommunityMembers';
import liftExpiredGuildInvitePauses from '@app/api/worker/tasks/LiftExpiredGuildInvitePauses';
import mentionFanoutReaper from '@app/api/worker/tasks/MentionFanoutReaper';
import mentionFanoutSnapshot from '@app/api/worker/tasks/MentionFanoutSnapshot';
import mentionGuildRunner from '@app/api/worker/tasks/MentionGuildRunner';
import messageShred from '@app/api/worker/tasks/MessageShred';
import {migrateTagStyle} from '@app/api/worker/tasks/MigrateTagStyle';
import notifyRegistrationApprovers from '@app/api/worker/tasks/NotifyRegistrationApprovers';
import {finalizePoll, removeOpenPollVotes, scanPollExpiries} from '@app/api/worker/tasks/PollTasks';
import processAssetDeletionQueue from '@app/api/worker/tasks/ProcessAssetDeletionQueue';
import processCachePurgeQueue from '@app/api/worker/tasks/ProcessCachePurgeQueue';
import processExpiredPremiumSweep from '@app/api/worker/tasks/ProcessExpiredPremiumSweep';
import processInactivityDeletions from '@app/api/worker/tasks/ProcessInactivityDeletions';
import processPendingBulkMessageDeletions from '@app/api/worker/tasks/ProcessPendingBulkMessageDeletions';
import processPremiumStateReconciliationQueue from '@app/api/worker/tasks/ProcessPremiumStateReconciliationQueue';
import processStripeWebhook from '@app/api/worker/tasks/ProcessStripeWebhook';
import prunePostgresKvTtl from '@app/api/worker/tasks/PrunePostgresKvTtl';
import purgeChannelMessages from '@app/api/worker/tasks/PurgeChannelMessages';
import reconcileAttachmentDecay from '@app/api/worker/tasks/ReconcileAttachmentDecay';
import reconcileUserPayments from '@app/api/worker/tasks/ReconcileUserPayments';
import reconcileVoiceQos from '@app/api/worker/tasks/ReconcileVoiceQos';
import recordPublicStats from '@app/api/worker/tasks/RecordPublicStats';
import refreshSearchIndex from '@app/api/worker/tasks/RefreshSearchIndex';
import relayBillingEvent from '@app/api/worker/tasks/RelayBillingEvent';
import removeChannelFollowers from '@app/api/worker/tasks/RemoveChannelFollowers';
import retryFluxerVoiceRemovals from '@app/api/worker/tasks/RetryFluxerVoiceRemovals';
import retryVoiceQosPushes from '@app/api/worker/tasks/RetryVoiceQosPushes';
import {savedMessageIndex, savedMessagesBackfillSweep} from '@app/api/worker/tasks/SavedMessageTasks';
import scanBillingNotices from '@app/api/worker/tasks/ScanBillingNotices';
import seedThreadPermissions from '@app/api/worker/tasks/SeedThreadPermissions';
import sendBillingEmail from '@app/api/worker/tasks/SendBillingEmail';
import sendEmail from '@app/api/worker/tasks/SendEmail';
import {sendSystemDm} from '@app/api/worker/tasks/SendSystemDm';
import sweepFilesystemStorage from '@app/api/worker/tasks/SweepFilesystemStorage';
import sweepOrphanAttachments from '@app/api/worker/tasks/SweepOrphanAttachments';
import sweepVoiceParticipants from '@app/api/worker/tasks/SweepVoiceParticipants';
import syncCrosspostCopies from '@app/api/worker/tasks/SyncCrosspostCopies';
import syncCrosspostedMessage from '@app/api/worker/tasks/SyncCrosspostedMessage';
import syncDiscoveryIndex from '@app/api/worker/tasks/SyncDiscoveryIndex';
import syncFileShaBlocklists from '@app/api/worker/tasks/SyncFileShaBlocklists';
import syncStageRelays from '@app/api/worker/tasks/SyncStageRelays';
import syncStripeCustomerEmail from '@app/api/worker/tasks/SyncStripeCustomerEmail';
import {
	archiveInactiveThreads,
	deleteChannelThreads,
	removeThreadMembershipsForGuildMember,
	repairThreadIndexes,
} from '@app/api/worker/tasks/ThreadMaintenanceTasks';
import {
	backfillThreadSearch,
	reconcileThreadSearch,
	syncThreadSearchDocument,
} from '@app/api/worker/tasks/ThreadSearchTasks';
import userProcessPendingDeletion from '@app/api/worker/tasks/UserProcessPendingDeletion';
import userProcessPendingDeletions from '@app/api/worker/tasks/UserProcessPendingDeletions';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';

export const workerTasks: Record<WorkerTaskName, WorkerTaskHandler> = {
	applicationProcessDeletion,
	archiveInactiveThreads,
	deleteChannelThreads,
	purgeChannelMessages,
	removeThreadMembershipsForGuildMember,
	repairThreadIndexes,
	syncThreadSearchDocument,
	backfillThreadSearch,
	reconcileThreadSearch,
	backfillSendPolls,
	backfillSoundboardPermissions,
	rearmSoundboardPermissionBackfill,
	sweepSoundboardSlots,
	batchGuildAuditLogMessageDeletes,
	bulkAddGuildMembers: bulkAddGuildMembers,
	bulkBanFileShas: bulkBanFileShas,
	bulkDeleteMessagesForUsers: bulkDeleteMessagesForUsers,
	bulkDeleteSelfMessagesImmediate,
	bulkDeleteUserMessages,
	bulkScheduleUserDeletion: bulkScheduleUserDeletion,
	bulkUpdateGuildFeatures: bulkUpdateGuildFeatures,
	bulkUpdateUserFlags: bulkUpdateUserFlags,
	bulkUpdateUserBadges: bulkUpdateUserBadges,
	closePaymentDisputeAccounts,
	deleteExtensionUserData,
	countBulkMessageDeletionTargets,
	crosspostMessage,
	crosspostMessageChunk,
	deleteUserMessagesInGuildByTime,
	deleteUserMessagesInScope,
	drainProductEventSpool,
	dropDeletedReplyPings,
	endGuildVisitsForCode: endGuildVisitsForCodeTask,
	endUnassignedGuildVisits: endUnassignedGuildVisitsTask,
	expireAttachments,
	finalizePoll,
	removeOpenPollVotes,
	scanPollExpiries,
	expireReportSnapshots,
	expireStaleJobs,
	extractEmbeds,
	guildProcessDeletion,
	handleMentions,
	handleMentionChunk,
	mentionGuildRunner,
	mentionFanoutReaper,
	mentionFanoutSnapshot,
	harvestGuildData,
	harvestUserData,
	indexChannelMessages,
	indexGuildMembers,
	joinSingleCommunityMembers,
	liftExpiredGuildInvitePauses,
	endExpiredPlannedJoinWaves,
	messageShred,
	migrateTagStyle,
	notifyRegistrationApprovers,
	processAssetDeletionQueue,
	processCachePurgeQueue,
	processStripeWebhook,
	relayBillingEvent,
	processExpiredPremiumSweep,
	processInactivityDeletions,
	processPendingBulkMessageDeletions,
	processPremiumStateReconciliationQueue,
	reconcileAttachmentDecay,
	backfillFavoriteCopyDecay,
	reconcileUserPayments,
	prunePostgresKvTtl,
	recordPublicStats,
	sweepFilesystemStorage,
	sweepOrphanAttachments,
	sweepVoiceParticipants,
	syncStageRelays,
	retryFluxerVoiceRemovals,
	retryVoiceQosPushes,
	reconcileVoiceQos,
	expireVoiceQosRules,
	pruneGuildVisits: pruneGuildVisitsTask,
	refreshSearchIndex,
	seedThreadPermissions,
	scanBillingNotices,
	sendBillingEmail,
	favoritesBackfillSweep,
	favoritesBackfillUser,
	favoritesCheckSources,
	favoritesReindexUser,
	favoritesResolveItem,
	favoritesSourcesGone,
	savedMessageIndex,
	savedMessagesBackfillSweep,
	sendEmail,
	removeChannelFollowers,
	sendSystemDm,
	syncStripeCustomerEmail,
	syncFileShaBlocklists,
	syncDiscoveryIndex,
	syncCrosspostCopies,
	syncCrosspostedMessage,
	flushUserActivityBuffer,
	userProcessPendingDeletion,
	userProcessPendingDeletions,
};
