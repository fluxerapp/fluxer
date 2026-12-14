// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::reaction_count_store::{
    CountFamily, CountState, CountStore, GroupKey, MessageKey, ReactionKey, is_lwt_timeout,
};
use crate::recount_fleet::{RecountFleet, RecountLock};
use crate::types::{ApiMessageReactionResponse, ApiReactionEmojiResponse};
use chrono::{DateTime, Utc};
use fluxer_common::config::EnvMap;
use fluxer_common::time::unix_millis;
use std::collections::hash_map::DefaultHasher;
use std::collections::{HashMap, HashSet};
use std::hash::{BuildHasher, Hash, Hasher, RandomState};
use std::sync::{Arc, Mutex};
use std::time::Duration;
use tokio::sync::Semaphore;

const CUTOFF_LEAD: chrono::Duration = chrono::Duration::seconds(5);
const IN_FLIGHT_WRITE_BOUND: chrono::Duration = chrono::Duration::seconds(60);
const MAX_QUEUED_RECOUNTS: usize = 4_096;
const RECOUNT_CONCURRENCY: usize = 2;
const DEFAULT_RECOUNT_ROWS_PER_SECOND: u32 = 2_000;
const STATE_WRITE_STRIPES: usize = 64;
const STATE_WRITE_TIMEOUT_RETRIES: u32 = 4;
const STATE_WRITE_BACKOFF: Duration = Duration::from_millis(100);

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ReactionCountMode {
    Off,
    Recount,
    Serve,
}

#[derive(Clone, Debug)]
pub struct ReactionCountConfig {
    pub mode: ReactionCountMode,
    pub recount_rows_per_second: u32,
    pub valid_after: DateTime<Utc>,
    pub kv_url: Option<String>,
    pub fleet_pods: u32,
}

impl ReactionCountConfig {
    pub fn for_polls(&self) -> Self {
        Self {
            mode: ReactionCountMode::Serve,
            recount_rows_per_second: self.recount_rows_per_second.max(1),
            valid_after: DateTime::<Utc>::UNIX_EPOCH,
            kv_url: self.kv_url.clone(),
            fleet_pods: self.fleet_pods,
        }
    }

    pub fn from_env(env: &EnvMap, default_mode: &str) -> anyhow::Result<Self> {
        let mode = match env
            .read("FLUXER_MESSAGES_REACTION_COUNTS", default_mode)
            .as_str()
        {
            "off" => ReactionCountMode::Off,
            "recount" => ReactionCountMode::Recount,
            "serve" => ReactionCountMode::Serve,
            other => anyhow::bail!(
                "FLUXER_MESSAGES_REACTION_COUNTS must be off, recount or serve, got {other}"
            ),
        };
        let recount_rows_per_second = env
            .read(
                "FLUXER_MESSAGES_REACTION_RECOUNT_ROWS_PER_SECOND",
                &DEFAULT_RECOUNT_ROWS_PER_SECOND.to_string(),
            )
            .parse::<u32>()?;
        let valid_after_ms = env
            .read("FLUXER_MESSAGES_REACTION_COUNTS_VALID_AFTER_MS", "0")
            .parse::<i64>()?;
        let valid_after =
            DateTime::<Utc>::from_timestamp_millis(valid_after_ms).ok_or_else(|| {
                anyhow::anyhow!("invalid FLUXER_MESSAGES_REACTION_COUNTS_VALID_AFTER_MS")
            })?;
        let kv_url = match env.read("FLUXER_KV_MODE", "standalone").as_str() {
            "standalone" => env
                .value("FLUXER_KV_URL")
                .filter(|url| !url.trim().is_empty()),
            _ => None,
        };
        Ok(Self {
            mode,
            recount_rows_per_second,
            valid_after,
            kv_url,
            fleet_pods: 1,
        })
    }
}

type EmojiKey = GroupKey;
type EmojiDisplay = (bool, Option<DateTime<Utc>>);

pub struct CountedReactions {
    pub reactions: HashMap<i64, Vec<ApiMessageReactionResponse>>,
    pub uncounted: Vec<i64>,
}

#[derive(Debug)]
pub struct PollTally {
    pub finalized: bool,
    pub viewer: bool,
    pub answers: Vec<(i32, i32, Option<bool>)>,
}

pub struct ReactionCounts {
    store: CountStore,
    config: ReactionCountConfig,
    queued: Mutex<HashSet<MessageKey>>,
    recount_slots: Semaphore,
    state_writes: Vec<tokio::sync::Mutex<()>>,
    fleet: RecountFleet,
}

fn now() -> DateTime<Utc> {
    DateTime::<Utc>::from_timestamp_millis(unix_millis()).unwrap_or(DateTime::<Utc>::UNIX_EPOCH)
}

type RemovedRow = (ReactionKey, i64);

fn removed_rows(family: CountFamily, state: &CountState) -> HashSet<RemovedRow> {
    state
        .removed
        .iter()
        .filter_map(|text| family.parse_removed_row(text))
        .collect()
}

fn snowflake_time(message_id: i64) -> DateTime<Utc> {
    DateTime::<Utc>::from_timestamp_millis(crate::shard_impl::snowflake_to_epoch_millis(message_id))
        .unwrap_or(DateTime::<Utc>::UNIX_EPOCH)
}

fn group_counts(
    counts: Vec<(EmojiKey, i64, bool)>,
    emojis: &HashMap<EmojiKey, EmojiDisplay>,
) -> Vec<ApiMessageReactionResponse> {
    struct Group {
        emoji_id: Option<i64>,
        emoji_name: String,
        animated: bool,
        count: i64,
        me: bool,
        first: i64,
    }
    let mut groups: HashMap<String, Group> = HashMap::new();
    for ((emoji_id, emoji_name), count, me) in counts {
        let (animated, first) = emojis
            .get(&(emoji_id, emoji_name.clone()))
            .map(|(animated, first)| {
                (
                    *animated,
                    first.map_or(i64::MAX, |first| first.timestamp_millis()),
                )
            })
            .unwrap_or((false, i64::MAX));
        let key = if emoji_id != 0 {
            format!("custom_{emoji_id}")
        } else {
            format!("unicode_{emoji_name}")
        };
        let group = groups.entry(key).or_insert_with(|| Group {
            emoji_id: (emoji_id != 0).then_some(emoji_id),
            emoji_name: emoji_name.clone(),
            animated,
            count: 0,
            me: false,
            first,
        });
        group.count += count;
        group.me |= me;
        if first < group.first {
            group.first = first;
            group.emoji_name = emoji_name;
            group.animated = animated;
        }
    }
    let mut groups = groups
        .into_values()
        .filter(|group| group.count > 0)
        .collect::<Vec<_>>();
    groups.sort_by(|left, right| {
        left.first
            .cmp(&right.first)
            .then_with(|| left.emoji_name.cmp(&right.emoji_name))
            .then_with(|| left.emoji_id.cmp(&right.emoji_id))
    });
    groups
        .into_iter()
        .map(|group| ApiMessageReactionResponse {
            emoji: ApiReactionEmojiResponse {
                id: group.emoji_id.map(|id| id.to_string()),
                name: group.emoji_name,
                animated: group.animated.then_some(true),
            },
            count: i32::try_from(group.count).unwrap_or(i32::MAX),
            me: group.me,
        })
        .collect()
}

struct RecountScan {
    counts: HashMap<EmojiKey, i64>,
    emojis: HashMap<EmojiKey, (bool, DateTime<Utc>)>,
    seen_removed: HashMap<RemovedRow, bool>,
    previous: Option<ReactionKey>,
    position: Option<ReactionKey>,
    done: bool,
}

impl RecountScan {
    fn resolve_removed(&mut self, removed: &HashSet<RemovedRow>, page: &HashSet<RemovedRow>) {
        for removed_row in removed {
            if self.seen_removed.contains_key(removed_row) {
                continue;
            }
            let key = &removed_row.0;
            let after_previous = self.previous.as_ref().is_none_or(|previous| key > previous);
            let within_position = self.done
                || self
                    .position
                    .as_ref()
                    .is_some_and(|position| key <= position);
            if after_previous && within_position {
                self.seen_removed
                    .insert(removed_row.clone(), page.contains(removed_row));
            } else if self
                .previous
                .as_ref()
                .is_some_and(|previous| key <= previous)
            {
                self.seen_removed.insert(removed_row.clone(), true);
            }
        }
    }

    fn base(&mut self, family: CountFamily, removed: &HashSet<RemovedRow>) -> HashMap<String, i32> {
        let mut base = self.counts.clone();
        for removed_row in removed {
            let key = &removed_row.0;
            if *self.seen_removed.entry(removed_row.clone()).or_insert(true) {
                *base.entry((key.0, key.1.clone())).or_default() -= 1;
            }
        }
        base.into_iter()
            .filter(|(_, count)| *count > 0)
            .map(|(group, count)| {
                (
                    family.base_key_text(&group),
                    i32::try_from(count).unwrap_or(i32::MAX),
                )
            })
            .collect()
    }
}

enum RecountOutcome {
    Committed { rows: usize },
    Superseded,
    Restart,
}

impl ReactionCounts {
    pub fn new(store: CountStore, config: ReactionCountConfig) -> Arc<Self> {
        let fleet = RecountFleet::new(
            config.kv_url.as_deref(),
            config.recount_rows_per_second,
            config.fleet_pods,
        );
        Arc::new(Self {
            store,
            config,
            queued: Mutex::new(HashSet::new()),
            recount_slots: Semaphore::new(RECOUNT_CONCURRENCY),
            state_writes: (0..STATE_WRITE_STRIPES)
                .map(|_| tokio::sync::Mutex::new(()))
                .collect(),
            fleet,
        })
    }

    pub async fn read(
        self: &Arc<Self>,
        channel_id: i64,
        bucket: i32,
        message_ids: &[i64],
        viewer_user_id: i64,
    ) -> CountedReactions {
        let all_uncounted = || CountedReactions {
            reactions: HashMap::new(),
            uncounted: message_ids.to_vec(),
        };
        let states = match self.store.states(channel_id, bucket, message_ids).await {
            Ok(states) => states,
            Err(error) => {
                tracing::warn!(%error, channel_id, bucket, "reaction count state read failed");
                return all_uncounted();
            }
        };
        let mut states = states
            .into_iter()
            .map(|state| (state.message_id, state))
            .collect::<HashMap<_, _>>();
        let mut counted = Vec::new();
        let mut uncounted = Vec::new();
        for &message_id in message_ids {
            match states.remove(&message_id) {
                Some(state) if state.backfilled && state.cutoff >= self.config.valid_after => {
                    counted.push(state);
                }
                _ => {
                    uncounted.push(message_id);
                    self.enqueue_recount((channel_id, bucket, message_id));
                }
            }
        }
        if self.config.mode != ReactionCountMode::Serve || counted.is_empty() {
            return all_uncounted();
        }
        match self
            .counted_reactions(channel_id, bucket, counted, viewer_user_id)
            .await
        {
            Ok(reactions) => CountedReactions {
                reactions,
                uncounted,
            },
            Err(error) => {
                tracing::warn!(%error, channel_id, bucket, "reaction count read failed");
                all_uncounted()
            }
        }
    }

    async fn counted_reactions(
        &self,
        channel_id: i64,
        bucket: i32,
        states: Vec<CountState>,
        viewer_user_id: i64,
    ) -> anyhow::Result<HashMap<i64, Vec<ApiMessageReactionResponse>>> {
        let cutoffs = states
            .iter()
            .map(|state| (state.message_id, state.cutoff))
            .collect::<Vec<_>>();
        let message_ids = states
            .iter()
            .map(|state| state.message_id)
            .collect::<Vec<_>>();
        let (counter_rows, emoji_rows) = tokio::try_join!(
            self.store.counters(channel_id, bucket, cutoffs),
            self.store.emojis(channel_id, bucket, &message_ids)
        )?;
        let mut totals: HashMap<i64, HashMap<EmojiKey, i64>> = HashMap::new();
        for state in &states {
            let entry = totals.entry(state.message_id).or_default();
            for (text, count) in &state.base {
                if let Some(group) = self.store.family().parse_base_key(text) {
                    *entry.entry(group).or_default() += i64::from(*count);
                }
            }
        }
        for row in counter_rows {
            *totals
                .entry(row.message_id)
                .or_default()
                .entry(row.group)
                .or_default() += row.delta;
        }
        let mut emojis: HashMap<i64, HashMap<EmojiKey, EmojiDisplay>> = HashMap::new();
        for row in emoji_rows {
            emojis.entry(row.message_id).or_default().insert(
                (row.emoji_id, row.emoji_name),
                (row.emoji_animated, row.first_reacted_at),
            );
        }
        let lookups = totals
            .iter()
            .flat_map(|(message_id, counts)| {
                counts
                    .iter()
                    .filter(|(_, count)| **count > 0)
                    .map(move |(group, _)| (*message_id, group.clone(), viewer_user_id))
            })
            .collect::<Vec<_>>();
        let viewer = self.store.viewer_rows(channel_id, bucket, lookups).await?;
        let no_emojis = HashMap::new();
        Ok(totals
            .into_iter()
            .filter_map(|(message_id, counts)| {
                let message_emojis = emojis.get(&message_id).unwrap_or(&no_emojis);
                let counts = counts
                    .into_iter()
                    .map(|(key, count)| {
                        let me = viewer.contains(&(message_id, key.clone()));
                        (key, count, me)
                    })
                    .collect();
                let reactions = group_counts(counts, message_emojis);
                (!reactions.is_empty()).then_some((message_id, reactions))
            })
            .collect())
    }

    pub async fn read_polls(
        self: &Arc<Self>,
        channel_id: i64,
        bucket: i32,
        polls: &[(i64, Vec<i32>)],
        viewer_user_id: Option<i64>,
    ) -> anyhow::Result<HashMap<i64, PollTally>> {
        let message_ids = polls
            .iter()
            .map(|(message_id, _)| *message_id)
            .collect::<Vec<_>>();
        let mut states = self
            .store
            .states(channel_id, bucket, &message_ids)
            .await?
            .into_iter()
            .map(|state| (state.message_id, state))
            .collect::<HashMap<_, _>>();
        let mut finals = HashMap::new();
        let mut counted = Vec::new();
        for &message_id in &message_ids {
            match states.remove(&message_id) {
                Some(state) if state.finalized => {
                    finals.insert(message_id, state.final_counts);
                }
                Some(state) if state.backfilled => counted.push(state),
                Some(_) => self.enqueue_recount((channel_id, bucket, message_id)),
                None => counted.push(CountState {
                    message_id,
                    cutoff: snowflake_time(message_id),
                    backfilled: true,
                    base: HashMap::new(),
                    removed: HashSet::new(),
                    removed_version: 0,
                    finalized: false,
                    final_counts: HashMap::new(),
                }),
            }
        }
        let cutoffs = counted
            .iter()
            .map(|state| (state.message_id, state.cutoff))
            .collect::<Vec<_>>();
        let counter_rows = if cutoffs.is_empty() {
            Vec::new()
        } else {
            self.store.counters(channel_id, bucket, cutoffs).await?
        };
        let mut totals: HashMap<i64, HashMap<i64, i64>> = HashMap::new();
        for state in &counted {
            let entry = totals.entry(state.message_id).or_default();
            for (text, count) in &state.base {
                if let Some((answer_id, _)) = CountFamily::PollVotes.parse_base_key(text) {
                    *entry.entry(answer_id).or_default() += i64::from(*count);
                }
            }
        }
        for row in counter_rows {
            *totals
                .entry(row.message_id)
                .or_default()
                .entry(row.group.0)
                .or_default() += row.delta;
        }
        let finalized_ids = finals.keys().copied().collect::<HashSet<_>>();
        for (message_id, counts) in finals {
            totals.insert(
                message_id,
                counts
                    .into_iter()
                    .map(|(answer_id, count)| (i64::from(answer_id), i64::from(count)))
                    .collect(),
            );
        }
        let viewer = match viewer_user_id {
            Some(viewer_user_id) => {
                let lookups = polls
                    .iter()
                    .filter(|(message_id, _)| totals.contains_key(message_id))
                    .flat_map(|(message_id, answer_ids)| {
                        answer_ids.iter().map(move |answer_id| {
                            (
                                *message_id,
                                (i64::from(*answer_id), String::new()),
                                viewer_user_id,
                            )
                        })
                    })
                    .collect::<Vec<_>>();
                Some(self.store.viewer_rows(channel_id, bucket, lookups).await?)
            }
            None => None,
        };
        let mut tallies = HashMap::new();
        for (message_id, answer_ids) in polls {
            let Some(counts) = totals.get(message_id) else {
                continue;
            };
            let answers = answer_ids
                .iter()
                .filter_map(|answer_id| {
                    let count = counts
                        .get(&i64::from(*answer_id))
                        .copied()
                        .unwrap_or(0)
                        .max(0);
                    (count > 0).then(|| {
                        let me = viewer.as_ref().map(|viewer| {
                            viewer.contains(&(*message_id, (i64::from(*answer_id), String::new())))
                        });
                        (*answer_id, i32::try_from(count).unwrap_or(i32::MAX), me)
                    })
                })
                .collect();
            tallies.insert(
                *message_id,
                PollTally {
                    finalized: finalized_ids.contains(message_id),
                    viewer: viewer.is_some(),
                    answers,
                },
            );
        }
        Ok(tallies)
    }

    fn enqueue_recount(self: &Arc<Self>, key: MessageKey) {
        if self.config.mode == ReactionCountMode::Off || self.config.recount_rows_per_second == 0 {
            return;
        }
        {
            let mut queued = self.queued.lock().expect("reaction recount queue poisoned");
            if queued.len() >= MAX_QUEUED_RECOUNTS || !queued.insert(key) {
                return;
            }
        }
        let counts = Arc::clone(self);
        tokio::spawn(async move {
            let started = std::time::Instant::now();
            let result = counts.recount_alone(key).await;
            counts
                .queued
                .lock()
                .expect("reaction recount queue poisoned")
                .remove(&key);
            match result {
                Ok(None) => tracing::debug!(
                    channel_id = key.0,
                    message_id = key.2,
                    "reaction recount runs on another pod"
                ),
                Ok(Some(rows)) => tracing::info!(
                    channel_id = key.0,
                    message_id = key.2,
                    rows,
                    elapsed_ms = started.elapsed().as_millis() as u64,
                    "reaction counts recounted"
                ),
                Err(error) => tracing::warn!(
                    %error,
                    channel_id = key.0,
                    message_id = key.2,
                    "reaction recount failed"
                ),
            }
        });
    }

    fn fresh_cutoff(&self, previous: Option<DateTime<Utc>>) -> DateTime<Utc> {
        let cutoff = (now() + CUTOFF_LEAD).max(self.config.valid_after);
        previous.map_or(cutoff, |previous| {
            cutoff.max(previous + chrono::Duration::milliseconds(1))
        })
    }

    async fn write_state<T, F>(
        &self,
        (channel_id, bucket, _): MessageKey,
        timeouts: &mut u32,
        write: impl FnOnce() -> F,
    ) -> anyhow::Result<Option<T>>
    where
        F: Future<Output = anyhow::Result<T>>,
    {
        let mut partition = DefaultHasher::new();
        (channel_id, bucket).hash(&mut partition);
        let stripe = (partition.finish() % STATE_WRITE_STRIPES as u64) as usize;
        let result = {
            let _partition = self.state_writes[stripe].lock().await;
            write().await
        };
        match result {
            Ok(value) => Ok(Some(value)),
            Err(error) if *timeouts < STATE_WRITE_TIMEOUT_RETRIES && is_lwt_timeout(&error) => {
                *timeouts += 1;
                let backoff = STATE_WRITE_BACKOFF * 2u32.pow(*timeouts - 1);
                let jitter = RandomState::new().hash_one(*timeouts) % backoff.as_millis() as u64;
                tracing::debug!(%error, channel_id, bucket, "reaction count state write timed out, retrying");
                tokio::time::sleep(backoff + Duration::from_millis(jitter)).await;
                Ok(None)
            }
            Err(error) => Err(error),
        }
    }

    async fn recount_alone(&self, key: MessageKey) -> anyhow::Result<Option<usize>> {
        let lock_key = format!(
            "{}:{}:{}:{}",
            self.store.family().lock_prefix(),
            key.0,
            key.1,
            key.2
        );
        let token = match self.fleet.lock(&lock_key).await {
            RecountLock::Acquired(token) => token,
            RecountLock::HeldElsewhere => return Ok(None),
            RecountLock::Unavailable => return self.recount(key).await.map(Some),
        };
        let result = tokio::select! {
            result = self.recount(key) => result.map(Some),
            () = self.fleet.hold(&lock_key, &token) => Err(anyhow::anyhow!("reaction recount lock lost")),
        };
        self.fleet.release(&lock_key, &token).await;
        result
    }

    async fn recount(&self, key: MessageKey) -> anyhow::Result<usize> {
        let mut created = false;
        let mut timeouts = 0;
        loop {
            let Some(state) = self.store.state(key).await? else {
                if self.store.family() == CountFamily::PollVotes {
                    return Ok(0);
                }
                anyhow::ensure!(
                    !created,
                    "reaction count state is not readable after it was created"
                );
                let _slot = self.recount_slots.acquire().await?;
                self.fleet.pace(1).await;
                if self
                    .write_state(key, &mut timeouts, || {
                        self.store.create_state(key, self.fresh_cutoff(None))
                    })
                    .await?
                    .is_some()
                {
                    created = true;
                }
                continue;
            };
            if state.cutoff < self.config.valid_after {
                let _slot = self.recount_slots.acquire().await?;
                self.fleet.pace(1).await;
                self.write_state(key, &mut timeouts, || {
                    self.store.restart_state(
                        key,
                        self.fresh_cutoff(Some(state.cutoff)),
                        state.cutoff,
                    )
                })
                .await?;
                continue;
            }
            if state.backfilled {
                return Ok(0);
            }
            let ready_at = state.cutoff + IN_FLIGHT_WRITE_BOUND;
            let wait = (ready_at - now()).to_std().unwrap_or(Duration::ZERO);
            tokio::time::sleep(wait).await;
            let _slot = self.recount_slots.acquire().await?;
            match self.recount_from(key, state.cutoff).await? {
                RecountOutcome::Committed { rows } => return Ok(rows),
                RecountOutcome::Superseded => return Ok(0),
                RecountOutcome::Restart => continue,
            }
        }
    }

    async fn recount_from(
        &self,
        key: MessageKey,
        cutoff: DateTime<Utc>,
    ) -> anyhow::Result<RecountOutcome> {
        let mut scan = RecountScan {
            counts: HashMap::new(),
            emojis: HashMap::new(),
            seen_removed: HashMap::new(),
            previous: None,
            position: None,
            done: false,
        };
        let mut rows_read = 0;
        while !scan.done {
            let page = self.store.scan_page(key, scan.position.as_ref()).await?;
            rows_read += page.rows.len();
            self.fleet.pace(page.rows.len().max(1)).await;
            scan.done = page.last;
            scan.previous = scan.position.take();
            scan.position = page
                .rows
                .last()
                .map(|row| (row.group.0, row.group.1.clone(), row.user_id))
                .or(scan.previous.clone());
            let mut before_cutoff = HashSet::new();
            for row in page.rows {
                let created_at = row.created_at.unwrap_or(DateTime::<Utc>::UNIX_EPOCH);
                if created_at >= cutoff {
                    continue;
                }
                *scan.counts.entry(row.group.clone()).or_default() += 1;
                if self.store.family().has_emojis() {
                    scan.emojis
                        .entry(row.group.clone())
                        .and_modify(|(_, first)| *first = (*first).min(created_at))
                        .or_insert((row.emoji_animated, created_at));
                }
                before_cutoff.insert((
                    (row.group.0, row.group.1, row.user_id),
                    created_at.timestamp_millis(),
                ));
            }
            let Some(state) = self.store.state(key).await? else {
                return Ok(RecountOutcome::Superseded);
            };
            if state.cutoff != cutoff {
                return Ok(RecountOutcome::Restart);
            }
            if state.backfilled {
                return Ok(RecountOutcome::Superseded);
            }
            scan.resolve_removed(&removed_rows(self.store.family(), &state), &before_cutoff);
        }
        for ((emoji_id, emoji_name), (animated, first)) in &scan.emojis {
            self.store
                .write_emoji(key, (*emoji_id, emoji_name), *animated, *first)
                .await?;
        }
        let mut timeouts = 0;
        loop {
            let Some(state) = self.store.state(key).await? else {
                return Ok(RecountOutcome::Superseded);
            };
            if state.cutoff != cutoff {
                return Ok(RecountOutcome::Restart);
            }
            if state.backfilled {
                return Ok(RecountOutcome::Superseded);
            }
            let family = self.store.family();
            let base = scan.base(family, &removed_rows(family, &state));
            if self
                .write_state(key, &mut timeouts, || {
                    self.store.commit(key, base, cutoff, state.removed_version)
                })
                .await?
                == Some(true)
            {
                return Ok(RecountOutcome::Committed { rows: rows_read });
            }
        }
    }
}
