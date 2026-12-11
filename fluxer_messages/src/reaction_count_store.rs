// SPDX-License-Identifier: AGPL-3.0-or-later

use chrono::{DateTime, SecondsFormat, Utc};
use fluxer_svc::postgres::{self, KeyPart};
use futures::stream::{self, StreamExt};
#[cfg(feature = "scylla")]
use scylla::DeserializeRow;
#[cfg(feature = "scylla")]
use scylla::client::session::Session;
#[cfg(feature = "scylla")]
use scylla::statement::prepared::PreparedStatement;
#[cfg(feature = "scylla")]
use scylla::value::{Counter, CqlValue, Row};
use serde::Deserialize;
use serde_json::{Value, json};
use std::collections::{HashMap, HashSet};
#[cfg(feature = "scylla")]
use std::sync::Arc;

pub type MessageKey = (i64, i32, i64);
pub type ReactionKey = (i64, String, i64);
pub type GroupKey = (i64, String);

const EMOJI_TABLE: &str = "message_reaction_emojis";

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CountFamily {
    Reactions,
    PollVotes,
}

impl CountFamily {
    fn state_table(self) -> &'static str {
        match self {
            Self::Reactions => "message_reaction_count_state",
            Self::PollVotes => "message_poll_state",
        }
    }

    fn counter_table(self) -> &'static str {
        match self {
            Self::Reactions => "message_reaction_counts",
            Self::PollVotes => "message_poll_vote_counts",
        }
    }

    fn rows_table(self) -> &'static str {
        match self {
            Self::Reactions => "message_reactions",
            Self::PollVotes => "message_poll_votes",
        }
    }

    #[cfg(feature = "scylla")]
    fn group_columns(self) -> &'static str {
        match self {
            Self::Reactions => "emoji_id, emoji_name",
            Self::PollVotes => "answer_id",
        }
    }

    pub fn lock_prefix(self) -> &'static str {
        match self {
            Self::Reactions => "reaction-recount",
            Self::PollVotes => "poll-recount",
        }
    }

    pub fn base_key_text(self, (group_id, group_name): &GroupKey) -> String {
        match self {
            Self::Reactions => format!("{group_id}:{group_name}"),
            Self::PollVotes => group_id.to_string(),
        }
    }

    pub fn parse_base_key(self, text: &str) -> Option<GroupKey> {
        match self {
            Self::Reactions => {
                let (emoji_id, emoji_name) = text.split_once(':')?;
                Some((emoji_id.parse().ok()?, emoji_name.to_owned()))
            }
            Self::PollVotes => Some((text.parse().ok()?, String::new())),
        }
    }

    pub fn parse_removed_row(self, text: &str) -> Option<(ReactionKey, i64)> {
        match self {
            Self::Reactions => {
                let mut parts = text.splitn(4, ':');
                let emoji_id = parts.next()?.parse().ok()?;
                let user_id = parts.next()?.parse().ok()?;
                let created_at = parts.next()?.parse().ok()?;
                let emoji_name = parts.next()?.to_owned();
                Some(((emoji_id, emoji_name, user_id), created_at))
            }
            Self::PollVotes => {
                let mut parts = text.splitn(3, ':');
                let answer_id = parts.next()?.parse().ok()?;
                let user_id = parts.next()?.parse().ok()?;
                let created_at = parts.next()?.parse().ok()?;
                Some(((answer_id, String::new(), user_id), created_at))
            }
        }
    }

    pub fn has_emojis(self) -> bool {
        self == Self::Reactions
    }
}
#[cfg(feature = "scylla")]
const SCAN_PAGE_ROWS: i32 = 1_000;
const VIEWER_LOOKUP_CHUNK: usize = 100;

#[derive(Debug)]
pub struct CountState {
    pub message_id: i64,
    pub cutoff: DateTime<Utc>,
    pub backfilled: bool,
    pub base: HashMap<String, i32>,
    pub removed: HashSet<String>,
    pub removed_version: i32,
    pub finalized: bool,
    pub final_counts: HashMap<i32, i32>,
}

#[derive(Debug)]
pub struct CounterRow {
    pub message_id: i64,
    pub cutoff: DateTime<Utc>,
    pub group: GroupKey,
    pub delta: i64,
}

#[derive(Debug)]
pub struct EmojiRow {
    pub message_id: i64,
    pub emoji_id: i64,
    pub emoji_name: String,
    pub emoji_animated: bool,
    pub first_reacted_at: Option<DateTime<Utc>>,
}

#[derive(Debug)]
pub struct ScanRow {
    pub group: GroupKey,
    pub user_id: i64,
    pub emoji_animated: bool,
    pub created_at: Option<DateTime<Utc>>,
}

pub struct ScanPage {
    pub rows: Vec<ScanRow>,
    pub last: bool,
}

pub enum CountStore {
    #[cfg(feature = "scylla")]
    Scylla(Box<ScyllaCountStore>),
    Postgres(PostgresCountStore),
}

impl CountStore {
    pub fn postgres(kv: postgres::KvClient, family: CountFamily) -> Self {
        Self::Postgres(PostgresCountStore { kv, family })
    }

    #[cfg(feature = "scylla")]
    pub async fn scylla(db: Arc<Session>, family: CountFamily) -> anyhow::Result<Self> {
        Ok(Self::Scylla(Box::new(
            ScyllaCountStore::new(db, family).await?,
        )))
    }

    pub fn family(&self) -> CountFamily {
        match self {
            #[cfg(feature = "scylla")]
            Self::Scylla(store) => store.family,
            Self::Postgres(store) => store.family,
        }
    }

    pub async fn states(
        &self,
        channel_id: i64,
        bucket: i32,
        message_ids: &[i64],
    ) -> anyhow::Result<Vec<CountState>> {
        match self {
            #[cfg(feature = "scylla")]
            Self::Scylla(store) => store.states(channel_id, bucket, message_ids).await,
            Self::Postgres(store) => store.states(channel_id, bucket, message_ids).await,
        }
    }

    pub async fn state(&self, key: MessageKey) -> anyhow::Result<Option<CountState>> {
        let (channel_id, bucket, message_id) = key;
        Ok(self
            .states(channel_id, bucket, &[message_id])
            .await?
            .into_iter()
            .next())
    }

    pub async fn counters(
        &self,
        channel_id: i64,
        bucket: i32,
        cutoffs: Vec<(i64, DateTime<Utc>)>,
    ) -> anyhow::Result<Vec<CounterRow>> {
        match self {
            #[cfg(feature = "scylla")]
            Self::Scylla(store) => store.counters(channel_id, bucket, cutoffs).await,
            Self::Postgres(store) => store.counters(channel_id, bucket, cutoffs).await,
        }
    }

    pub async fn emojis(
        &self,
        channel_id: i64,
        bucket: i32,
        message_ids: &[i64],
    ) -> anyhow::Result<Vec<EmojiRow>> {
        match self {
            #[cfg(feature = "scylla")]
            Self::Scylla(store) => store.emojis(channel_id, bucket, message_ids).await,
            Self::Postgres(store) => store.emojis(channel_id, bucket, message_ids).await,
        }
    }

    pub async fn viewer_rows(
        &self,
        channel_id: i64,
        bucket: i32,
        lookups: Vec<(i64, GroupKey, i64)>,
    ) -> anyhow::Result<HashSet<(i64, GroupKey)>> {
        if lookups.is_empty() {
            return Ok(HashSet::new());
        }
        let chunks = lookups
            .chunks(VIEWER_LOOKUP_CHUNK)
            .map(<[_]>::to_vec)
            .collect::<Vec<_>>();
        let found = stream::iter(chunks)
            .map(|chunk| async move {
                match self {
                    #[cfg(feature = "scylla")]
                    Self::Scylla(store) => store.viewer_rows(channel_id, bucket, chunk).await,
                    Self::Postgres(store) => store.viewer_rows(channel_id, bucket, chunk).await,
                }
            })
            .buffer_unordered(4)
            .collect::<Vec<_>>()
            .await;
        let mut viewer = HashSet::new();
        for rows in found {
            viewer.extend(rows?);
        }
        Ok(viewer)
    }

    pub async fn create_state(&self, key: MessageKey, cutoff: DateTime<Utc>) -> anyhow::Result<()> {
        match self {
            #[cfg(feature = "scylla")]
            Self::Scylla(store) => store.create_state(key, cutoff).await,
            Self::Postgres(store) => store.create_state(key, cutoff).await,
        }
    }

    pub async fn restart_state(
        &self,
        key: MessageKey,
        cutoff: DateTime<Utc>,
        previous: DateTime<Utc>,
    ) -> anyhow::Result<()> {
        match self {
            #[cfg(feature = "scylla")]
            Self::Scylla(store) => store.restart_state(key, cutoff, previous).await,
            Self::Postgres(store) => store.restart_state(key, cutoff, previous).await,
        }
    }

    pub async fn scan_page(
        &self,
        key: MessageKey,
        #[cfg_attr(not(feature = "scylla"), expect(unused_variables))] after: Option<&ReactionKey>,
    ) -> anyhow::Result<ScanPage> {
        match self {
            #[cfg(feature = "scylla")]
            Self::Scylla(store) => store.scan_page(key, after).await,
            Self::Postgres(store) => store.scan_all(key).await,
        }
    }

    pub async fn write_emoji(
        &self,
        key: MessageKey,
        emoji: (i64, &str),
        animated: bool,
        first: DateTime<Utc>,
    ) -> anyhow::Result<()> {
        match self {
            #[cfg(feature = "scylla")]
            Self::Scylla(store) => store.write_emoji(key, emoji, animated, first).await,
            Self::Postgres(store) => store.write_emoji(key, emoji, animated, first).await,
        }
    }

    pub async fn commit(
        &self,
        key: MessageKey,
        base: HashMap<String, i32>,
        cutoff: DateTime<Utc>,
        removed_version: i32,
    ) -> anyhow::Result<bool> {
        match self {
            #[cfg(feature = "scylla")]
            Self::Scylla(store) => store.commit(key, base, cutoff, removed_version).await,
            Self::Postgres(store) => store.commit(key, base, cutoff, removed_version).await,
        }
    }
}

#[cfg(feature = "scylla")]
#[derive(DeserializeRow)]
struct ScyllaStateRow {
    message_id: i64,
    cutoff: DateTime<Utc>,
    backfilled: Option<bool>,
    base: Option<HashMap<String, i32>>,
    removed: Option<HashSet<String>>,
    removed_version: Option<i32>,
}

#[cfg(feature = "scylla")]
#[derive(DeserializeRow)]
struct ScyllaPollStateRow {
    message_id: i64,
    cutoff: Option<DateTime<Utc>>,
    backfilled: Option<bool>,
    base: Option<HashMap<String, i32>>,
    removed: Option<HashSet<String>>,
    removed_version: Option<i32>,
    finalized: Option<bool>,
    final_counts: Option<HashMap<i32, i32>>,
}

#[cfg(feature = "scylla")]
#[derive(DeserializeRow)]
struct ScyllaCounterRow {
    message_id: i64,
    cutoff: DateTime<Utc>,
    emoji_id: i64,
    emoji_name: String,
    delta: Counter,
}

#[cfg(feature = "scylla")]
#[derive(DeserializeRow)]
struct ScyllaPollCounterRow {
    message_id: i64,
    cutoff: DateTime<Utc>,
    answer_id: i32,
    delta: Counter,
}

#[cfg(feature = "scylla")]
#[derive(DeserializeRow)]
struct ScyllaEmojiRow {
    message_id: i64,
    emoji_id: i64,
    emoji_name: String,
    emoji_animated: Option<bool>,
    first_reacted_at: Option<DateTime<Utc>>,
}

#[cfg(feature = "scylla")]
#[derive(DeserializeRow)]
struct ScyllaViewerRow {
    message_id: i64,
    emoji_id: i64,
    emoji_name: String,
}

#[cfg(feature = "scylla")]
#[derive(DeserializeRow)]
struct ScyllaPollViewerRow {
    message_id: i64,
    answer_id: i32,
}

#[cfg(feature = "scylla")]
#[derive(DeserializeRow)]
struct ScyllaScanRow {
    emoji_id: i64,
    emoji_name: String,
    user_id: i64,
    emoji_animated: Option<bool>,
    created_at: Option<DateTime<Utc>>,
}

#[cfg(feature = "scylla")]
#[derive(DeserializeRow)]
struct ScyllaPollScanRow {
    answer_id: i32,
    user_id: i64,
    created_at: Option<DateTime<Utc>>,
}

#[cfg(feature = "scylla")]
pub struct ScyllaCountStore {
    db: Arc<Session>,
    family: CountFamily,
    stmt_states: PreparedStatement,
    stmt_counters: PreparedStatement,
    stmt_emojis: Option<PreparedStatement>,
    stmt_viewer: PreparedStatement,
    stmt_create_state: PreparedStatement,
    stmt_restart_state: PreparedStatement,
    stmt_scan_first: PreparedStatement,
    stmt_scan_after: PreparedStatement,
    stmt_write_emoji: Option<PreparedStatement>,
    stmt_commit: PreparedStatement,
}

#[cfg(feature = "scylla")]
pub fn is_lwt_timeout(error: &anyhow::Error) -> bool {
    use scylla::errors::{DbError, ExecutionError, RequestAttemptError, WriteType};
    matches!(
        error.downcast_ref::<ExecutionError>(),
        Some(
            ExecutionError::RequestTimeout(_)
                | ExecutionError::LastAttemptError(RequestAttemptError::DbError(
                    DbError::WriteTimeout {
                        write_type: WriteType::Cas,
                        ..
                    },
                    _,
                ))
        )
    )
}

#[cfg(not(feature = "scylla"))]
pub fn is_lwt_timeout(_error: &anyhow::Error) -> bool {
    false
}

#[cfg(feature = "scylla")]
fn lwt_applied(result: scylla::response::query_result::QueryResult) -> anyhow::Result<bool> {
    let rows = result.into_rows_result()?;
    let applied_index = rows
        .column_specs()
        .iter()
        .position(|spec| spec.name() == "[applied]")
        .ok_or_else(|| anyhow::anyhow!("lightweight transaction returned no [applied] column"))?;
    let row = rows
        .maybe_first_row::<Row>()?
        .ok_or_else(|| anyhow::anyhow!("lightweight transaction returned no row"))?;
    Ok(matches!(
        row.columns.get(applied_index).cloned().flatten(),
        Some(CqlValue::Boolean(true))
    ))
}

#[cfg(feature = "scylla")]
fn poll_answer_id(group_id: i64) -> anyhow::Result<i32> {
    i32::try_from(group_id)
        .map_err(|_| anyhow::anyhow!("poll answer id {group_id} is out of range"))
}

#[cfg(feature = "scylla")]
impl ScyllaCountStore {
    async fn new(db: Arc<Session>, family: CountFamily) -> anyhow::Result<Self> {
        let state_table = family.state_table();
        let counter_table = family.counter_table();
        let rows_table = family.rows_table();
        let group = family.group_columns();
        let state_columns = match family {
            CountFamily::Reactions => {
                "message_id, cutoff, backfilled, base, removed, removed_version"
            }
            CountFamily::PollVotes => {
                "message_id, cutoff, backfilled, base, removed, removed_version, finalized, final_counts"
            }
        };
        let scan_columns = match family {
            CountFamily::Reactions => "emoji_id, emoji_name, user_id, emoji_animated, created_at",
            CountFamily::PollVotes => "answer_id, user_id, created_at",
        };
        let scan_after = match family {
            CountFamily::Reactions => "(emoji_id, emoji_name, user_id) > (?, ?, ?)",
            CountFamily::PollVotes => "(answer_id, user_id) > (?, ?)",
        };
        let create_state = match family {
            CountFamily::Reactions => format!(
                "INSERT INTO {state_table} (channel_id, bucket, message_id, cutoff, backfilled, removed_version) VALUES (?, ?, ?, ?, false, 0) IF NOT EXISTS"
            ),
            CountFamily::PollVotes => format!(
                "INSERT INTO {state_table} (channel_id, bucket, message_id, cutoff, backfilled, removed_version, finalized) VALUES (?, ?, ?, ?, false, 0, false) IF NOT EXISTS"
            ),
        };
        let stmt_states = db
            .prepare(format!(
                "SELECT {state_columns} FROM {state_table} WHERE channel_id = ? AND bucket = ? AND message_id IN ?"
            ))
            .await?;
        let stmt_counters = db
            .prepare(format!(
                "SELECT message_id, cutoff, {group}, delta FROM {counter_table} WHERE channel_id = ? AND bucket = ? AND (message_id, cutoff) IN ?"
            ))
            .await?;
        let stmt_viewer = db
            .prepare(format!(
                "SELECT message_id, {group} FROM {rows_table} WHERE channel_id = ? AND bucket = ? AND (message_id, {group}, user_id) IN ?"
            ))
            .await?;
        let stmt_create_state = db.prepare(create_state).await?;
        let stmt_restart_state = db
            .prepare(format!(
                "UPDATE {state_table} SET cutoff = ?, backfilled = false, base = null, removed = null, removed_version = 0 WHERE channel_id = ? AND bucket = ? AND message_id = ? IF cutoff = ?"
            ))
            .await?;
        let stmt_scan_first = db
            .prepare(format!(
                "SELECT {scan_columns} FROM {rows_table} WHERE channel_id = ? AND bucket = ? AND message_id = ? LIMIT ?"
            ))
            .await?;
        let stmt_scan_after = db
            .prepare(format!(
                "SELECT {scan_columns} FROM {rows_table} WHERE channel_id = ? AND bucket = ? AND message_id = ? AND {scan_after} LIMIT ?"
            ))
            .await?;
        let stmt_commit = db
            .prepare(format!(
                "UPDATE {state_table} SET backfilled = true, base = ?, removed = null WHERE channel_id = ? AND bucket = ? AND message_id = ? IF cutoff = ? AND backfilled = false AND removed_version = ?"
            ))
            .await?;
        let (stmt_emojis, stmt_write_emoji) = if family.has_emojis() {
            (
                Some(
                    db.prepare(format!(
                        "SELECT message_id, emoji_id, emoji_name, emoji_animated, first_reacted_at FROM {EMOJI_TABLE} WHERE channel_id = ? AND bucket = ? AND message_id IN ?"
                    ))
                    .await?,
                ),
                Some(
                    db.prepare(format!(
                        "INSERT INTO {EMOJI_TABLE} (channel_id, bucket, message_id, emoji_id, emoji_name, emoji_animated, first_reacted_at) VALUES (?, ?, ?, ?, ?, ?, ?)"
                    ))
                    .await?,
                ),
            )
        } else {
            (None, None)
        };
        Ok(Self {
            db,
            family,
            stmt_states,
            stmt_counters,
            stmt_emojis,
            stmt_viewer,
            stmt_create_state,
            stmt_restart_state,
            stmt_scan_first,
            stmt_scan_after,
            stmt_write_emoji,
            stmt_commit,
        })
    }

    async fn states(
        &self,
        channel_id: i64,
        bucket: i32,
        message_ids: &[i64],
    ) -> anyhow::Result<Vec<CountState>> {
        let result = self
            .db
            .execute_unpaged(
                &self.stmt_states,
                (channel_id, bucket, message_ids.to_vec()),
            )
            .await?;
        let rows = result.into_rows_result()?;
        let mut states = Vec::new();
        match self.family {
            CountFamily::Reactions => {
                for row in rows.rows::<ScyllaStateRow>()? {
                    let row = row?;
                    states.push(CountState {
                        message_id: row.message_id,
                        cutoff: row.cutoff,
                        backfilled: row.backfilled == Some(true),
                        base: row.base.unwrap_or_default(),
                        removed: row.removed.unwrap_or_default(),
                        removed_version: row.removed_version.unwrap_or(0),
                        finalized: false,
                        final_counts: HashMap::new(),
                    });
                }
            }
            CountFamily::PollVotes => {
                for row in rows.rows::<ScyllaPollStateRow>()? {
                    let row = row?;
                    let Some(cutoff) = row.cutoff else {
                        continue;
                    };
                    states.push(CountState {
                        message_id: row.message_id,
                        cutoff,
                        backfilled: row.backfilled == Some(true),
                        base: row.base.unwrap_or_default(),
                        removed: row.removed.unwrap_or_default(),
                        removed_version: row.removed_version.unwrap_or(0),
                        finalized: row.finalized == Some(true),
                        final_counts: row.final_counts.unwrap_or_default(),
                    });
                }
            }
        }
        Ok(states)
    }

    async fn counters(
        &self,
        channel_id: i64,
        bucket: i32,
        cutoffs: Vec<(i64, DateTime<Utc>)>,
    ) -> anyhow::Result<Vec<CounterRow>> {
        let result = self
            .db
            .execute_unpaged(&self.stmt_counters, (channel_id, bucket, cutoffs))
            .await?;
        let rows = result.into_rows_result()?;
        let mut counters = Vec::new();
        match self.family {
            CountFamily::Reactions => {
                for row in rows.rows::<ScyllaCounterRow>()? {
                    let row = row?;
                    counters.push(CounterRow {
                        message_id: row.message_id,
                        cutoff: row.cutoff,
                        group: (row.emoji_id, row.emoji_name),
                        delta: row.delta.0,
                    });
                }
            }
            CountFamily::PollVotes => {
                for row in rows.rows::<ScyllaPollCounterRow>()? {
                    let row = row?;
                    counters.push(CounterRow {
                        message_id: row.message_id,
                        cutoff: row.cutoff,
                        group: (i64::from(row.answer_id), String::new()),
                        delta: row.delta.0,
                    });
                }
            }
        }
        Ok(counters)
    }

    async fn emojis(
        &self,
        channel_id: i64,
        bucket: i32,
        message_ids: &[i64],
    ) -> anyhow::Result<Vec<EmojiRow>> {
        let Some(stmt_emojis) = &self.stmt_emojis else {
            return Ok(Vec::new());
        };
        let result = self
            .db
            .execute_unpaged(stmt_emojis, (channel_id, bucket, message_ids.to_vec()))
            .await?;
        let mut rows = Vec::new();
        for row in result.into_rows_result()?.rows::<ScyllaEmojiRow>()? {
            let row = row?;
            rows.push(EmojiRow {
                message_id: row.message_id,
                emoji_id: row.emoji_id,
                emoji_name: row.emoji_name,
                emoji_animated: row.emoji_animated.unwrap_or(false),
                first_reacted_at: row.first_reacted_at,
            });
        }
        Ok(rows)
    }

    async fn viewer_rows(
        &self,
        channel_id: i64,
        bucket: i32,
        lookups: Vec<(i64, GroupKey, i64)>,
    ) -> anyhow::Result<HashSet<(i64, GroupKey)>> {
        let mut found = HashSet::new();
        match self.family {
            CountFamily::Reactions => {
                let keys = lookups
                    .into_iter()
                    .map(|(message_id, (emoji_id, emoji_name), user_id)| {
                        (message_id, emoji_id, emoji_name, user_id)
                    })
                    .collect::<Vec<_>>();
                let result = self
                    .db
                    .execute_unpaged(&self.stmt_viewer, (channel_id, bucket, keys))
                    .await?;
                for row in result.into_rows_result()?.rows::<ScyllaViewerRow>()? {
                    let row = row?;
                    found.insert((row.message_id, (row.emoji_id, row.emoji_name)));
                }
            }
            CountFamily::PollVotes => {
                let keys = lookups
                    .into_iter()
                    .map(|(message_id, (answer_id, _), user_id)| {
                        Ok((message_id, poll_answer_id(answer_id)?, user_id))
                    })
                    .collect::<anyhow::Result<Vec<_>>>()?;
                let result = self
                    .db
                    .execute_unpaged(&self.stmt_viewer, (channel_id, bucket, keys))
                    .await?;
                for row in result.into_rows_result()?.rows::<ScyllaPollViewerRow>()? {
                    let row = row?;
                    found.insert((row.message_id, (i64::from(row.answer_id), String::new())));
                }
            }
        }
        Ok(found)
    }

    async fn create_state(&self, key: MessageKey, cutoff: DateTime<Utc>) -> anyhow::Result<()> {
        let (channel_id, bucket, message_id) = key;
        self.db
            .execute_unpaged(
                &self.stmt_create_state,
                (channel_id, bucket, message_id, cutoff),
            )
            .await?;
        Ok(())
    }

    async fn restart_state(
        &self,
        key: MessageKey,
        cutoff: DateTime<Utc>,
        previous: DateTime<Utc>,
    ) -> anyhow::Result<()> {
        let (channel_id, bucket, message_id) = key;
        self.db
            .execute_unpaged(
                &self.stmt_restart_state,
                (cutoff, channel_id, bucket, message_id, previous),
            )
            .await?;
        Ok(())
    }

    async fn scan_page(
        &self,
        key: MessageKey,
        after: Option<&ReactionKey>,
    ) -> anyhow::Result<ScanPage> {
        let (channel_id, bucket, message_id) = key;
        let result = match (self.family, after) {
            (_, None) => {
                self.db
                    .execute_unpaged(
                        &self.stmt_scan_first,
                        (channel_id, bucket, message_id, SCAN_PAGE_ROWS),
                    )
                    .await?
            }
            (CountFamily::Reactions, Some((emoji_id, emoji_name, user_id))) => {
                self.db
                    .execute_unpaged(
                        &self.stmt_scan_after,
                        (
                            channel_id,
                            bucket,
                            message_id,
                            *emoji_id,
                            emoji_name.as_str(),
                            *user_id,
                            SCAN_PAGE_ROWS,
                        ),
                    )
                    .await?
            }
            (CountFamily::PollVotes, Some((answer_id, _, user_id))) => {
                self.db
                    .execute_unpaged(
                        &self.stmt_scan_after,
                        (
                            channel_id,
                            bucket,
                            message_id,
                            poll_answer_id(*answer_id)?,
                            *user_id,
                            SCAN_PAGE_ROWS,
                        ),
                    )
                    .await?
            }
        };
        let page = result.into_rows_result()?;
        let mut rows = Vec::new();
        match self.family {
            CountFamily::Reactions => {
                for row in page.rows::<ScyllaScanRow>()? {
                    let row = row?;
                    rows.push(ScanRow {
                        group: (row.emoji_id, row.emoji_name),
                        user_id: row.user_id,
                        emoji_animated: row.emoji_animated.unwrap_or(false),
                        created_at: row.created_at,
                    });
                }
            }
            CountFamily::PollVotes => {
                for row in page.rows::<ScyllaPollScanRow>()? {
                    let row = row?;
                    rows.push(ScanRow {
                        group: (i64::from(row.answer_id), String::new()),
                        user_id: row.user_id,
                        emoji_animated: false,
                        created_at: row.created_at,
                    });
                }
            }
        }
        let last = rows.len() < SCAN_PAGE_ROWS as usize;
        Ok(ScanPage { rows, last })
    }

    async fn write_emoji(
        &self,
        key: MessageKey,
        (emoji_id, emoji_name): (i64, &str),
        animated: bool,
        first: DateTime<Utc>,
    ) -> anyhow::Result<()> {
        let Some(stmt_write_emoji) = &self.stmt_write_emoji else {
            return Ok(());
        };
        let (channel_id, bucket, message_id) = key;
        self.db
            .execute_unpaged(
                stmt_write_emoji,
                (
                    channel_id, bucket, message_id, emoji_id, emoji_name, animated, first,
                ),
            )
            .await?;
        Ok(())
    }

    async fn commit(
        &self,
        key: MessageKey,
        base: HashMap<String, i32>,
        cutoff: DateTime<Utc>,
        removed_version: i32,
    ) -> anyhow::Result<bool> {
        let (channel_id, bucket, message_id) = key;
        lwt_applied(
            self.db
                .execute_unpaged(
                    &self.stmt_commit,
                    (
                        base,
                        channel_id,
                        bucket,
                        message_id,
                        cutoff,
                        removed_version,
                    ),
                )
                .await?,
        )
    }
}

pub struct PostgresCountStore {
    kv: postgres::KvClient,
    family: CountFamily,
}

#[derive(Deserialize)]
struct KvStateRow {
    message_id: i64,
    cutoff: Option<i64>,
    backfilled: Option<bool>,
    base: Option<Vec<(String, i32)>>,
    removed: Option<Vec<String>>,
    removed_version: Option<i32>,
    finalized: Option<bool>,
    final_counts: Option<Vec<(i32, i32)>>,
}

#[derive(Deserialize)]
struct KvCounterRow {
    message_id: i64,
    cutoff: i64,
    #[serde(flatten)]
    group: KvGroup,
    delta: i64,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum KvGroup {
    Emoji { emoji_id: i64, emoji_name: String },
    Answer { answer_id: i64 },
}

impl KvGroup {
    fn into_key(self) -> GroupKey {
        match self {
            Self::Emoji {
                emoji_id,
                emoji_name,
            } => (emoji_id, emoji_name),
            Self::Answer { answer_id } => (answer_id, String::new()),
        }
    }
}

#[derive(Deserialize)]
struct KvEmojiRow {
    message_id: i64,
    emoji_id: i64,
    emoji_name: String,
    emoji_animated: Option<bool>,
    first_reacted_at: Option<i64>,
}

#[derive(Deserialize)]
struct KvScanRow {
    #[serde(flatten)]
    group: KvGroup,
    user_id: i64,
    emoji_animated: Option<bool>,
    created_at: Option<i64>,
}

fn kv_bigint(value: i64) -> Value {
    json!({"__fluxer_type": "bigint", "value": value.to_string()})
}

fn kv_date(value: DateTime<Utc>) -> Value {
    json!({"__fluxer_type": "date", "value": value.to_rfc3339_opts(SecondsFormat::Millis, true)})
}

fn kv_millis(value: i64) -> anyhow::Result<DateTime<Utc>> {
    DateTime::<Utc>::from_timestamp_millis(value)
        .ok_or_else(|| anyhow::anyhow!("invalid stored timestamp {value}"))
}

fn kv_decode<T: for<'de> Deserialize<'de>>(row: Value) -> anyhow::Result<T> {
    Ok(serde_json::from_value(
        postgres::decode_row_dates_as_millis(row)?,
    )?)
}

impl PostgresCountStore {
    fn partition(channel_id: i64, bucket: i32) -> anyhow::Result<String> {
        postgres::kv_key(&[KeyPart::BigInt(channel_id), KeyPart::Number(bucket.into())])
    }

    fn state_key((channel_id, bucket, message_id): MessageKey) -> anyhow::Result<String> {
        postgres::kv_key(&[
            KeyPart::BigInt(channel_id),
            KeyPart::Number(bucket.into()),
            KeyPart::BigInt(message_id),
        ])
    }

    fn row_key(
        &self,
        (channel_id, bucket, message_id): MessageKey,
        (group_id, group_name): &GroupKey,
        user_id: i64,
    ) -> anyhow::Result<String> {
        match self.family {
            CountFamily::Reactions => postgres::kv_key(&[
                KeyPart::BigInt(channel_id),
                KeyPart::Number(bucket.into()),
                KeyPart::BigInt(message_id),
                KeyPart::BigInt(*group_id),
                KeyPart::String(group_name),
                KeyPart::BigInt(user_id),
            ]),
            CountFamily::PollVotes => postgres::kv_key(&[
                KeyPart::BigInt(channel_id),
                KeyPart::Number(bucket.into()),
                KeyPart::BigInt(message_id),
                KeyPart::Number(*group_id),
                KeyPart::BigInt(user_id),
            ]),
        }
    }

    async fn message_rows(
        &self,
        table: &str,
        channel_id: i64,
        bucket: i32,
        message_ids: &[i64],
    ) -> anyhow::Result<Vec<Value>> {
        let rows = self
            .kv
            .get_partition_rows_by_bigint_field_values(
                table,
                &Self::partition(channel_id, bucket)?,
                "message_id",
                message_ids,
            )
            .await?;
        Ok(rows.into_iter().map(|(_, row)| row).collect())
    }

    async fn states(
        &self,
        channel_id: i64,
        bucket: i32,
        message_ids: &[i64],
    ) -> anyhow::Result<Vec<CountState>> {
        let mut states = Vec::new();
        for row in self
            .message_rows(self.family.state_table(), channel_id, bucket, message_ids)
            .await?
        {
            let row: KvStateRow = kv_decode(row)?;
            let Some(cutoff) = row.cutoff else {
                continue;
            };
            states.push(CountState {
                message_id: row.message_id,
                cutoff: kv_millis(cutoff)?,
                backfilled: row.backfilled == Some(true),
                base: row.base.unwrap_or_default().into_iter().collect(),
                removed: row.removed.unwrap_or_default().into_iter().collect(),
                removed_version: row.removed_version.unwrap_or(0),
                finalized: row.finalized == Some(true),
                final_counts: row.final_counts.unwrap_or_default().into_iter().collect(),
            });
        }
        Ok(states)
    }

    async fn counters(
        &self,
        channel_id: i64,
        bucket: i32,
        cutoffs: Vec<(i64, DateTime<Utc>)>,
    ) -> anyhow::Result<Vec<CounterRow>> {
        let wanted = cutoffs
            .iter()
            .map(|(message_id, cutoff)| (*message_id, cutoff.timestamp_millis()))
            .collect::<HashSet<_>>();
        let message_ids = cutoffs
            .iter()
            .map(|(message_id, _)| *message_id)
            .collect::<Vec<_>>();
        let mut rows = Vec::new();
        for row in self
            .message_rows(
                self.family.counter_table(),
                channel_id,
                bucket,
                &message_ids,
            )
            .await?
        {
            let row: KvCounterRow = kv_decode(row)?;
            if !wanted.contains(&(row.message_id, row.cutoff)) {
                continue;
            }
            rows.push(CounterRow {
                message_id: row.message_id,
                cutoff: kv_millis(row.cutoff)?,
                group: row.group.into_key(),
                delta: row.delta,
            });
        }
        Ok(rows)
    }

    async fn emojis(
        &self,
        channel_id: i64,
        bucket: i32,
        message_ids: &[i64],
    ) -> anyhow::Result<Vec<EmojiRow>> {
        if !self.family.has_emojis() {
            return Ok(Vec::new());
        }
        let mut rows = Vec::new();
        for row in self
            .message_rows(EMOJI_TABLE, channel_id, bucket, message_ids)
            .await?
        {
            let row: KvEmojiRow = kv_decode(row)?;
            rows.push(EmojiRow {
                message_id: row.message_id,
                emoji_id: row.emoji_id,
                emoji_name: row.emoji_name,
                emoji_animated: row.emoji_animated.unwrap_or(false),
                first_reacted_at: row.first_reacted_at.map(kv_millis).transpose()?,
            });
        }
        Ok(rows)
    }

    async fn viewer_rows(
        &self,
        channel_id: i64,
        bucket: i32,
        lookups: Vec<(i64, GroupKey, i64)>,
    ) -> anyhow::Result<HashSet<(i64, GroupKey)>> {
        let mut keys = HashMap::new();
        for (message_id, group, user_id) in lookups {
            let key = self.row_key((channel_id, bucket, message_id), &group, user_id)?;
            keys.insert(key, (message_id, group));
        }
        let row_keys = keys.keys().cloned().collect::<Vec<_>>();
        Ok(self
            .kv
            .get_rows(self.family.rows_table(), &row_keys)
            .await?
            .into_iter()
            .filter_map(|(key, _)| keys.get(&key).cloned())
            .collect())
    }

    async fn create_state(&self, key: MessageKey, cutoff: DateTime<Utc>) -> anyhow::Result<()> {
        let (channel_id, bucket, message_id) = key;
        let mut row = json!({
            "channel_id": kv_bigint(channel_id),
            "bucket": bucket,
            "message_id": kv_bigint(message_id),
            "cutoff": kv_date(cutoff),
            "backfilled": false,
            "base": null,
            "removed": null,
            "removed_version": 0,
        });
        if self.family == CountFamily::PollVotes {
            row["finalized"] = Value::Bool(false);
        }
        self.kv
            .insert_row_if_absent(
                self.family.state_table(),
                &Self::partition(channel_id, bucket)?,
                &Self::state_key(key)?,
                &row,
                None,
            )
            .await?;
        Ok(())
    }

    async fn restart_state(
        &self,
        key: MessageKey,
        cutoff: DateTime<Utc>,
        previous: DateTime<Utc>,
    ) -> anyhow::Result<()> {
        self.kv
            .merge_row_if_contains(
                self.family.state_table(),
                &Self::state_key(key)?,
                &json!({"cutoff": kv_date(previous)}),
                &json!({
                    "cutoff": kv_date(cutoff),
                    "backfilled": false,
                    "base": null,
                    "removed": null,
                    "removed_version": 0,
                }),
            )
            .await?;
        Ok(())
    }

    async fn scan_all(&self, key: MessageKey) -> anyhow::Result<ScanPage> {
        let (channel_id, bucket, message_id) = key;
        let mut rows = Vec::new();
        for row in self
            .message_rows(self.family.rows_table(), channel_id, bucket, &[message_id])
            .await?
        {
            let row: KvScanRow = kv_decode(row)?;
            rows.push(ScanRow {
                group: row.group.into_key(),
                user_id: row.user_id,
                emoji_animated: row.emoji_animated.unwrap_or(false),
                created_at: row.created_at.map(kv_millis).transpose()?,
            });
        }
        rows.sort_by(|left, right| (&left.group, left.user_id).cmp(&(&right.group, right.user_id)));
        Ok(ScanPage { rows, last: true })
    }

    async fn write_emoji(
        &self,
        key: MessageKey,
        (emoji_id, emoji_name): (i64, &str),
        animated: bool,
        first: DateTime<Utc>,
    ) -> anyhow::Result<()> {
        if !self.family.has_emojis() {
            return Ok(());
        }
        let (channel_id, bucket, message_id) = key;
        let row_key = postgres::kv_key(&[
            KeyPart::BigInt(channel_id),
            KeyPart::Number(bucket.into()),
            KeyPart::BigInt(message_id),
            KeyPart::BigInt(emoji_id),
            KeyPart::String(emoji_name),
        ])?;
        let row = json!({
            "channel_id": kv_bigint(channel_id),
            "bucket": bucket,
            "message_id": kv_bigint(message_id),
            "emoji_id": kv_bigint(emoji_id),
            "emoji_name": emoji_name,
            "emoji_animated": animated,
            "first_reacted_at": kv_date(first),
        });
        self.kv
            .upsert_row(
                EMOJI_TABLE,
                &Self::partition(channel_id, bucket)?,
                &row_key,
                &row,
            )
            .await
    }

    async fn commit(
        &self,
        key: MessageKey,
        base: HashMap<String, i32>,
        cutoff: DateTime<Utc>,
        removed_version: i32,
    ) -> anyhow::Result<bool> {
        let entries = base
            .into_iter()
            .map(|(group, count)| json!([group, count]))
            .collect::<Vec<_>>();
        self.kv
            .merge_row_if_contains(
                self.family.state_table(),
                &Self::state_key(key)?,
                &json!({
                    "cutoff": kv_date(cutoff),
                    "backfilled": false,
                    "removed_version": removed_version,
                }),
                &json!({
                    "backfilled": true,
                    "base": {"__fluxer_type": "map", "value": entries},
                    "removed": null,
                }),
            )
            .await
    }
}
