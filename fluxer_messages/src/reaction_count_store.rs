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

const STATE_TABLE: &str = "message_reaction_count_state";
const COUNTER_TABLE: &str = "message_reaction_counts";
const EMOJI_TABLE: &str = "message_reaction_emojis";
const REACTION_TABLE: &str = "message_reactions";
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
}

#[derive(Debug)]
pub struct CounterRow {
    pub message_id: i64,
    pub cutoff: DateTime<Utc>,
    pub emoji_id: i64,
    pub emoji_name: String,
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
    pub emoji_id: i64,
    pub emoji_name: String,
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
    pub fn postgres(kv: postgres::KvClient) -> Self {
        Self::Postgres(PostgresCountStore { kv })
    }

    #[cfg(feature = "scylla")]
    pub async fn scylla(db: Arc<Session>) -> anyhow::Result<Self> {
        Ok(Self::Scylla(Box::new(ScyllaCountStore::new(db).await?)))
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

    pub async fn viewer_reactions(
        &self,
        channel_id: i64,
        bucket: i32,
        lookups: Vec<(i64, i64, String, i64)>,
    ) -> anyhow::Result<HashSet<(i64, i64, String)>> {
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
                    Self::Scylla(store) => store.viewer_reactions(channel_id, bucket, chunk).await,
                    Self::Postgres(store) => {
                        store.viewer_reactions(channel_id, bucket, chunk).await
                    }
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
struct ScyllaCounterRow {
    message_id: i64,
    cutoff: DateTime<Utc>,
    emoji_id: i64,
    emoji_name: String,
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
struct ScyllaScanRow {
    emoji_id: i64,
    emoji_name: String,
    user_id: i64,
    emoji_animated: Option<bool>,
    created_at: Option<DateTime<Utc>>,
}

#[cfg(feature = "scylla")]
pub struct ScyllaCountStore {
    db: Arc<Session>,
    stmt_states: PreparedStatement,
    stmt_counters: PreparedStatement,
    stmt_emojis: PreparedStatement,
    stmt_viewer: PreparedStatement,
    stmt_create_state: PreparedStatement,
    stmt_restart_state: PreparedStatement,
    stmt_scan_first: PreparedStatement,
    stmt_scan_after: PreparedStatement,
    stmt_write_emoji: PreparedStatement,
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
impl ScyllaCountStore {
    async fn new(db: Arc<Session>) -> anyhow::Result<Self> {
        let stmt_states = db
            .prepare(
                "SELECT message_id, cutoff, backfilled, base, removed, removed_version FROM message_reaction_count_state WHERE channel_id = ? AND bucket = ? AND message_id IN ?",
            )
            .await?;
        let stmt_counters = db
            .prepare(
                "SELECT message_id, cutoff, emoji_id, emoji_name, delta FROM message_reaction_counts WHERE channel_id = ? AND bucket = ? AND (message_id, cutoff) IN ?",
            )
            .await?;
        let stmt_emojis = db
            .prepare(
                "SELECT message_id, emoji_id, emoji_name, emoji_animated, first_reacted_at FROM message_reaction_emojis WHERE channel_id = ? AND bucket = ? AND message_id IN ?",
            )
            .await?;
        let stmt_viewer = db
            .prepare(
                "SELECT message_id, emoji_id, emoji_name FROM message_reactions WHERE channel_id = ? AND bucket = ? AND (message_id, emoji_id, emoji_name, user_id) IN ?",
            )
            .await?;
        let stmt_create_state = db
            .prepare(
                "INSERT INTO message_reaction_count_state (channel_id, bucket, message_id, cutoff, backfilled, removed_version) VALUES (?, ?, ?, ?, false, 0) IF NOT EXISTS",
            )
            .await?;
        let stmt_restart_state = db
            .prepare(
                "UPDATE message_reaction_count_state SET cutoff = ?, backfilled = false, base = null, removed = null, removed_version = 0 WHERE channel_id = ? AND bucket = ? AND message_id = ? IF cutoff = ?",
            )
            .await?;
        let stmt_scan_first = db
            .prepare(
                "SELECT emoji_id, emoji_name, user_id, emoji_animated, created_at FROM message_reactions WHERE channel_id = ? AND bucket = ? AND message_id = ? LIMIT ?",
            )
            .await?;
        let stmt_scan_after = db
            .prepare(
                "SELECT emoji_id, emoji_name, user_id, emoji_animated, created_at FROM message_reactions WHERE channel_id = ? AND bucket = ? AND message_id = ? AND (emoji_id, emoji_name, user_id) > (?, ?, ?) LIMIT ?",
            )
            .await?;
        let stmt_write_emoji = db
            .prepare(
                "INSERT INTO message_reaction_emojis (channel_id, bucket, message_id, emoji_id, emoji_name, emoji_animated, first_reacted_at) VALUES (?, ?, ?, ?, ?, ?, ?)",
            )
            .await?;
        let stmt_commit = db
            .prepare(
                "UPDATE message_reaction_count_state SET backfilled = true, base = ?, removed = null WHERE channel_id = ? AND bucket = ? AND message_id = ? IF cutoff = ? AND backfilled = false AND removed_version = ?",
            )
            .await?;
        Ok(Self {
            db,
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
        let mut states = Vec::new();
        for row in result.into_rows_result()?.rows::<ScyllaStateRow>()? {
            let row = row?;
            states.push(CountState {
                message_id: row.message_id,
                cutoff: row.cutoff,
                backfilled: row.backfilled == Some(true),
                base: row.base.unwrap_or_default(),
                removed: row.removed.unwrap_or_default(),
                removed_version: row.removed_version.unwrap_or(0),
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
        let result = self
            .db
            .execute_unpaged(&self.stmt_counters, (channel_id, bucket, cutoffs))
            .await?;
        let mut rows = Vec::new();
        for row in result.into_rows_result()?.rows::<ScyllaCounterRow>()? {
            let row = row?;
            rows.push(CounterRow {
                message_id: row.message_id,
                cutoff: row.cutoff,
                emoji_id: row.emoji_id,
                emoji_name: row.emoji_name,
                delta: row.delta.0,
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
        let result = self
            .db
            .execute_unpaged(
                &self.stmt_emojis,
                (channel_id, bucket, message_ids.to_vec()),
            )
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

    async fn viewer_reactions(
        &self,
        channel_id: i64,
        bucket: i32,
        lookups: Vec<(i64, i64, String, i64)>,
    ) -> anyhow::Result<HashSet<(i64, i64, String)>> {
        let result = self
            .db
            .execute_unpaged(&self.stmt_viewer, (channel_id, bucket, lookups))
            .await?;
        let mut found = HashSet::new();
        for row in result.into_rows_result()?.rows::<ScyllaViewerRow>()? {
            let row = row?;
            found.insert((row.message_id, row.emoji_id, row.emoji_name));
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
        let result = match after {
            None => {
                self.db
                    .execute_unpaged(
                        &self.stmt_scan_first,
                        (channel_id, bucket, message_id, SCAN_PAGE_ROWS),
                    )
                    .await?
            }
            Some((emoji_id, emoji_name, user_id)) => {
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
        };
        let mut rows = Vec::new();
        for row in result.into_rows_result()?.rows::<ScyllaScanRow>()? {
            let row = row?;
            rows.push(ScanRow {
                emoji_id: row.emoji_id,
                emoji_name: row.emoji_name,
                user_id: row.user_id,
                emoji_animated: row.emoji_animated.unwrap_or(false),
                created_at: row.created_at,
            });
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
        let (channel_id, bucket, message_id) = key;
        self.db
            .execute_unpaged(
                &self.stmt_write_emoji,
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
}

#[derive(Deserialize)]
struct KvStateRow {
    message_id: i64,
    cutoff: i64,
    backfilled: Option<bool>,
    base: Option<Vec<(String, i32)>>,
    removed: Option<Vec<String>>,
    removed_version: Option<i32>,
}

#[derive(Deserialize)]
struct KvCounterRow {
    message_id: i64,
    cutoff: i64,
    emoji_id: i64,
    emoji_name: String,
    delta: i64,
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
struct KvReactionRow {
    emoji_id: i64,
    emoji_name: String,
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
            .message_rows(STATE_TABLE, channel_id, bucket, message_ids)
            .await?
        {
            let row: KvStateRow = kv_decode(row)?;
            states.push(CountState {
                message_id: row.message_id,
                cutoff: kv_millis(row.cutoff)?,
                backfilled: row.backfilled == Some(true),
                base: row.base.unwrap_or_default().into_iter().collect(),
                removed: row.removed.unwrap_or_default().into_iter().collect(),
                removed_version: row.removed_version.unwrap_or(0),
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
            .message_rows(COUNTER_TABLE, channel_id, bucket, &message_ids)
            .await?
        {
            let row: KvCounterRow = kv_decode(row)?;
            if !wanted.contains(&(row.message_id, row.cutoff)) {
                continue;
            }
            rows.push(CounterRow {
                message_id: row.message_id,
                cutoff: kv_millis(row.cutoff)?,
                emoji_id: row.emoji_id,
                emoji_name: row.emoji_name,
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

    async fn viewer_reactions(
        &self,
        channel_id: i64,
        bucket: i32,
        lookups: Vec<(i64, i64, String, i64)>,
    ) -> anyhow::Result<HashSet<(i64, i64, String)>> {
        let mut keys = HashMap::new();
        for (message_id, emoji_id, emoji_name, user_id) in lookups {
            let key = postgres::kv_key(&[
                KeyPart::BigInt(channel_id),
                KeyPart::Number(bucket.into()),
                KeyPart::BigInt(message_id),
                KeyPart::BigInt(emoji_id),
                KeyPart::String(&emoji_name),
                KeyPart::BigInt(user_id),
            ])?;
            keys.insert(key, (message_id, emoji_id, emoji_name));
        }
        let row_keys = keys.keys().cloned().collect::<Vec<_>>();
        Ok(self
            .kv
            .get_rows(REACTION_TABLE, &row_keys)
            .await?
            .into_iter()
            .filter_map(|(key, _)| keys.get(&key).cloned())
            .collect())
    }

    async fn create_state(&self, key: MessageKey, cutoff: DateTime<Utc>) -> anyhow::Result<()> {
        let (channel_id, bucket, message_id) = key;
        let row = json!({
            "channel_id": kv_bigint(channel_id),
            "bucket": bucket,
            "message_id": kv_bigint(message_id),
            "cutoff": kv_date(cutoff),
            "backfilled": false,
            "base": null,
            "removed": null,
            "removed_version": 0,
        });
        self.kv
            .insert_row_if_absent(
                STATE_TABLE,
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
                STATE_TABLE,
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
            .message_rows(REACTION_TABLE, channel_id, bucket, &[message_id])
            .await?
        {
            let row: KvReactionRow = kv_decode(row)?;
            rows.push(ScanRow {
                emoji_id: row.emoji_id,
                emoji_name: row.emoji_name,
                user_id: row.user_id,
                emoji_animated: row.emoji_animated.unwrap_or(false),
                created_at: row.created_at.map(kv_millis).transpose()?,
            });
        }
        rows.sort_by(|left, right| {
            (left.emoji_id, &left.emoji_name, left.user_id).cmp(&(
                right.emoji_id,
                &right.emoji_name,
                right.user_id,
            ))
        });
        Ok(ScanPage { rows, last: true })
    }

    async fn write_emoji(
        &self,
        key: MessageKey,
        (emoji_id, emoji_name): (i64, &str),
        animated: bool,
        first: DateTime<Utc>,
    ) -> anyhow::Result<()> {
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
            .map(|(emoji, count)| json!([emoji, count]))
            .collect::<Vec<_>>();
        self.kv
            .merge_row_if_contains(
                STATE_TABLE,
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
