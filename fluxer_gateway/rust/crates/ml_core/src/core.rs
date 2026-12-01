// SPDX-License-Identifier: AGPL-3.0-or-later

use core::cell::RefCell;
use core::hash::Hash;
use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;

use perm_core::{Delta, Model, PermsError, PermsShared, RoleSetId, View, diff};

use crate::blocked::{BlockedList, ColId};
use crate::budget::{Budget, Meter, Shape, Units, log2};
use crate::classes::{
    ClassCounts, ColumnTable, SetCounts, Vis, build_offline, check_sorted, class_counts,
    offline_insert, offline_remove,
};
use crate::event::{Change, Connection, Event, Snapshot, SyncScope, Timing, Updates};
use crate::flags::{Status, Visible};
use crate::fragments::Fragments;
use crate::fragments::Revs;
use crate::held::Held;
use crate::id_order::IdOrder;
use crate::ids::{ChannelId, ClassId, GuildId, ListKey, SessionKey, Slot, UserId};
use crate::masks::{MaskReply, MaskUpdate, Masks};
use crate::members::{Members, Presence};
use crate::ordered::{self, Edit, Global, Op, Ordered, Reason, Window};
use crate::payloads::PayloadCache;
use crate::pending::{Mark, Pending, TimerAction};
use crate::ranges::{Range, Ranges};
use crate::render::{self, Ctx, EncodedItem, FillError, Job, Step};
use crate::sections::{Label, Sections, hoist_order};
use crate::sessions::{Sessions, Subscription};
use smallvec::SmallVec;

pub const MAX_EVENTS: usize = 64;
const SKIPPED_ABSENT_CAP: u64 = 1_000_000_000;

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct Config {
    pub offline_threshold: u32,
    pub offline_drop: u32,
    pub work_budget_units: u64,
    pub fragment_budget_bytes: u64,
    pub payload_budget_bytes: u64,
    pub seed: u64,
    pub epoch: u64,
    pub counts_wait_flushes: u32,
}

impl Default for Config {
    fn default() -> Config {
        Config {
            offline_threshold: 1000,
            offline_drop: 1500,
            work_budget_units: Budget::DEFAULT_UNITS,
            fragment_budget_bytes: 2 << 20,
            payload_budget_bytes: 1 << 20,
            seed: 0x6d6c_5f63_6f72_6501,
            epoch: 0,
            counts_wait_flushes: 0,
        }
    }
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub enum CoreError {
    NeedsDirty,
    BadInput(String),
    Perms(PermsError),
}

impl From<PermsError> for CoreError {
    fn from(e: PermsError) -> CoreError {
        match e {
            PermsError::NeedsDirty => CoreError::NeedsDirty,
            other => CoreError::Perms(other),
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Mode {
    Normal,
    Dirty,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct Group {
    pub label: Label,
    pub count: u32,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Row {
    Group(Group),
    Member(UserId),
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct SyncOp {
    pub range: Range,
    pub rows: Vec<Row>,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct SyncBody {
    pub channel: ChannelId,
    pub member_count: u32,
    pub online_count: u32,
    pub groups: Vec<Group>,
    pub ops: Vec<SyncOp>,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub enum Target<P> {
    Sessions(Vec<P>),
    Session(P),
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Dispatch<P> {
    pub target: Target<P>,
    pub body: SyncBody,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub enum Frame {
    Full {
        version: u64,
        reason: Reason,
    },
    Ops {
        base: u64,
        version: u64,
        ops: Vec<Op>,
        steps: Vec<u32>,
    },
    Scroll {
        base: u64,
        version: u64,
        sync: Vec<SyncOp>,
    },
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct OrderedDispatch<P> {
    pub target: Target<P>,
    pub body: SyncBody,
    pub frame: Frame,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Effects<P> {
    pub dispatches: Vec<Dispatch<P>>,
    pub ordered: Vec<(usize, OrderedDispatch<P>)>,
    pub timer: TimerAction,
    pub skipped_absent: u64,
    pub spent: Units,
    pub estimate: Units,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, Default)]
pub struct Stats {
    pub bytes: u64,
    pub members: u64,
    pub online: u64,
    pub classes: u64,
    pub columns: u64,
    pub fragment_bytes: u64,
    pub skipped_absent: u64,
    pub gate_drops: u64,
    pub rebuilds: u64,
    pub prefix_ties: u64,
    pub offline_rebuilds: u64,
    pub rehoists: u64,
    pub bulk_rehoists: u64,
    pub dirty_calls: u64,
    pub compactions: u64,
    pub resyncs: u64,
    pub ordered_groups: u64,
    pub ordered_bytes: u64,
    pub ordered_fallbacks: u64,
    pub ordered_evictions: u64,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, Default)]
pub struct Accounting {
    pub core: u64,
    pub fragments: u64,
    pub payloads: u64,
}

fn needs_resync(last: &Model, model: &Model) -> bool {
    last.rolesets().generation() != model.rolesets().generation()
        || last.channels().generation() != model.channels().generation()
}

#[derive(Debug)]
pub struct Core<P> {
    guild: GuildId,
    config: Config,
    perms: Arc<PermsShared>,
    last: Arc<Model>,
    members: Members,
    sets: SetCounts,
    sections: Sections,
    id_order: IdOrder,
    columns: ColumnTable,
    sessions: Sessions<P>,
    pending: Pending,
    updates: Updates,
    stats: Stats,
    fragments: Fragments,
    payloads: PayloadCache,
    masks: Masks,
    job: Option<Job<P>>,
    render_spent: Units,
    share: bool,
    held: Held<P>,
    updates_at_begin: Updates,
    kept: BTreeMap<(ClassId, Ranges), Kept>,
    kept_bytes: usize,
    receivers: BTreeMap<ListKey, Receivers<P>>,
    spreads: RefCell<BTreeMap<ListKey, (usize, Vec<Ranges>)>>,
    waiting: BTreeMap<ListKey, u32>,
    ordered: Ordered<P>,
    ordered_waiting: BTreeMap<ClassId, u32>,
    probe: Option<Probes>,
}

type Probes = (UserId, bool, Vec<(ClassId, Probe)>);

#[derive(Clone, Debug)]
struct Probe {
    counts: ClassCounts,
    layout: SmallVec<[(Label, u32); 8]>,
    hidden: bool,
    at: Option<(usize, u32)>,
    revs: Option<Revs>,
    broken: bool,
}

fn header_at(present: &[bool], members: &[u32], section: usize) -> u32 {
    present
        .iter()
        .zip(members)
        .take(section)
        .filter(|(shown, _)| **shown)
        .fold(0u32, |at, (_, count)| {
            at.saturating_add(count.saturating_add(1))
        })
}

fn window_of(body: &SyncBody) -> Window {
    body.ops
        .iter()
        .flat_map(|op| {
            op.rows.iter().enumerate().map(move |(k, row)| {
                (
                    op.range
                        .start()
                        .saturating_add(u32::try_from(k).unwrap_or(u32::MAX)),
                    *row,
                )
            })
        })
        .collect()
}

const ORDERED_SMALL_BYTES: usize = 2 << 20;

#[derive(Debug)]
struct Kept {
    body: SyncBody,
    users: Vec<UserId>,
    stamp: Option<Arc<[u64]>>,
    hidden: bool,
    bytes: usize,
}

impl Kept {
    fn new(body: SyncBody, hidden: bool) -> Kept {
        let mut users: Vec<UserId> = body
            .ops
            .iter()
            .flat_map(|op| op.rows.iter())
            .filter_map(|row| match row {
                Row::Member(user) => Some(*user),
                Row::Group(_) => None,
            })
            .collect();
        users.sort_unstable();
        users.dedup();
        let rows = body
            .ops
            .iter()
            .map(|op| op.rows.len())
            .fold(0usize, usize::saturating_add);
        let bytes = [
            core::mem::size_of::<(ClassId, Ranges, Kept)>(),
            body.groups
                .len()
                .saturating_mul(core::mem::size_of::<Group>()),
            body.ops
                .len()
                .saturating_mul(core::mem::size_of::<SyncOp>()),
            rows.saturating_mul(core::mem::size_of::<Row>()),
            users.len().saturating_mul(core::mem::size_of::<UserId>()),
        ]
        .into_iter()
        .fold(0usize, usize::saturating_add);
        Kept {
            body,
            users,
            stamp: None,
            hidden,
            bytes,
        }
    }
}

#[derive(Debug)]
struct ListReceivers<P> {
    legacy: Vec<(Ranges, Vec<P>)>,
    ordered: Vec<(Ranges, Vec<P>)>,
}

type Receivers<P> = Arc<ListReceivers<P>>;

const KEPT_LIMIT: usize = 256;

const KEPT_BYTES: usize = 4 << 20;

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum PageQuery {
    Offset { offset: u32, limit: u32 },
    After { after: Option<UserId>, limit: u32 },
}

fn budget_bytes(bytes: u64) -> usize {
    usize::try_from(bytes).unwrap_or(usize::MAX)
}

struct Wanted<'a, P> {
    session: &'a SessionKey,
    pid: P,
    user: UserId,
    channel: ChannelId,
    ranges: &'a Ranges,
    sync: &'a Ranges,
}

struct Batch<P> {
    dispatches: Vec<Dispatch<P>>,
    ordered: Vec<(usize, OrderedDispatch<P>)>,
    shared: Shared<P>,
}

impl<P> Batch<P> {
    fn push_ordered(&mut self, target: Target<P>, body: SyncBody, frame: Frame) {
        let at = self.dispatches.len();
        self.ordered.push((
            at,
            OrderedDispatch {
                target,
                body,
                frame,
            },
        ));
    }
}

type Fulls<P> = Vec<(ChannelId, Ranges, u64, Vec<P>)>;

struct Shared<P> {
    groups: Vec<(ChannelId, Ranges, Vec<P>)>,
    fulls: Fulls<P>,
    sessions: BTreeSet<SessionKey>,
    ordered: BTreeSet<SessionKey>,
    reconcile: bool,
}

impl<P> Default for Shared<P> {
    fn default() -> Shared<P> {
        Shared {
            groups: Vec::new(),
            fulls: Vec::new(),
            sessions: BTreeSet::new(),
            ordered: BTreeSet::new(),
            reconcile: false,
        }
    }
}

fn recipient_bits() -> Visible {
    Visible::VIEW | Visible::VIEW_MEMBERS
}

fn bad(msg: &str) -> CoreError {
    CoreError::BadInput(msg.to_string())
}

impl<P: Copy + Ord + Hash + core::fmt::Debug> Core<P> {
    pub fn new(
        guild: GuildId,
        config: Config,
        perms: Arc<PermsShared>,
    ) -> Result<Core<P>, CoreError> {
        let last = perms.model()?;
        let mut sections = Sections::new();
        sections.reset_order(&last, &hoist_order(&last));
        Ok(Core {
            guild,
            config,
            perms,
            last,
            members: Members::new(config.seed),
            sets: SetCounts::new(),
            sections,
            id_order: IdOrder::new(),
            columns: ColumnTable::new(),
            sessions: Sessions::new(),
            pending: Pending::new(),
            updates: Updates::UpdatesOn,
            stats: Stats::default(),
            fragments: Fragments::new(budget_bytes(config.fragment_budget_bytes), config.seed),
            payloads: PayloadCache::new(budget_bytes(config.payload_budget_bytes), config.seed),
            masks: Masks::new(),
            job: None,
            render_spent: Units::ZERO,
            share: false,
            held: Held::new(config.seed),
            updates_at_begin: Updates::UpdatesOn,
            kept: BTreeMap::new(),
            kept_bytes: 0,
            receivers: BTreeMap::new(),
            spreads: RefCell::new(BTreeMap::new()),
            waiting: BTreeMap::new(),
            ordered: Ordered::new(
                config.epoch,
                budget_bytes(config.payload_budget_bytes).max(ORDERED_SMALL_BYTES),
            ),
            ordered_waiting: BTreeMap::new(),
            probe: None,
        })
    }

    pub fn guild(&self) -> GuildId {
        self.guild
    }

    pub fn config(&self) -> Config {
        self.config
    }

    fn budget(&self) -> Budget {
        Budget::new(Units::new(self.config.work_budget_units))
    }

    fn shape(&self, model: &Model, margin: usize) -> Shape {
        let overrides = self
            .columns
            .iter()
            .filter_map(|(_, c)| model.class(c.class()))
            .map(|c| c.overrides().len() as u64)
            .max()
            .unwrap_or(0);
        let reach = self
            .config
            .offline_threshold
            .saturating_add(u32::try_from(margin).unwrap_or(u32::MAX));
        let needs_build = self
            .columns
            .iter()
            .any(|(_, c)| c.offline().is_none() && c.offline_count() <= reach);
        let max_offline_build = if needs_build {
            u64::from(self.members.len())
                .saturating_mul(2)
                .saturating_add(u64::from(reach).saturating_mul(16))
                .saturating_add(64)
        } else {
            0
        };
        Shape {
            members: u64::from(self.members.len()),
            online: u64::from(self.members.online()),
            role_sets: self.sets.live_sets(),
            overrides,
            columns: self.columns.len() as u64,
            sections: self.sections.len() as u64,
            lists: self.sessions.lists().count() as u64,
            max_offline_build,
        }
    }

    fn view_for(perms: &PermsShared, mode: Mode) -> Result<View<'_>, CoreError> {
        let view = match mode {
            Mode::Normal => perms.try_view(),
            Mode::Dirty => perms.view(),
        };
        Ok(view?)
    }

    pub fn load_estimate(members: usize) -> Units {
        Shape {
            members: members as u64,
            ..Shape::default()
        }
        .load()
    }

    pub fn load(&mut self, snapshot: &Snapshot, mode: Mode) -> Result<(), CoreError> {
        self.idle()?;
        let estimate = Self::load_estimate(snapshot.members.len());
        if mode == Mode::Normal && !self.budget().fits(estimate) {
            return Err(CoreError::NeedsDirty);
        }
        let perms = Arc::clone(&self.perms);
        let view = Self::view_for(&perms, mode)?;
        let model = Arc::clone(view.model());
        let mut latest: Vec<(UserId, &[u8], RoleSetId)> =
            Vec::with_capacity(snapshot.members.len());
        for (user, name) in &snapshot.members {
            let Some(set) = view.roleset(*user) else {
                return Err(bad("member missing from the permission index"));
            };
            latest.push((*user, name, set));
        }
        keep_last_by_key(&mut latest, |(user, _, _)| *user);
        let name_bytes = latest
            .iter()
            .map(|(_, n, _)| n.len())
            .fold(0usize, usize::saturating_add);
        let mut members = Members::with_capacity(self.config.seed, latest.len(), name_bytes);
        let mut connected: Vec<UserId> = snapshot.connected.clone();
        connected.sort_unstable();
        connected.dedup();
        let mut statuses: Vec<(UserId, Status)> = snapshot.statuses.clone();
        keep_last_by_key(&mut statuses, |(user, _)| *user);
        let status_of = |user: &UserId| {
            statuses
                .binary_search_by_key(user, |(u, _)| *u)
                .ok()
                .and_then(|at| statuses.get(at))
                .map(|(_, status)| *status)
        };
        for user in connected
            .iter()
            .chain(statuses.iter().map(|(user, _)| user))
        {
            members.set_outsider(
                *user,
                Presence {
                    status: status_of(user).unwrap_or_default(),
                    connected: connected.binary_search(user).is_ok(),
                },
            );
        }
        let mut sets = SetCounts::new();
        let mut ids = Vec::with_capacity(latest.len());
        for (user, name, set) in &latest {
            let slot = members
                .insert(*user, name, *set)
                .map_err(|_| bad("name arena full"))?;
            sets.add(*set, members.is_online(slot));
            ids.push(user.get());
        }
        let mut sections = Sections::new();
        sections.reset_order(&model, &hoist_order(&model));
        let mut per_section: Vec<Vec<(u64, Slot)>> = vec![Vec::new(); sections.len()];
        for slot in members.slots() {
            if members.is_online(slot) {
                let at = sections.section_of_set(&model, members.roleset(slot));
                if let Some(bucket) = per_section.get_mut(at) {
                    bucket.push(members.prefixed(slot));
                }
            }
        }
        let mut meter = Meter::new();
        let table = ColumnTable::new();
        for (at, mut bucket) in per_section.into_iter().enumerate() {
            members.sort_prefixed(&mut bucket);
            let vis = Vis {
                model: &model,
                members: &members,
                table: &table,
            };
            let built = BlockedList::from_prefixed(&bucket, &vis, &mut meter);
            if let Some(list) = sections.lists_mut().get_mut(at) {
                *list = built;
            }
        }
        self.members = members;
        self.sets = sets;
        self.sections = sections;
        self.forget_lists();
        self.id_order = IdOrder::from_sorted(&ids);
        self.columns = table;
        self.sessions = Sessions::new();
        self.pending = Pending::new();
        self.fragments = Fragments::new(
            budget_bytes(self.config.fragment_budget_bytes),
            self.config.seed,
        );
        self.payloads = PayloadCache::new(
            budget_bytes(self.config.payload_budget_bytes),
            self.config.seed,
        );
        self.held.clear();
        self.masks.reset();
        self.ordered.clear();
        self.ordered_waiting.clear();
        self.probe = None;
        self.updates = if snapshot.updates_off {
            Updates::UpdatesOff
        } else {
            Updates::UpdatesOn
        };
        self.last = model;
        Ok(())
    }

    fn validate(&self, view: &View<'_>, events: &[Event<P>]) -> Result<(), CoreError> {
        if events.len() > MAX_EVENTS {
            return Err(bad("more than 64 events"));
        }
        for event in events {
            if let Event::MemberUpsert { user, .. } = event
                && view.roleset(*user).is_none()
            {
                return Err(bad(
                    "member upsert for a user missing from the permission index",
                ));
            }
        }
        Ok(())
    }

    fn sync_cost(&self, shape: Shape, list: Option<ListKey>) -> Units {
        match list {
            Some(l) => self.list_sync_cost(shape, l),
            None => self.sessions.lists().fold(Units::ZERO, |total, l| {
                total.plus(self.list_sync_cost(shape, l))
            }),
        }
    }

    fn list_sync_cost(&self, shape: Shape, list: ListKey) -> Units {
        let fold = |count: usize, groups: &mut dyn Iterator<Item = &Ranges>| {
            groups.fold(
                Units::new((count as u64).saturating_mul(32).saturating_add(16)),
                |total, ranges| total.plus(shape.render(ranges)),
            )
        };
        if let Some(spread) = self.spreads.borrow().get(&list) {
            return fold(spread.0, &mut spread.1.iter());
        }
        let mut groups: Vec<&Ranges> = self
            .sessions
            .subscribers(list)
            .map(|(_, s)| s.ranges())
            .collect();
        let count = groups.len();
        groups.sort_unstable();
        groups.dedup();
        let total = fold(count, &mut groups.iter().copied());
        self.spreads
            .borrow_mut()
            .insert(list, (count, groups.into_iter().cloned().collect()));
        total
    }

    fn marked_cost(&self, shape: Shape) -> (Units, Units) {
        if !self.pending.is_armed() {
            return (Units::ZERO, Units::ZERO);
        }
        self.pending
            .marks()
            .fold((Units::ZERO, Units::ZERO), |(sync, any), (list, mark)| {
                let cost = self.sync_cost(shape, Some(list));
                let sync = if mark == Mark::Sync {
                    sync.plus(cost)
                } else {
                    sync
                };
                (sync, any.plus(cost))
            })
    }

    fn estimate(&self, model: &Arc<Model>, events: &[Event<P>]) -> Units {
        let shape = self.shape(model, events.len());
        let mut total = Units::new(64)
            .plus(Units::new(self.members.compaction_cost().unwrap_or(0)))
            .plus(Units::new(self.columns.len() as u64));
        if !Arc::ptr_eq(&self.last, model) {
            if needs_resync(&self.last, model) {
                total = total.plus(Shape::load(shape));
            }
            let columns = (self.sessions.lists().count() as u64).max(self.columns.len() as u64);
            let reach =
                u64::from(self.config.offline_threshold).saturating_add(events.len() as u64);
            total = total
                .plus(shape.column_fill().times(columns.saturating_add(1)))
                .plus(
                    shape
                        .offline_build(reach)
                        .times(self.offline_builds(model, reach)),
                )
                .plus(shape.rehoist())
                .plus(Units::new((self.sessions.len() as u64).saturating_mul(8)));
        }
        let (ordered_event, ordered_flush) = self.ordered_cost(shape);
        let all = self.sync_cost(shape, None).plus(ordered_flush);
        let (mut drain, marked) = self.marked_cost(shape);
        let remarked = all.plus(marked);
        for event in events {
            let cost = match event {
                Event::MemberUpsert { .. } | Event::MemberRemove(_) => shape
                    .point_write()
                    .times(2)
                    .plus(ordered_event)
                    .plus(all)
                    .plus(Units::new(64))
                    .plus(std::mem::take(&mut drain)),
                Event::Presence { timing, change, .. } => {
                    let syncs = match timing {
                        Timing::Immediate => all.plus(std::mem::take(&mut drain)),
                        Timing::Deferred => Units::new(shape.lists.saturating_mul(32)),
                    };
                    if *timing == Timing::Deferred || *change == Change::Unchanged {
                        drain = remarked;
                    }
                    shape.point_write().times(2).plus(syncs).plus(ordered_event)
                }
                Event::PresenceCleared(_) => shape.point_write().times(2).plus(ordered_event),
                Event::Connection(..) => {
                    drain = remarked;
                    shape
                        .point_write()
                        .times(2)
                        .plus(ordered_event)
                        .plus(Units::new(shape.lists.saturating_mul(32)))
                }
                Event::Permissions(scope) => match scope {
                    SyncScope::AllLists => all,
                    SyncScope::Channel(c) => {
                        self.sync_cost(shape, Some(ListKey::new(*c))).plus(all)
                    }
                    SyncScope::NoLists => Units::new(8),
                },
                Event::Subscribe {
                    channel,
                    sync,
                    ranges,
                    ordered,
                    ..
                } => {
                    let joined = match ordered {
                        true => shape
                            .render(ranges)
                            .times(3)
                            .plus(ordered_flush)
                            .plus(Units::new((self.sessions.len() as u64).saturating_mul(8))),
                        false => Units::ZERO,
                    };
                    let fill = match model.class_of_id(*channel) {
                        Some(class) if self.columns.of_class(class).is_none() => {
                            let reach = u64::from(self.config.offline_threshold)
                                .saturating_add(events.len() as u64);
                            let offline = self.counts_of(model, class, &mut Meter::new()).offline();
                            let build = if u64::from(offline) <= reach {
                                shape.offline_build(reach)
                            } else {
                                Units::ZERO
                            };
                            shape.column_fill().plus(build)
                        }
                        _ => Units::ZERO,
                    };
                    fill.plus(shape.render(sync))
                        .plus(joined)
                        .plus(Units::new(64))
                }
                Event::Unsubscribe { .. } | Event::DropSession(_) => Units::new(64),
                Event::Rebound(_) => Units::new(8),
                Event::ViewGained { session, .. } => {
                    let ranges = self
                        .sessions
                        .get(session)
                        .map(|s| s.ranges().clone())
                        .unwrap_or_default();
                    shape
                        .render(&ranges)
                        .times(3)
                        .plus(ordered_flush)
                        .plus(Units::new(32))
                }
                Event::Flush => all,
                Event::Updates(_) | Event::ShareSyncs(_) => Units::new(4),
            };
            total = total.plus(cost);
        }
        total
    }

    fn ordered_cost(&self, shape: Shape) -> (Units, Units) {
        if self.ordered.is_empty() {
            return (Units::ZERO, Units::ZERO);
        }
        let classes = self.ordered.classes().len() as u64;
        let walk = shape
            .online
            .div_ceil(64)
            .saturating_add(shape.sections.saturating_mul(4))
            .saturating_add(shape.counts().get())
            .saturating_add(16);
        let probe = shape
            .counts()
            .get()
            .saturating_add(shape.online / 2048)
            .saturating_add(log2(shape.members.max(1)).saturating_mul(4))
            .saturating_add(64);
        let (event, flush) = self.ordered.ranges().fold((0u64, 0u64), |acc, ranges| {
            let rows = ranges.rows();
            let fills = (ranges.len() as u64).saturating_add(1).saturating_mul(walk);
            (
                acc.0
                    .saturating_add(rows.saturating_mul(4))
                    .saturating_add(fills)
                    .saturating_add(32),
                acc.1
                    .saturating_add(rows.saturating_mul(12))
                    .saturating_add(64),
            )
        });
        (
            Units::new(event.saturating_add(classes.saturating_mul(probe).saturating_mul(2))),
            Units::new(flush),
        )
    }

    pub fn apply(
        &mut self,
        events: &[Event<P>],
        delta: Option<&Delta>,
        mode: Mode,
    ) -> Result<Effects<P>, CoreError> {
        let perms = Arc::clone(&self.perms);
        let view = Self::view_for(&perms, mode)?;
        let model = Arc::clone(view.model());
        self.idle()?;
        self.validate(&view, events)?;
        let estimate = self.estimate(&model, events);
        if mode == Mode::Normal && !self.budget().fits(estimate) {
            return Err(CoreError::NeedsDirty);
        }
        if mode == Mode::Dirty {
            self.stats.dirty_calls = self.stats.dirty_calls.saturating_add(1);
        }
        let mut meter = Meter::new();
        let mut batch = Batch {
            dispatches: Vec::new(),
            ordered: Vec::new(),
            shared: Shared::default(),
        };
        self.pending.begin();
        self.updates_at_begin = self.updates;
        if self.members.compaction_cost().is_some() {
            self.forget_lists();
            self.members.compact(&mut meter);
            self.stats.compactions = self.stats.compactions.saturating_add(1);
        }
        if !Arc::ptr_eq(&self.last, &model) {
            self.observe(&view, &model, delta, &mut meter);
        }
        for event in events {
            if !matches!(event, Event::Subscribe { .. }) {
                self.close_shared(&model, &mut batch, &mut meter);
            }
            self.event(&view, &model, event, &mut batch, &mut meter);
        }
        self.close_shared(&model, &mut batch, &mut meter);
        self.trim_offline(&mut meter);
        if !self.pending.is_armed()
            && let Some(list) = self.waiting.keys().next().copied()
        {
            self.pending.mark(list, Mark::Synced);
        }
        self.ordered_settle(&model);
        Ok(Effects {
            dispatches: batch.dispatches,
            ordered: batch.ordered,
            timer: self.pending.finish(),
            skipped_absent: self.stats.skipped_absent,
            spent: meter.spent(),
            estimate,
        })
    }

    fn observe(
        &mut self,
        view: &View<'_>,
        model: &Arc<Model>,
        given: Option<&Delta>,
        meter: &mut Meter,
    ) {
        self.forget_lists();
        if needs_resync(&self.last, model) {
            self.ordered.reset(None, Reason::Barrier);
            self.ordered_rescan(model, None);
            self.resync(view, model, meter);
            return;
        }
        let computed;
        let delta = match given {
            Some(d) if d.from == self.last.epoch() && d.to == model.epoch() => d,
            _ => {
                computed = diff(&self.last, model);
                &computed
            }
        };
        if delta.remap.is_some() || delta.channel_remap.is_some() || delta.resync {
            self.ordered.reset(None, Reason::Barrier);
            self.ordered_rescan(model, None);
            self.resync(view, model, meter);
            return;
        }
        self.last = Arc::clone(model);
        let changed: BTreeSet<ClassId> = delta
            .classes
            .iter()
            .map(|c| c.class)
            .chain(delta.created.iter().copied())
            .collect();
        let stale: Vec<ColId> = self
            .columns
            .iter()
            .filter(|(_, c)| changed.contains(&c.class()) || delta.freed.contains(&c.class()))
            .map(|(id, _)| id)
            .collect();
        if !stale.is_empty() {
            self.ordered_rescan(model, None);
        }
        for col in stale {
            if let Some(class) = self.columns.class_of(col) {
                self.ordered.reset(Some(class), Reason::Barrier);
            }
            self.drop_column(col);
        }
        self.reconcile_columns(model, meter);
        let hoisted = hoist_order(model);
        if hoisted != self.sections.hoisted() {
            self.ordered.reset(None, Reason::Barrier);
            self.ordered_rescan(model, None);
            let vis = Vis {
                model,
                members: &self.members,
                table: &self.columns,
            };
            let moved = self
                .sections
                .rehoist(model, &hoisted, &self.members, &vis, meter);
            self.stats.rehoists = self.stats.rehoists.saturating_add(1);
            if moved >= crate::sections::SINGLE_MOVE_LIMIT {
                self.stats.bulk_rehoists = self.stats.bulk_rehoists.saturating_add(1);
            }
        } else {
            self.sections.set_labels(model);
        }
    }

    fn resync(&mut self, view: &View<'_>, model: &Arc<Model>, meter: &mut Meter) {
        self.last = Arc::clone(model);
        let live: Vec<Slot> = self.members.slots().collect();
        let mut sets = SetCounts::new();
        for slot in &live {
            meter.charge(4);
            let user = self.members.user(*slot);
            let set = view.roleset(user).unwrap_or(RoleSetId::EVERYONE);
            self.members.set_roleset(*slot, set);
            sets.add(set, self.members.is_online(*slot));
        }
        self.sets = sets;
        self.columns = ColumnTable::new();
        let mut sections = Sections::new();
        sections.reset_order(model, &hoist_order(model));
        let mut per_section: Vec<Vec<(u64, Slot)>> = vec![Vec::new(); sections.len()];
        for slot in live {
            if self.members.is_online(slot) {
                let at = sections.section_of_set(model, self.members.roleset(slot));
                if let Some(bucket) = per_section.get_mut(at) {
                    bucket.push(self.members.prefixed(slot));
                }
            }
        }
        for (at, mut bucket) in per_section.into_iter().enumerate() {
            meter.charge((bucket.len() as u64).saturating_mul(4));
            self.members.sort_prefixed(&mut bucket);
            let vis = Vis {
                model,
                members: &self.members,
                table: &self.columns,
            };
            let built = BlockedList::from_prefixed(&bucket, &vis, meter);
            if let Some(list) = sections.lists_mut().get_mut(at) {
                *list = built;
            }
        }
        self.sections = sections;
        self.stats.resyncs = self.stats.resyncs.saturating_add(1);
        self.reconcile_columns(model, meter);
    }

    fn drop_column(&mut self, col: ColId) {
        for list in self.sections.lists_mut() {
            list.drop_column(col);
        }
        self.columns.remove(col);
    }

    fn reconcile_columns(&mut self, model: &Model, meter: &mut Meter) {
        let mut readers: BTreeMap<ClassId, u32> = BTreeMap::new();
        for (channel, count) in self.sessions.readers() {
            meter.charge(2);
            if let Some(class) = model.class_of_id(channel) {
                let entry = readers.entry(class).or_insert(0);
                *entry = entry.saturating_add(u32::try_from(count).unwrap_or(u32::MAX));
            }
        }
        let unused: Vec<ColId> = self
            .columns
            .iter()
            .filter(|(_, c)| !readers.contains_key(&c.class()))
            .map(|(id, _)| id)
            .collect();
        for col in unused {
            self.drop_column(col);
        }
        for (class, count) in readers {
            let col = self.ensure_column(model, class, meter);
            self.columns.set_readers(col, count);
        }
    }

    fn ensure_column(&mut self, model: &Model, class: ClassId, meter: &mut Meter) -> ColId {
        if let Some(col) = self.columns.of_class(class) {
            return col;
        }
        let col = self.columns.create(class);
        let Core {
            members,
            sections,
            columns,
            ..
        } = self;
        let vis = Vis {
            model,
            members,
            table: columns,
        };
        for list in sections.lists_mut() {
            list.fill_column(col, &vis, meter);
        }
        let counts = class_counts(
            model,
            class,
            &self.sets,
            &self.members,
            &self.sections,
            meter,
        );
        self.columns.set_offline_count(col, counts.offline());
        if counts.offline() <= self.config.offline_threshold {
            let vis = Vis {
                model,
                members: &self.members,
                table: &self.columns,
            };
            let built = build_offline(&vis, class, meter);
            self.columns.set_offline(col, Some(built));
            self.stats.offline_rebuilds = self.stats.offline_rebuilds.saturating_add(1);
        }
        col
    }

    fn trim_offline(&mut self, meter: &mut Meter) {
        let limit = usize::try_from(self.config.offline_drop).unwrap_or(usize::MAX);
        let drop: Vec<ColId> = self
            .columns
            .iter()
            .filter(|(_, c)| {
                meter.charge(1);
                c.offline().is_some_and(|v| v.len() > limit)
            })
            .map(|(id, _)| id)
            .collect();
        for col in drop {
            self.columns.set_offline(col, None);
        }
    }

    fn forget_lists(&mut self) {
        self.forget_kept();
        self.receivers.clear();
        self.spreads.get_mut().clear();
    }

    fn forget_kept(&mut self) {
        self.kept.clear();
        self.kept_bytes = 0;
    }

    fn touched(&mut self, slot: Slot) {
        if self.kept.is_empty() {
            return;
        }
        let user = self.members.user(slot);
        let before = self.kept.len();
        self.kept
            .retain(|_, kept| kept.users.binary_search(&user).is_err());
        if self.kept.len() != before {
            self.kept_bytes = self
                .kept
                .values()
                .map(|kept| kept.bytes)
                .fold(0usize, usize::saturating_add);
        }
    }

    fn list_cache_bytes(&self) -> usize {
        let receivers = self
            .receivers
            .values()
            .flat_map(|groups| groups.legacy.iter().chain(groups.ordered.iter()))
            .map(|(_, pids)| {
                pids.len()
                    .saturating_mul(core::mem::size_of::<P>())
                    .saturating_add(core::mem::size_of::<(Ranges, Vec<P>)>())
            })
            .fold(0usize, usize::saturating_add);
        self.kept_bytes.saturating_add(receivers)
    }

    fn resubscribed(&mut self, channel: ChannelId) {
        let list = ListKey::new(channel);
        self.receivers.remove(&list);
        self.spreads.get_mut().remove(&list);
    }

    fn attach(&mut self, model: &Model, slot: Slot, meter: &mut Meter) {
        self.forget_lists();
        let set = self.members.roleset(slot);
        let online = self.members.is_online(slot);
        self.sets.add(set, online);
        if online {
            self.insert_online(model, slot, meter);
        } else {
            self.insert_offline(model, slot, meter);
        }
    }

    fn detach(&mut self, model: &Model, slot: Slot, meter: &mut Meter) {
        self.forget_lists();
        let set = self.members.roleset(slot);
        let online = self.members.is_online(slot);
        self.sets.sub(set, online);
        if online {
            self.remove_online(model, slot, meter);
        } else {
            self.remove_offline(model, slot, meter);
        }
    }

    fn insert_online(&mut self, model: &Model, slot: Slot, meter: &mut Meter) {
        let at = self
            .sections
            .section_of_set(model, self.members.roleset(slot));
        let Core {
            members,
            sections,
            columns,
            ..
        } = self;
        let vis = Vis {
            model,
            members,
            table: columns,
        };
        if let Some(list) = sections.lists_mut().get_mut(at) {
            list.insert(slot, members, &vis, meter);
        }
    }

    fn remove_online(&mut self, model: &Model, slot: Slot, meter: &mut Meter) {
        let at = self.sections.known_section(self.members.roleset(slot));
        let Core {
            members,
            sections,
            columns,
            ..
        } = self;
        let vis = Vis {
            model,
            members,
            table: columns,
        };
        if let Some(list) = sections.lists_mut().get_mut(at) {
            list.remove(slot, members, &vis, meter);
        }
    }

    fn insert_offline(&mut self, model: &Model, slot: Slot, meter: &mut Meter) {
        let live: Vec<(ColId, ClassId)> =
            self.columns.iter().map(|(id, c)| (id, c.class())).collect();
        for (col, class) in live {
            meter.charge(2);
            let sees = model
                .visible(class, self.members.roleset(slot), self.members.user(slot))
                .contains(Visible::VIEW);
            if !sees {
                continue;
            }
            self.columns.add_offline(col);
            if let Some(vec) = self.columns.offline_mut(col) {
                offline_insert(vec, slot, &self.members, meter);
            }
        }
    }

    fn remove_offline(&mut self, model: &Model, slot: Slot, meter: &mut Meter) {
        let live: Vec<(ColId, ClassId)> =
            self.columns.iter().map(|(id, c)| (id, c.class())).collect();
        for (col, class) in live {
            meter.charge(2);
            let sees = model
                .visible(class, self.members.roleset(slot), self.members.user(slot))
                .contains(Visible::VIEW);
            if !sees {
                continue;
            }
            self.columns.sub_offline(col);
            if let Some(vec) = self.columns.offline_mut(col) {
                offline_remove(vec, slot, &self.members, meter);
            }
        }
    }

    fn set_presence(&mut self, model: &Model, slot: Slot, presence: Presence, meter: &mut Meter) {
        let was = self.members.is_online(slot);
        let now = presence.status.shown_online(presence.connected);
        if was == now {
            self.members.set_presence(slot, presence);
            self.touched(slot);
            return;
        }
        self.forget_kept();
        let set = self.members.roleset(slot);
        if was {
            self.remove_online(model, slot, meter);
        } else {
            self.remove_offline(model, slot, meter);
        }
        self.members.set_presence(slot, presence);
        self.sets.set_online(set, now);
        if now {
            self.insert_online(model, slot, meter);
        } else {
            self.insert_offline(model, slot, meter);
        }
    }

    fn is_row(&self, model: &Model, list: ListKey, user: UserId) -> bool {
        let Some(slot) = self.members.find(user) else {
            return false;
        };
        let Some(class) = model.class_of_id(list.channel()) else {
            return false;
        };
        model
            .visible(class, self.members.roleset(slot), user)
            .contains(Visible::VIEW)
    }

    fn note_skipped(&mut self) {
        if self.stats.skipped_absent < SKIPPED_ABSENT_CAP {
            self.stats.skipped_absent = self.stats.skipped_absent.saturating_add(1);
        }
    }

    fn event(
        &mut self,
        view: &View<'_>,
        model: &Arc<Model>,
        event: &Event<P>,
        batch: &mut Batch<P>,
        meter: &mut Meter,
    ) {
        match event {
            Event::Presence { user, change, .. } => {
                self.ordered_before(model, *user, *change == Change::Unchanged, meter)
            }
            Event::MemberUpsert { user, .. }
            | Event::MemberRemove(user)
            | Event::PresenceCleared(user)
            | Event::Connection(user, _) => self.ordered_before(model, *user, false, meter),
            _ => {}
        }
        self.event_inner(view, model, event, batch, meter);
        self.ordered_after(model, meter);
    }

    fn event_inner(
        &mut self,
        view: &View<'_>,
        model: &Arc<Model>,
        event: &Event<P>,
        batch: &mut Batch<P>,
        meter: &mut Meter,
    ) {
        match event {
            Event::MemberUpsert {
                user,
                display_name,
                change,
            } => self.member_upsert(view, model, *user, display_name, *change, batch, meter),
            Event::MemberRemove(user) => self.member_remove(model, *user, batch, meter),
            Event::Presence {
                user,
                status,
                change,
                timing,
            } => self.presence(model, *user, *status, *change, *timing, batch, meter),
            Event::PresenceCleared(user) => {
                let current = self.presence_of(*user);
                self.write_presence(
                    model,
                    *user,
                    Presence {
                        status: Status::Offline,
                        connected: current.connected,
                    },
                    meter,
                );
                self.ordered_after(model, meter);
            }
            Event::Connection(user, connection) => {
                self.connection(model, *user, *connection, meter)
            }
            Event::Permissions(scope) => {
                match scope {
                    SyncScope::AllLists => {
                        self.ordered.reset(None, Reason::Barrier);
                        self.ordered_rescan(model, None);
                    }
                    SyncScope::Channel(channel) => {
                        if let Some(class) = model.class_of_id(*channel) {
                            self.ordered.reset(Some(class), Reason::Barrier);
                        }
                        self.ordered_rescan(model, Some(*channel));
                    }
                    SyncScope::NoLists => {}
                }
                if self.updates == Updates::UpdatesOff {
                    return;
                }
                match scope {
                    SyncScope::AllLists => self.sync_all(model, batch, meter),
                    SyncScope::Channel(channel) => {
                        let list = ListKey::new(*channel);
                        if self.sessions.has_legacy(list) {
                            self.immediate(model, list, batch, meter);
                        }
                    }
                    SyncScope::NoLists => {}
                }
                if *scope != SyncScope::NoLists {
                    self.ordered_now(model, batch, meter);
                }
            }
            Event::Subscribe {
                session,
                pid,
                user,
                channel,
                ranges,
                sync,
                ordered,
            } => self.subscribe(
                model, session, *pid, *user, *channel, ranges, sync, *ordered, batch, meter,
            ),
            Event::Unsubscribe { session, channel } => {
                self.forget_session(session);
                if self.sessions.unsubscribe(session, *channel) {
                    self.resubscribed(*channel);
                    self.reconcile_columns(model, meter);
                }
            }
            Event::DropSession(session) => {
                self.forget_session(session);
                if let Some(channel) = self.sessions.drop_session(session) {
                    self.resubscribed(channel);
                    self.reconcile_columns(model, meter);
                }
            }
            Event::Rebound(session) => self.forget_session(session),
            Event::ViewGained { session, channel } => {
                self.view_gained(model, session, *channel, batch, meter)
            }
            Event::Flush => {
                let mut lists = self.pending.take_flush();
                if self.updates == Updates::UpdatesOff {
                    self.waiting.clear();
                    self.ordered_waiting.clear();
                    return;
                }
                let due = self.waited();
                lists.extend(due.iter().copied());
                lists.sort();
                lists.dedup();
                for list in lists {
                    self.dispatch_list(model, list, due.contains(&list), batch, meter);
                }
                self.ordered_flush(model, batch, meter);
            }
            Event::Updates(updates) => {
                if *updates == Updates::UpdatesOn && self.updates_at_begin == Updates::UpdatesOff {
                    self.held.clear();
                    self.waiting.clear();
                    self.ordered_waiting.clear();
                }
                self.updates = *updates;
            }
            Event::ShareSyncs(on) => {
                self.share = *on;
                self.held.set(*on);
                self.waiting.clear();
                self.ordered_waiting.clear();
            }
        }
    }

    fn forget_session(&mut self, session: &SessionKey) {
        if let Some(found) = self.sessions.get(session) {
            self.held.forget(&found.pid());
        }
    }

    fn presence_of(&self, user: UserId) -> Presence {
        match self.members.find(user) {
            Some(slot) => self.members.presence(slot),
            None => self.members.outsider(user),
        }
    }

    fn write_presence(
        &mut self,
        model: &Model,
        user: UserId,
        presence: Presence,
        meter: &mut Meter,
    ) {
        match self.members.find(user) {
            Some(slot) => {
                self.set_presence(model, slot, presence, meter);
                self.members.bump_presence(slot);
            }
            None => self.members.set_outsider(user, presence),
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn member_upsert(
        &mut self,
        view: &View<'_>,
        model: &Model,
        user: UserId,
        display_name: &[u8],
        change: Change,
        batch: &mut Batch<P>,
        meter: &mut Meter,
    ) {
        let set = view.roleset(user).unwrap_or(perm_core::RoleSetId::EVERYONE);
        let lists: Vec<ListKey> = self.sessions.legacy_lists().collect();
        let rows_before: Vec<bool> = match change {
            Change::Unchanged => lists.iter().map(|l| self.is_row(model, *l, user)).collect(),
            Change::Changed => Vec::new(),
        };
        match self.members.find(user) {
            Some(slot) => {
                let renamed = casefold_differs(&self.members, slot, display_name);
                if renamed || self.members.roleset(slot) != set {
                    self.detach(model, slot, meter);
                    if renamed && self.members.rename(slot, display_name).is_err() {
                        meter.charge(1);
                    }
                    self.members.set_roleset(slot, set);
                    self.attach(model, slot, meter);
                }
                self.members.bump_member(slot);
                self.touched(slot);
            }
            None => {
                if let Ok(slot) = self.members.insert(user, display_name, set) {
                    self.id_order.insert(user, meter);
                    self.masks.joined(&self.members, slot);
                    self.attach(model, slot, meter);
                }
            }
        }
        self.ordered_after(model, meter);
        if self.updates == Updates::UpdatesOff {
            return;
        }
        for (i, list) in lists.iter().enumerate() {
            if change == Change::Unchanged
                && !rows_before.get(i).copied().unwrap_or(true)
                && !self.is_row(model, *list, user)
            {
                self.note_skipped();
                continue;
            }
            self.member_list_changed(model, *list, batch, meter);
        }
        if !self.held.enabled() {
            self.ordered_now(model, batch, meter);
        }
    }

    fn member_list_changed(
        &mut self,
        model: &Model,
        list: ListKey,
        batch: &mut Batch<P>,
        meter: &mut Meter,
    ) {
        if self.held.enabled() {
            self.pending.mark(list, Mark::Sync);
        } else {
            self.immediate(model, list, batch, meter);
        }
    }

    fn member_remove(
        &mut self,
        model: &Model,
        user: UserId,
        batch: &mut Batch<P>,
        meter: &mut Meter,
    ) {
        if let Some(slot) = self.members.find(user) {
            self.detach(model, slot, meter);
            self.id_order.remove(user, meter);
            self.masks.left(slot);
            self.members.remove(slot);
        }
        self.ordered_after(model, meter);
        if self.updates == Updates::UpdatesOff {
            return;
        }
        let lists: Vec<ListKey> = self.sessions.legacy_lists().collect();
        for list in lists {
            self.member_list_changed(model, list, batch, meter);
        }
        if !self.held.enabled() {
            self.ordered_now(model, batch, meter);
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn presence(
        &mut self,
        model: &Model,
        user: UserId,
        status: Status,
        change: Change,
        timing: Timing,
        batch: &mut Batch<P>,
        meter: &mut Meter,
    ) {
        let current = self.presence_of(user);
        self.write_presence(
            model,
            user,
            Presence {
                status,
                connected: current.connected,
            },
            meter,
        );
        self.ordered_after(model, meter);
        if self.updates == Updates::UpdatesOff {
            return;
        }
        let member = self.members.contains(user);
        if change == Change::Unchanged && member {
            let lists: Vec<ListKey> = self
                .pending
                .marks()
                .filter(|(_, m)| *m == Mark::Synced)
                .map(|(l, _)| l)
                .collect();
            let rows: BTreeSet<ListKey> = lists
                .into_iter()
                .filter(|l| self.is_row(model, *l, user))
                .collect();
            self.pending.invalidate(|l| rows.contains(&l));
            return;
        }
        let lists: Vec<ListKey> = self.sessions.legacy_lists().collect();
        for list in lists {
            if member && !self.is_row(model, list, user) {
                self.note_skipped();
                continue;
            }
            match timing {
                Timing::Immediate => self.immediate(model, list, batch, meter),
                Timing::Deferred => self.pending.mark(list, Mark::Sync),
            }
        }
        if timing == Timing::Immediate {
            self.ordered_now(model, batch, meter);
        }
    }

    fn connection(
        &mut self,
        model: &Model,
        user: UserId,
        connection: Connection,
        meter: &mut Meter,
    ) {
        let current = self.presence_of(user);
        let connected = matches!(connection, Connection::Connected { .. });
        let next = Presence {
            status: current.status,
            connected,
        };
        match self.members.find(user) {
            Some(slot) => self.set_presence(model, slot, next, meter),
            None => self.members.set_outsider(user, next),
        }
        self.ordered_after(model, meter);
        if self.updates == Updates::UpdatesOff {
            return;
        }
        let mark = match connection {
            Connection::Connected {
                presence: Change::Changed,
            } => Mark::Synced,
            _ => Mark::Sync,
        };
        let lists: Vec<ListKey> = self.sessions.legacy_lists().collect();
        for list in lists {
            if self.is_row(model, list, user) {
                self.pending.mark(list, mark);
            } else {
                self.note_skipped();
            }
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn subscribe(
        &mut self,
        model: &Model,
        session: &SessionKey,
        pid: P,
        user: UserId,
        channel: ChannelId,
        ranges: &Ranges,
        sync: &Ranges,
        ordered: bool,
        batch: &mut Batch<P>,
        meter: &mut Meter,
    ) {
        let shared = self.share;
        if shared && batch.shared.sessions.contains(session) {
            self.close_shared(model, batch, meter);
        }
        if batch.shared.ordered.contains(session) {
            self.close_fulls(model, batch, meter);
        }
        let before = self
            .sessions
            .get(session)
            .map(|found| (found.list(), found.ranges().clone(), found.ordered()));
        self.forget_session(session);
        self.held.forget(&pid);
        let allowed = self.members.find(user).is_some_and(|slot| {
            model.class_of_id(channel).is_some_and(|class| {
                model
                    .visible(class, self.members.roleset(slot), user)
                    .contains(recipient_bits())
            })
        });
        if !allowed {
            self.stats.gate_drops = self.stats.gate_drops.saturating_add(1);
            return;
        }
        if ordered {
            let wanted = Wanted {
                session,
                pid,
                user,
                channel,
                ranges,
                sync,
            };
            self.subscribe_ordered(model, wanted, before, batch, meter);
            return;
        }
        if shared {
            batch.shared.sessions.insert(session.clone());
        }
        if ranges.is_empty() {
            if self.sessions.unsubscribe(session, channel) {
                self.resubscribed(channel);
                match shared {
                    true => batch.shared.reconcile = true,
                    false => self.reconcile_columns(model, meter),
                }
            }
            return;
        }
        let moved = self
            .sessions
            .subscribe(session, pid, user, channel, ranges.clone(), false);
        self.resubscribed(channel);
        if let Some(old) = moved {
            self.resubscribed(old);
        }
        if shared {
            batch.shared.reconcile = true;
            if self.updates == Updates::UpdatesOn && !sync.is_empty() {
                let groups = &mut batch.shared.groups;
                match groups
                    .iter_mut()
                    .find(|group| group.0 == channel && group.1 == *sync)
                {
                    Some(group) => group.2.push(pid),
                    None => groups.push((channel, sync.clone(), vec![pid])),
                }
            }
            return;
        }
        self.reconcile_columns(model, meter);
        if self.updates == Updates::UpdatesOn && !sync.is_empty() {
            let body = self.synced(model, channel, sync, meter);
            batch.dispatches.push(Dispatch {
                target: Target::Session(pid),
                body,
            });
        }
    }

    fn close_fulls(&mut self, model: &Model, batch: &mut Batch<P>, meter: &mut Meter) {
        let fulls = core::mem::take(&mut batch.shared.fulls);
        batch.shared.ordered.clear();
        for (channel, ranges, version, mut pids) in fulls {
            let body = self.synced(model, channel, &ranges, meter);
            let target = match pids.len() {
                1 => match pids.pop() {
                    Some(pid) => Target::Session(pid),
                    None => continue,
                },
                _ => Target::Sessions(pids),
            };
            batch.push_ordered(
                target,
                body,
                Frame::Full {
                    version,
                    reason: Reason::Subscribe,
                },
            );
        }
    }

    fn close_shared(&mut self, model: &Model, batch: &mut Batch<P>, meter: &mut Meter) {
        self.close_fulls(model, batch, meter);
        let shared = core::mem::take(&mut batch.shared);
        if shared.reconcile {
            self.reconcile_columns(model, meter);
        }
        for (channel, ranges, mut pids) in shared.groups {
            let body = self.synced(model, channel, &ranges, meter);
            let target = match pids.len() {
                1 => match pids.pop() {
                    Some(pid) => Target::Session(pid),
                    None => continue,
                },
                _ => Target::Sessions(pids),
            };
            batch.dispatches.push(Dispatch { target, body });
        }
    }

    fn view_gained(
        &mut self,
        model: &Model,
        session: &SessionKey,
        channel: ChannelId,
        batch: &mut Batch<P>,
        meter: &mut Meter,
    ) {
        if self.updates == Updates::UpdatesOff {
            return;
        }
        let Some(found) = self.sessions.get(session) else {
            return;
        };
        if found.list() != Some(channel) || found.ranges().is_empty() {
            return;
        }
        let (pid, user, ranges) = (found.pid(), found.user(), found.ranges().clone());
        let found_ordered = found.ordered();
        let sees = self.members.find(user).is_some_and(|slot| {
            model.class_of_id(channel).is_some_and(|class| {
                model
                    .visible(class, self.members.roleset(slot), user)
                    .contains(recipient_bits())
            })
        });
        if !sees {
            return;
        }
        if found_ordered {
            let Some(class) = model.class_of_id(channel) else {
                return;
            };
            let version = self.join_group(
                model,
                class,
                channel,
                &ranges,
                pid,
                Reason::View,
                batch,
                meter,
            );
            let body = self.synced(model, channel, &ranges, meter);
            batch.push_ordered(
                Target::Session(pid),
                body,
                Frame::Full {
                    version,
                    reason: Reason::View,
                },
            );
            return;
        }
        let body = self.synced(model, channel, &ranges, meter);
        batch.dispatches.push(Dispatch {
            target: Target::Session(pid),
            body,
        });
    }

    fn immediate(&mut self, model: &Model, list: ListKey, batch: &mut Batch<P>, meter: &mut Meter) {
        let mut lists = self.pending.take_immediate();
        lists.push(list);
        lists.sort();
        lists.dedup();
        for l in lists {
            self.dispatch_list(model, l, false, batch, meter);
        }
    }

    fn sync_all(&mut self, model: &Model, batch: &mut Batch<P>, meter: &mut Meter) {
        let mut lists: Vec<ListKey> = self.sessions.legacy_lists().collect();
        if lists.is_empty() {
            return;
        }
        lists.extend(self.pending.take_immediate());
        lists.sort();
        lists.dedup();
        for l in lists {
            self.dispatch_list(model, l, false, batch, meter);
        }
    }

    fn waited(&mut self) -> BTreeSet<ListKey> {
        let mut due = BTreeSet::new();
        self.waiting.retain(|list, left| {
            *left = left.saturating_sub(1);
            if *left == 0 {
                due.insert(*list);
            }
            *left > 0
        });
        due
    }

    fn dispatch_list(
        &mut self,
        model: &Model,
        list: ListKey,
        due: bool,
        batch: &mut Batch<P>,
        meter: &mut Meter,
    ) {
        let left = self.waiting.remove(&list);
        let channel = list.channel();
        let Some(class) = model.class_of_id(channel) else {
            return;
        };
        let groups = self.list_receivers(model, list, class, meter);
        let stamped = self.held.enabled();
        let counts_wait = stamped && !due && self.config.counts_wait_flushes > 0;
        let mut waited = false;
        for (ranges, pids) in groups.legacy.iter() {
            let key = (class, ranges.clone());
            self.keep(model, channel, &key, stamped, meter);
            let Some(kept) = self.kept.get(&key) else {
                continue;
            };
            let pids: Vec<P> = match &kept.stamp {
                Some(stamp) if stamped => {
                    meter.charge(pids.len() as u64);
                    let (pids, held_back) = self.held.missing(pids, channel, stamp, counts_wait);
                    waited |= held_back;
                    pids
                }
                _ => pids.clone(),
            };
            if pids.is_empty() {
                continue;
            }
            meter.charge(8);
            let mut body = kept.body.clone();
            body.channel = channel;
            batch.dispatches.push(Dispatch {
                target: Target::Sessions(pids),
                body,
            });
        }
        if waited {
            self.waiting
                .insert(list, left.unwrap_or(self.config.counts_wait_flushes));
        }
    }

    fn list_receivers(
        &mut self,
        model: &Model,
        list: ListKey,
        class: ClassId,
        meter: &mut Meter,
    ) -> Receivers<P> {
        match self.receivers.get(&list) {
            Some(groups) => {
                meter.charge(8);
                Arc::clone(groups)
            }
            None => {
                let groups = self.receivers_of(model, list, class, meter);
                if groups
                    .ordered
                    .iter()
                    .any(|(ranges, _)| self.ordered.get(&(class, ranges.clone())).is_none())
                {
                    self.ordered.mark_lost(class, Reason::Barrier);
                }
                self.receivers.insert(list, Arc::clone(&groups));
                groups
            }
        }
    }

    fn receivers_of(
        &self,
        model: &Model,
        list: ListKey,
        class: ClassId,
        meter: &mut Meter,
    ) -> Receivers<P> {
        let mut legacy: Vec<(&Ranges, P)> = Vec::new();
        let mut ordered: Vec<(&Ranges, P)> = Vec::new();
        for (_, session) in self.sessions.subscribers(list) {
            meter.charge(25);
            let receives = self.members.find(session.user()).is_some_and(|slot| {
                model
                    .visible(class, self.members.roleset(slot), session.user())
                    .contains(recipient_bits())
            });
            if receives {
                match session.ordered() {
                    true => ordered.push((session.ranges(), session.pid())),
                    false => legacy.push((session.ranges(), session.pid())),
                }
            }
        }
        Arc::new(ListReceivers {
            legacy: group_by_ranges(legacy),
            ordered: group_by_ranges(ordered),
        })
    }

    fn keep(
        &mut self,
        model: &Model,
        channel: ChannelId,
        key: &(ClassId, Ranges),
        stamped: bool,
        meter: &mut Meter,
    ) {
        let ready = self.kept.get(key).is_some_and(|kept| {
            self.columns
                .of_class(key.0)
                .and_then(|col| self.columns.get(col))
                .is_some_and(|c| kept.hidden || c.offline().is_some())
        });
        if !ready {
            let (body, hidden) = self.shown_body(model, channel, &key.1, meter);
            let kept = Kept::new(body, hidden);
            if let Some(old) = self.kept.remove(key) {
                self.kept_bytes = self.kept_bytes.saturating_sub(old.bytes);
            }
            if self.kept.len() >= KEPT_LIMIT
                || self.kept_bytes.saturating_add(kept.bytes) > KEPT_BYTES
            {
                self.forget_kept();
            }
            self.kept_bytes = self.kept_bytes.saturating_add(kept.bytes);
            self.kept.insert(key.clone(), kept);
        } else {
            meter.charge(8);
        }
        if stamped
            && let Some(kept) = self.kept.get_mut(key)
            && kept.stamp.is_none()
        {
            let stamp: Arc<[u64]> = Arc::from(render::stamp_of(&self.members, &kept.body));
            let bytes = stamp.len().saturating_mul(core::mem::size_of::<u64>());
            kept.bytes = kept.bytes.saturating_add(bytes);
            self.kept_bytes = self.kept_bytes.saturating_add(bytes);
            kept.stamp = Some(stamp);
        }
    }

    fn synced(
        &mut self,
        model: &Model,
        channel: ChannelId,
        ranges: &Ranges,
        meter: &mut Meter,
    ) -> SyncBody {
        let Some(class) = model.class_of_id(channel) else {
            return self.body(model, channel, ranges, meter);
        };
        let key = (class, ranges.clone());
        self.keep(model, channel, &key, false, meter);
        match self.kept.get(&key) {
            Some(kept) => {
                let mut body = kept.body.clone();
                body.channel = channel;
                body
            }
            None => self.body(model, channel, ranges, meter),
        }
    }

    fn offline_builds(&self, model: &Model, reach: u64) -> u64 {
        let classes: BTreeSet<ClassId> = self
            .sessions
            .lists()
            .filter_map(|list| model.class_of_id(list.channel()))
            .collect();
        classes
            .into_iter()
            .filter(|class| {
                u64::from(self.counts_of(model, *class, &mut Meter::new()).offline()) <= reach
            })
            .count() as u64
    }

    fn counts_of(&self, model: &Model, class: ClassId, meter: &mut Meter) -> ClassCounts {
        class_counts(
            model,
            class,
            &self.sets,
            &self.members,
            &self.sections,
            meter,
        )
    }

    fn body(
        &mut self,
        model: &Model,
        channel: ChannelId,
        ranges: &Ranges,
        meter: &mut Meter,
    ) -> SyncBody {
        self.shown_body(model, channel, ranges, meter).0
    }

    fn shown_body(
        &mut self,
        model: &Model,
        channel: ChannelId,
        ranges: &Ranges,
        meter: &mut Meter,
    ) -> (SyncBody, bool) {
        let class = model.class_of_id(channel);
        let counts = class
            .map(|c| self.counts_of(model, c, meter))
            .unwrap_or_default();
        let col = class.map(|c| self.ensure_column(model, c, meter));
        let threshold = self.config.offline_threshold;
        let offline = counts.offline();
        let hidden = offline > threshold;
        if let (Some(col), Some(class), false) = (col, class, hidden)
            && self.columns.get(col).is_some_and(|c| c.offline().is_none())
        {
            let vis = Vis {
                model,
                members: &self.members,
                table: &self.columns,
            };
            let built = build_offline(&vis, class, meter);
            self.columns.set_offline(col, Some(built));
            self.stats.offline_rebuilds = self.stats.offline_rebuilds.saturating_add(1);
        }
        let labels = self.sections.labels();
        let mut groups: Vec<Group> = labels
            .iter()
            .zip(counts.sections.iter())
            .filter(|(_, c)| **c > 0)
            .map(|(label, count)| Group {
                label: *label,
                count: *count,
            })
            .collect();
        if offline > 0 && !hidden {
            groups.push(Group {
                label: Label::Offline,
                count: offline,
            });
        }
        let ops = ranges
            .iter()
            .map(|range| SyncOp {
                range,
                rows: match col {
                    Some(col) => self.rows(col, &counts, hidden, range, meter),
                    None => Vec::new(),
                },
            })
            .collect();
        (
            SyncBody {
                channel,
                member_count: counts.total,
                online_count: counts.online,
                groups,
                ops,
            },
            hidden,
        )
    }

    fn rows(
        &self,
        col: ColId,
        counts: &ClassCounts,
        hidden: bool,
        range: Range,
        meter: &mut Meter,
    ) -> Vec<Row> {
        walk_rows(
            &self.sections,
            &self.columns,
            &self.members,
            col,
            counts,
            hidden,
            range,
            meter,
        )
    }

    fn reconcile_after(&mut self, model: &Model, batch: &mut Batch<P>, meter: &mut Meter) {
        match self.share {
            true => batch.shared.reconcile = true,
            false => self.reconcile_columns(model, meter),
        }
    }

    fn subscribe_ordered(
        &mut self,
        model: &Model,
        wanted: Wanted<'_, P>,
        before: Option<(Option<ChannelId>, Ranges, bool)>,
        batch: &mut Batch<P>,
        meter: &mut Meter,
    ) {
        let Wanted {
            session,
            pid,
            user,
            channel,
            ranges,
            sync,
        } = wanted;
        let Some(class) = model.class_of_id(channel) else {
            return;
        };
        if ranges.is_empty() {
            if self.sessions.unsubscribe(session, channel) {
                self.resubscribed(channel);
                self.reconcile_after(model, batch, meter);
            }
            return;
        }
        let on = self.updates == Updates::UpdatesOn;
        let old = before
            .filter(|(list, old, was)| {
                *was && *list == Some(channel) && old != ranges && sync != ranges
            })
            .map(|(_, old, _)| old);
        let base = match (on, old) {
            (true, Some(old)) => self.scroll_base(model, class, &old, pid, batch, meter),
            _ => None,
        };
        let moved = self
            .sessions
            .subscribe(session, pid, user, channel, ranges.clone(), true);
        self.resubscribed(channel);
        if let Some(old) = moved {
            self.resubscribed(old);
        }
        self.reconcile_after(model, batch, meter);
        if !on {
            return;
        }
        let version = self.join_group(
            model,
            class,
            channel,
            ranges,
            pid,
            Reason::Subscribe,
            batch,
            meter,
        );
        match base {
            Some(base) => {
                let body = self.synced(model, channel, ranges, meter);
                let window = window_of(&body);
                let sync = sync
                    .iter()
                    .map(|range| SyncOp {
                        range,
                        rows: window
                            .iter()
                            .filter(|(at, _)| range.start() <= *at && *at <= range.end())
                            .map(|(_, row)| *row)
                            .collect(),
                    })
                    .collect();
                batch.push_ordered(
                    Target::Session(pid),
                    body,
                    Frame::Scroll {
                        base,
                        version,
                        sync,
                    },
                );
            }
            None => {
                batch.shared.ordered.insert(session.clone());
                let fulls = &mut batch.shared.fulls;
                match fulls
                    .iter_mut()
                    .find(|found| found.0 == channel && found.1 == *ranges && found.2 == version)
                {
                    Some(found) => found.3.push(pid),
                    None => fulls.push((channel, ranges.clone(), version, vec![pid])),
                }
            }
        }
    }

    fn scroll_base(
        &mut self,
        model: &Model,
        class: ClassId,
        old: &Ranges,
        pid: P,
        batch: &mut Batch<P>,
        meter: &mut Meter,
    ) -> Option<u64> {
        let key = (class, old.clone());
        let fits =
            |group: &ordered::OrderedGroup<P>| group.reset.is_none() || group.is_synced(&pid);
        if !self.ordered.get(&key).is_some_and(fits) {
            return None;
        }
        let chans = self.group_receivers(model, class, old, meter);
        if !chans.iter().any(|(_, pids)| pids.contains(&pid)) {
            return None;
        }
        self.dispatch_group(model, class, old, &chans, None, None, batch, meter);
        self.ordered
            .get(&key)
            .filter(|group| fits(group))
            .map(|group| group.version)
    }

    #[allow(clippy::too_many_arguments)]
    fn join_group(
        &mut self,
        model: &Model,
        class: ClassId,
        channel: ChannelId,
        ranges: &Ranges,
        pid: P,
        reason: Reason,
        batch: &mut Batch<P>,
        meter: &mut Meter,
    ) -> u64 {
        let key = (class, ranges.clone());
        let chans = self.group_receivers(model, class, ranges, meter);
        let group = self.ordered.entry(key.clone(), reason);
        match group.reset.is_none() && ordered::counts_only(&group.log) {
            true => {
                group.pids = chans
                    .iter()
                    .flat_map(|(_, pids)| pids.iter().copied())
                    .collect();
                group.pids.sort_unstable();
                group.pids.dedup();
            }
            false => {
                self.dispatch_group(model, class, ranges, &chans, None, Some(pid), batch, meter);
            }
        }
        let others = chans
            .iter()
            .flat_map(|(_, pids)| pids.iter())
            .any(|other| *other != pid);
        let cold = self
            .ordered
            .get(&key)
            .is_none_or(|group| group.reset.is_some() && group.synced.is_empty());
        let fresh = match cold {
            true => Some((
                self.ordered.next_version(),
                window_of(&self.synced(model, channel, ranges, meter)),
            )),
            false => None,
        };
        let tick = self.ordered.touch();
        let group = self.ordered.entry(key, reason);
        if let Some((version, window)) = fresh {
            match others {
                true => group.restart(version, window),
                false => group.settle(version, window),
            }
        }
        if group.reset.is_some() {
            group.add_synced(pid);
        }
        group.add_pid(pid);
        group.used = tick;
        group.version
    }

    fn class_receivers(
        &mut self,
        model: &Model,
        class: ClassId,
        meter: &mut Meter,
    ) -> BTreeMap<Ranges, Vec<(ChannelId, Vec<P>)>> {
        let lists: Vec<ListKey> = self
            .sessions
            .lists()
            .filter(|list| model.class_of_id(list.channel()) == Some(class))
            .collect();
        let mut out: BTreeMap<Ranges, Vec<(ChannelId, Vec<P>)>> = BTreeMap::new();
        for list in lists {
            let groups = self.list_receivers(model, list, class, meter);
            for (ranges, pids) in &groups.ordered {
                out.entry(ranges.clone())
                    .or_default()
                    .push((list.channel(), pids.clone()));
            }
        }
        out
    }

    fn group_receivers(
        &mut self,
        model: &Model,
        class: ClassId,
        ranges: &Ranges,
        meter: &mut Meter,
    ) -> Vec<(ChannelId, Vec<P>)> {
        self.class_receivers(model, class, meter)
            .remove(ranges)
            .unwrap_or_default()
    }

    fn dispatch_class(
        &mut self,
        model: &Model,
        class: ClassId,
        counts_wait: bool,
        batch: &mut Batch<P>,
        meter: &mut Meter,
    ) -> bool {
        let lost = self.ordered.take_lost(class);
        if !self.ordered.class_dirty(class) && lost.is_none() {
            return false;
        }
        let receivers = self.class_receivers(model, class, meter);
        for ranges in self.ordered.keys_of(class) {
            if !receivers.contains_key(&ranges) {
                self.ordered.remove(&(class, ranges));
            }
        }
        let mut held = false;
        for (ranges, chans) in &receivers {
            self.ordered
                .entry((class, ranges.clone()), lost.unwrap_or(Reason::Barrier));
            held |= self.dispatch_group(
                model,
                class,
                ranges,
                chans,
                Some(counts_wait),
                None,
                batch,
                meter,
            );
        }
        held
    }

    #[allow(clippy::too_many_arguments)]
    fn dispatch_group(
        &mut self,
        model: &Model,
        class: ClassId,
        ranges: &Ranges,
        chans: &[(ChannelId, Vec<P>)],
        hold: Option<bool>,
        skip: Option<P>,
        batch: &mut Batch<P>,
        meter: &mut Meter,
    ) -> bool {
        let key = (class, ranges.clone());
        let early = hold.is_none();
        let Some(group) = self.ordered.get_mut(&key) else {
            return false;
        };
        group.pids = chans
            .iter()
            .flat_map(|(_, pids)| pids.iter().copied())
            .collect();
        group.pids.sort_unstable();
        group.pids.dedup();
        if !group.dirty() {
            return false;
        }
        let Some((channel, _)) = chans.first() else {
            return false;
        };
        let channel = *channel;
        let reset = group.reset;
        let cold = reset.is_some() && group.synced.is_empty();
        if cold && early {
            return false;
        }
        if !cold {
            ordered::coalesce(&mut group.log, &mut group.steps);
            group.items = ordered::item_count(&group.log);
        }
        if !cold && reset.is_none() && hold == Some(true) && ordered::counts_only(&group.log) {
            return true;
        }
        let log_empty = group.log.is_empty();
        let body = self.synced(model, channel, ranges, meter);
        let window = window_of(&body);
        let version = match !cold && log_empty {
            true => self.ordered.get(&key).map_or(0, |group| group.version),
            false => self.ordered.next_version(),
        };
        let tick = self.ordered.touch();
        let Some(group) = self.ordered.get_mut(&key) else {
            return false;
        };
        let mut why: Option<Reason> = None;
        if !cold && !log_empty {
            meter.charge(
                (window.len() as u64)
                    .saturating_mul(2)
                    .saturating_add((group.log.len() as u64).saturating_mul(4))
                    .saturating_add(16),
            );
            if ordered::over_cap(group.log.len(), group.items, &window) {
                why = Some(Reason::Size);
            } else {
                let mut replay = group.rows.clone();
                let fits = ordered::apply_steps(&mut replay, &group.log, &group.steps, ranges);
                ordered::finish(&mut replay, ordered::list_len(&body.groups));
                if !(fits && replay == window && group.cur == window) {
                    why = Some(Reason::Check);
                    self.stats.ordered_fallbacks = self.stats.ordered_fallbacks.saturating_add(1);
                }
            }
        }
        let ops_frame = match (log_empty || cold, why) {
            (true, _) => None,
            (false, None) => Some(Frame::Ops {
                base: group.version,
                version,
                ops: group.log.clone(),
                steps: group.steps.clone(),
            }),
            (false, Some(reason)) => Some(Frame::Full { version, reason }),
        };
        let full_reason = reset.unwrap_or(Reason::Barrier);
        let mut sends: Vec<(ChannelId, Vec<P>, Frame)> = Vec::new();
        for (chan, pids) in chans {
            let mut ops_pids: Vec<P> = Vec::new();
            let mut full_pids: Vec<P> = Vec::new();
            for pid in pids.iter().copied().filter(|pid| Some(*pid) != skip) {
                let synced = !cold && (reset.is_none() || group.is_synced(&pid));
                match synced {
                    true => ops_pids.push(pid),
                    false if !early => full_pids.push(pid),
                    false => {}
                }
            }
            if let Some(frame) = &ops_frame
                && !ops_pids.is_empty()
            {
                sends.push((*chan, ops_pids, frame.clone()));
            }
            if !full_pids.is_empty() {
                sends.push((
                    *chan,
                    full_pids,
                    Frame::Full {
                        version,
                        reason: full_reason,
                    },
                ));
            }
        }
        match early && reset.is_some() {
            true => group.restart(version, window),
            false => group.settle(version, window),
        }
        group.used = tick;
        for (chan, mut pids, frame) in sends {
            meter.charge(8);
            let mut head = body.clone();
            head.channel = chan;
            let target = match pids.len() {
                1 => match pids.pop() {
                    Some(pid) => Target::Session(pid),
                    None => continue,
                },
                _ => Target::Sessions(pids),
            };
            batch.push_ordered(target, head, frame);
        }
        false
    }

    fn probe_of(&self, model: &Model, class: ClassId, user: UserId, meter: &mut Meter) -> Probe {
        let counts = self.counts_of(model, class, meter);
        let hidden = counts.offline() > self.config.offline_threshold;
        let mut layout: SmallVec<[(Label, u32); 8]> = self
            .sections
            .labels()
            .iter()
            .copied()
            .zip(counts.sections.iter().copied())
            .collect();
        if !hidden {
            layout.push((Label::Offline, counts.offline()));
        }
        let col = self.columns.of_class(class);
        let mut broken = col.is_none();
        let slot = self.members.find(user);
        let at = match (col, slot) {
            (Some(col), Some(slot)) if self.members.is_online(slot) => {
                let section = self.sections.known_section(self.members.roleset(slot));
                self.sections
                    .list(section)
                    .and_then(|list| list.rank(col, slot, &self.members, meter))
                    .map(|rank| (section, rank))
            }
            (Some(col), Some(slot)) if !hidden => {
                match self.columns.get(col).and_then(|found| found.offline()) {
                    Some(vec) => vec
                        .binary_search_by(|probe| {
                            meter.charge(1);
                            self.members.cmp(*probe, slot)
                        })
                        .ok()
                        .map(|at| {
                            (
                                self.sections.labels().len(),
                                u32::try_from(at).unwrap_or(u32::MAX),
                            )
                        }),
                    None => {
                        broken = true;
                        None
                    }
                }
            }
            _ => None,
        };
        Probe {
            counts,
            layout,
            hidden,
            at,
            revs: slot.map(|found| render::revs(&self.members, found)),
            broken,
        }
    }

    fn ordered_before(&mut self, model: &Model, user: UserId, quiet: bool, meter: &mut Meter) {
        self.probe = None;
        if self.ordered.is_empty() {
            return;
        }
        let classes = self.ordered.classes();
        if classes.is_empty() {
            return;
        }
        let probes = classes
            .into_iter()
            .map(|class| (class, self.probe_of(model, class, user, meter)))
            .collect();
        self.probe = Some((user, quiet, probes));
    }

    fn ordered_after(&mut self, model: &Model, meter: &mut Meter) {
        let Some((user, quiet, before)) = self.probe.take() else {
            return;
        };
        for (class, earlier) in before {
            let later = self.probe_of(model, class, user, meter);
            self.ordered_edit(user, quiet, class, &earlier, &later, meter);
        }
    }

    fn ordered_edit(
        &mut self,
        user: UserId,
        quiet: bool,
        class: ClassId,
        earlier: &Probe,
        later: &Probe,
        meter: &mut Meter,
    ) {
        let same_layout = earlier.layout.len() == later.layout.len()
            && earlier
                .layout
                .iter()
                .zip(&later.layout)
                .all(|(x, y)| x.0 == y.0);
        if earlier.broken || later.broken || earlier.hidden != later.hidden || !same_layout {
            self.ordered.reset(Some(class), Reason::Barrier);
            return;
        }
        let content = !quiet && later.revs.is_some() && earlier.revs != later.revs;
        let before: SmallVec<[u32; 8]> = earlier.layout.iter().map(|(_, c)| *c).collect();
        let after: SmallVec<[u32; 8]> = later.layout.iter().map(|(_, c)| *c).collect();
        let mut present: SmallVec<[bool; 8]> = before.iter().map(|c| *c > 0).collect();
        let mut members = before.clone();
        let mut ops: SmallVec<[Global; 4]> = SmallVec::new();
        if let Some((section, rank)) = earlier.at {
            let at = header_at(&present, &members, section)
                .saturating_add(1)
                .saturating_add(rank);
            ops.push(Global::Delete(at));
            if let Some(count) = members.get_mut(section) {
                *count = count.saturating_sub(1);
            }
        }
        for (j, (was, now)) in before.iter().zip(&after).enumerate() {
            if *was > 0 && *now == 0 {
                ops.push(Global::Delete(header_at(&present, &members, j)));
                if let Some(flag) = present.get_mut(j) {
                    *flag = false;
                }
            }
        }
        for (j, ((was, now), (label, _))) in
            before.iter().zip(&after).zip(&later.layout).enumerate()
        {
            if *was == 0 && *now > 0 {
                let head = Group {
                    label: *label,
                    count: *now,
                };
                ops.push(Global::Insert(
                    header_at(&present, &members, j),
                    Row::Group(head),
                ));
                if let Some(flag) = present.get_mut(j) {
                    *flag = true;
                }
                let joining = u32::from(later.at.is_some_and(|(s, _)| s == j));
                if let Some(count) = members.get_mut(j) {
                    *count = now.saturating_sub(joining);
                }
            }
        }
        let mut placed = None;
        if let Some((section, rank)) = later.at {
            let at = header_at(&present, &members, section)
                .saturating_add(1)
                .saturating_add(rank);
            ops.push(Global::Insert(at, Row::Member(user)));
            placed = Some(at);
            if let Some(count) = members.get_mut(section) {
                *count = count.saturating_add(1);
            }
        }
        let consistent = present
            .iter()
            .zip(&members)
            .zip(&after)
            .all(|((shown, count), want)| *shown == (*want > 0) && (!*shown || count == want));
        if !consistent {
            self.ordered.reset(Some(class), Reason::Barrier);
            return;
        }
        if let [Global::Delete(x), Global::Insert(y, _)] = ops.as_slice()
            && x == y
        {
            ops.clear();
        }
        let mut lo = ops.iter().map(|op| op.index()).min().unwrap_or(u32::MAX);
        for (j, (was, now)) in before.iter().zip(&after).enumerate() {
            if *was > 0 && *now > 0 && was != now {
                lo = lo.min(header_at(&present, &members, j));
            }
        }
        if content && let Some(at) = placed {
            lo = lo.min(at);
        }
        if lo == u32::MAX {
            return;
        }
        let heads: SmallVec<[Group; 8]> = later
            .layout
            .iter()
            .filter(|(_, count)| *count > 0)
            .map(|(label, count)| Group {
                label: *label,
                count: *count,
            })
            .collect();
        let edit = Edit {
            ops: &ops,
            lo,
            heads: &heads,
            len: ordered::list_len(&heads),
            member: content.then_some(user),
        };
        let Core {
            ordered,
            sections,
            columns,
            members: table,
            ..
        } = self;
        let Some(col) = columns.of_class(class) else {
            return;
        };
        let mut memo: SmallVec<[(u32, Option<Row>); 8]> = SmallVec::new();
        let mut row_at = |at: u32| -> Option<Row> {
            if let Some((_, found)) = memo.iter().find(|(i, _)| *i == at) {
                return *found;
            }
            let found = Range::new(at, at).and_then(|range| {
                walk_rows(
                    sections,
                    columns,
                    table,
                    col,
                    &later.counts,
                    later.hidden,
                    range,
                    meter,
                )
                .first()
                .copied()
            });
            memo.push((at, found));
            found
        };
        let mut work = 0u64;
        for (ranges, group) in ordered.of_class(class) {
            work = work
                .saturating_add(group.cur.len() as u64)
                .saturating_add(16);
            ordered::record(group, ranges, &edit, &mut row_at);
        }
        meter.charge(work);
    }

    fn ordered_rescan(&mut self, model: &Model, channel: Option<ChannelId>) {
        let classes: Vec<ClassId> = self
            .sessions
            .ordered_lists()
            .filter(|list| channel.is_none_or(|wanted| list.channel() == wanted))
            .filter_map(|list| model.class_of_id(list.channel()))
            .collect();
        for class in classes {
            self.ordered.mark_lost(class, Reason::Barrier);
        }
    }

    fn ordered_classes(&self) -> Vec<ClassId> {
        let mut classes: Vec<ClassId> = self.ordered.dirty_classes().into_iter().collect();
        classes.extend(self.ordered.lost_classes());
        classes.sort_unstable();
        classes.dedup();
        classes
    }

    fn ordered_now(&mut self, model: &Model, batch: &mut Batch<P>, meter: &mut Meter) {
        if self.ordered.is_empty() || self.updates == Updates::UpdatesOff {
            return;
        }
        let counts_wait = self.held.enabled() && self.config.counts_wait_flushes > 0;
        for class in self.ordered_classes() {
            match self.dispatch_class(model, class, counts_wait, batch, meter) {
                true => {
                    self.ordered_waiting
                        .entry(class)
                        .or_insert(self.config.counts_wait_flushes);
                }
                false => {
                    self.ordered_waiting.remove(&class);
                }
            }
        }
    }

    fn ordered_flush(&mut self, model: &Model, batch: &mut Batch<P>, meter: &mut Meter) {
        let mut due: BTreeSet<ClassId> = BTreeSet::new();
        self.ordered_waiting.retain(|class, left| {
            *left = left.saturating_sub(1);
            if *left == 0 {
                due.insert(*class);
            }
            *left > 0
        });
        if self.ordered.is_empty() {
            self.ordered_waiting.clear();
            return;
        }
        for class in self.ordered_classes() {
            let counts_wait =
                self.held.enabled() && !due.contains(&class) && self.config.counts_wait_flushes > 0;
            match self.dispatch_class(model, class, counts_wait, batch, meter) {
                true => {
                    self.ordered_waiting
                        .entry(class)
                        .or_insert(self.config.counts_wait_flushes);
                }
                false => {
                    self.ordered_waiting.remove(&class);
                }
            }
        }
    }

    fn ordered_settle(&mut self, model: &Model) {
        if self.ordered.is_empty() {
            self.ordered_waiting.clear();
            return;
        }
        if self.updates == Updates::UpdatesOff {
            self.ordered.reset(None, Reason::Barrier);
            self.ordered_waiting.clear();
        }
        let listed: BTreeSet<ClassId> = self
            .sessions
            .lists()
            .filter_map(|list| model.class_of_id(list.channel()))
            .collect();
        self.ordered.retain_classes(|class| listed.contains(&class));
        self.ordered_waiting
            .retain(|class, _| listed.contains(class));
        self.ordered.trim();
        if self.updates == Updates::UpdatesOn
            && (!self.ordered.dirty_classes().is_empty()
                || !self.ordered.lost_classes().is_empty()
                || !self.ordered_waiting.is_empty())
        {
            self.pending.arm();
        }
    }

    fn idle(&self) -> Result<(), CoreError> {
        match self.job {
            Some(_) => Err(bad("a render is held")),
            None => Ok(()),
        }
    }

    fn step(
        &mut self,
        job: Job<P>,
        run: impl FnOnce(&mut Ctx<'_, P>, &mut Job<P>) -> Result<Step<P>, FillError>,
    ) -> Result<Step<P>, CoreError> {
        let mut job = job;
        let mut ctx = Ctx {
            guild: self.guild,
            members: &self.members,
            fragments: &mut self.fragments,
            payloads: &mut self.payloads,
            held: &mut self.held,
            budget: Budget::new(Units::new(self.config.work_budget_units)),
            meter: Meter::new(),
        };
        let ran = run(&mut ctx, &mut job);
        self.render_spent = ctx.meter.spent();
        match ran {
            Ok(step) => {
                if !matches!(step, Step::Done(_)) {
                    self.job = Some(job);
                }
                Ok(step)
            }
            Err(e) => {
                self.fragments.trim();
                Err(CoreError::BadInput(match e {
                    FillError::TooMany => "items: more than 1000".to_string(),
                    FillError::Busy => "items: no render waits for items".to_string(),
                }))
            }
        }
    }

    fn held(&mut self) -> Result<Job<P>, CoreError> {
        self.job.take().ok_or_else(|| bad("no render is held"))
    }

    pub fn render(&mut self, effects: Effects<P>) -> Result<Step<P>, CoreError> {
        self.idle()?;
        let job = Job::sync(
            effects.dispatches,
            effects.ordered,
            effects.timer,
            effects.skipped_absent,
        );
        self.step(job, |ctx, job| Ok(render::drive(ctx, job)))
    }

    pub fn page(&mut self, query: PageQuery) -> Result<Step<P>, CoreError> {
        self.idle()?;
        let ids = match query {
            PageQuery::Offset { offset, limit } => self.page_ids(offset, limit),
            PageQuery::After { after, limit } => self.page_after(after, limit),
        };
        let job = Job::page(ids, self.members.len());
        self.step(job, |ctx, job| Ok(render::drive(ctx, job)))
    }

    pub fn render_spent(&self) -> Units {
        self.render_spent
    }

    pub fn fill(&mut self, items: Vec<EncodedItem>) -> Result<Step<P>, CoreError> {
        let job = self.held()?;
        self.step(job, |ctx, job| render::fill(ctx, job, items))
    }

    pub fn masks_set(&mut self, updates: &[MaskUpdate]) -> Result<(), CoreError> {
        if updates.len() > crate::masks::MAX_UPDATES {
            return Err(bad("more than 4096 mask updates"));
        }
        self.masks.set(&self.members, updates);
        Ok(())
    }

    pub fn masks_query(&self, epoch: u64) -> MaskReply {
        if epoch != self.last.epoch().get() {
            return MaskReply::Stale;
        }
        self.masks.query(&self.members)
    }

    pub fn accounting(&self) -> Accounting {
        Accounting {
            fragments: self.fragments.bytes() as u64,
            payloads: self.payloads.bytes() as u64,
            core: self
                .stats()
                .bytes
                .saturating_sub(self.fragments.bytes() as u64)
                .saturating_sub(self.payloads.bytes() as u64),
        }
    }

    pub fn resume(&mut self) -> Result<Step<P>, CoreError> {
        let job = self.held()?;
        if job.is_waiting() {
            self.job = Some(job);
            return Err(bad("the held render waits for items"));
        }
        self.step(job, |ctx, job| Ok(render::drive(ctx, job)))
    }

    pub fn session_ranges(&self, session: &SessionKey) -> Option<(ChannelId, Ranges)> {
        let found = self.sessions.get(session)?;
        found.list().map(|c| (c, found.ranges().clone()))
    }

    pub fn session_ordered(&self, session: &SessionKey) -> bool {
        self.sessions
            .get(session)
            .is_some_and(|found| found.ordered())
    }

    pub fn showing(&self, user: UserId) -> Option<Vec<P>> {
        self.held.enabled().then(|| {
            let mut out = self.held.showing(user.get());
            self.ordered.showing(user, &mut out);
            out
        })
    }

    pub fn channel_counts(
        &self,
        channels: &[ChannelId],
        mode: Mode,
    ) -> Result<Vec<(ChannelId, u32, u32)>, CoreError> {
        let model = Arc::clone(&self.last);
        let per = self.shape(&model, 0).counts();
        let estimate = per.times(channels.len() as u64);
        if mode == Mode::Normal && !self.budget().fits(estimate) {
            return Err(CoreError::NeedsDirty);
        }
        let mut meter = Meter::new();
        Ok(channels
            .iter()
            .map(|c| {
                let counts = model
                    .class_of_id(*c)
                    .map(|class| self.counts_of(&model, class, &mut meter))
                    .unwrap_or_default();
                (*c, counts.total, counts.online)
            })
            .collect())
    }

    pub fn guild_counts(&self) -> (u32, u32) {
        (self.members.len(), self.members.online())
    }

    pub fn is_row_of(&self, channel: ChannelId, user: UserId) -> bool {
        self.is_row(&self.last, ListKey::new(channel), user)
    }

    pub fn page_ids(&self, offset: u32, limit: u32) -> Vec<UserId> {
        let mut out = Vec::with_capacity(limit.min(self.members.len()).min(100_000) as usize);
        self.id_order
            .page(offset, limit, &mut out, &mut Meter::new());
        out
    }

    pub fn page_after(&self, after: Option<UserId>, limit: u32) -> Vec<UserId> {
        let mut out = Vec::with_capacity(limit.min(1000) as usize);
        self.id_order
            .page_after(after, limit, &mut out, &mut Meter::new());
        out
    }

    pub fn subscription_count(&self) -> usize {
        self.sessions.len()
    }

    pub fn subscriptions(&self) -> Vec<Subscription<P>> {
        self.sessions.subscriptions()
    }

    pub fn pending_marks(&self) -> Vec<(ListKey, Mark)> {
        self.pending.marks().collect()
    }

    pub fn timer_armed(&self) -> bool {
        self.pending.is_armed()
    }

    pub fn render_session(&mut self, session: &SessionKey) -> Option<SyncBody> {
        let found = self.sessions.get(session)?;
        let channel = found.list()?;
        let ranges = found.ranges().clone();
        let model = Arc::clone(&self.last);
        Some(self.body(&model, channel, &ranges, &mut Meter::new()))
    }

    pub fn stats(&self) -> Stats {
        let bytes = self
            .members
            .bytes()
            .saturating_add(self.sets.bytes())
            .saturating_add(self.sections.bytes())
            .saturating_add(self.id_order.bytes())
            .saturating_add(self.columns.bytes())
            .saturating_add(self.sessions.bytes())
            .saturating_add(self.fragments.bytes())
            .saturating_add(self.payloads.bytes())
            .saturating_add(self.masks.bytes())
            .saturating_add(self.list_cache_bytes())
            .saturating_add(self.ordered.bytes())
            .saturating_add(core::mem::size_of::<Core<P>>());
        Stats {
            bytes: bytes as u64,
            members: u64::from(self.members.len()),
            online: u64::from(self.members.online()),
            classes: self.last.classes().len() as u64,
            columns: self.columns.len() as u64,
            fragment_bytes: self.fragments.bytes() as u64,
            prefix_ties: self.members.prefix_ties(),
            ordered_groups: self.ordered.len() as u64,
            ordered_bytes: self.ordered.bytes() as u64,
            ordered_evictions: self.ordered.evictions(),
            ..self.stats
        }
    }

    pub fn check(&self) -> Result<(), String> {
        self.fragments.check(self.job.is_none())?;
        self.payloads.check()?;
        let perms = Arc::clone(&self.perms);
        let view = perms.view().map_err(|e| format!("{e:?}"))?;
        let model = &self.last;
        let mut ids: Vec<u64> = Vec::new();
        let mut online = 0u32;
        let mut recount = SetCounts::new();
        for slot in self.members.slots() {
            let user = self.members.user(slot);
            if self.members.find(user) != Some(slot) {
                return Err(format!(
                    "index does not map user {} to slot {}",
                    user.get(),
                    slot.get()
                ));
            }
            ids.push(user.get());
            let is_online = self.members.is_online(slot);
            let presence = self.members.presence(slot);
            if is_online != presence.status.shown_online(presence.connected) {
                return Err(format!(
                    "online flag of user {} disagrees with presence",
                    user.get()
                ));
            }
            if is_online {
                online = online.saturating_add(1);
            }
            recount.add(self.members.roleset(slot), is_online);
            if view.roleset(user) != Some(self.members.roleset(slot)) {
                return Err(format!(
                    "role set of user {} differs from the permission index",
                    user.get()
                ));
            }
        }
        if ids.len() != self.members.len() as usize || online != self.members.online() {
            return Err("member or online totals differ from a recount".into());
        }
        if view.members().len() != ids.len() {
            return Err(format!(
                "member set size {} differs from the permission index {}",
                ids.len(),
                view.members().len()
            ));
        }
        ids.sort_unstable();
        if self.id_order.iter().collect::<Vec<u64>>() != ids {
            return Err("id order differs from the sorted member ids".into());
        }
        self.id_order.check()?;
        for (set, total, on) in recount.live() {
            if self.sets.total(set) != total || self.sets.online(set) != on {
                return Err(format!(
                    "role set {} counts differ from a recount",
                    set.get()
                ));
            }
        }
        for (set, total, _) in self.sets.live() {
            if recount.total(set) != total {
                return Err(format!("role set {} counted but has no members", set.get()));
            }
            if view.members().refcount(set) != total {
                return Err(format!(
                    "role set {} total differs from the permission refcount",
                    set.get()
                ));
            }
        }
        if self.sections.hoisted() != hoist_order(model) {
            return Err("hoist order stale".into());
        }
        let vis = Vis {
            model,
            members: &self.members,
            table: &self.columns,
        };
        let mut placed = 0u32;
        for (at, list) in self.sections.lists().iter().enumerate() {
            list.check(&self.members, &vis)
                .map_err(|e| format!("section {at}: {e}"))?;
            for slot in list.slots() {
                if !self.members.is_online(slot) {
                    return Err(format!("offline slot {} in an online section", slot.get()));
                }
                if self.sections.known_section(self.members.roleset(slot)) != at {
                    return Err(format!(
                        "slot {} in section {at} but belongs elsewhere",
                        slot.get()
                    ));
                }
            }
            placed = placed.saturating_add(list.len());
        }
        if placed != online {
            return Err(format!("{placed} slots in sections but {online} online"));
        }
        let mut readers: BTreeMap<ClassId, u32> = BTreeMap::new();
        for (channel, count) in self.sessions.readers() {
            if let Some(class) = model.class_of_id(channel) {
                let e = readers.entry(class).or_insert(0);
                *e = e.saturating_add(count as u32);
            }
        }
        for (col, column) in self.columns.iter() {
            if readers.get(&column.class()) != Some(&column.readers()) {
                return Err(format!("column {} readers stale", col.index()));
            }
            let class = column.class();
            let counts = class_counts(
                model,
                class,
                &self.sets,
                &self.members,
                &self.sections,
                &mut Meter::new(),
            );
            let mut total = 0u32;
            let mut on = 0u32;
            let mut sec = vec![0u32; self.sections.len()];
            let mut off: Vec<Slot> = Vec::new();
            for slot in self.members.slots() {
                if vis.class_sees(class, slot) {
                    total = total.saturating_add(1);
                    if self.members.is_online(slot) {
                        on = on.saturating_add(1);
                        let s = self.sections.known_section(self.members.roleset(slot));
                        if let Some(c) = sec.get_mut(s) {
                            *c = c.saturating_add(1);
                        }
                    } else {
                        off.push(slot);
                    }
                }
            }
            if counts.total != total
                || counts.online != on
                || counts.sections.as_slice() != sec.as_slice()
            {
                return Err(format!(
                    "class {} sums {:?} differ from a recount {total} {on} {sec:?}",
                    class.get(),
                    counts
                ));
            }
            for (at, list) in self.sections.lists().iter().enumerate() {
                if Some(&list.count(col)) != sec.get(at) {
                    return Err(format!("column {} section {at} count differs", col.index()));
                }
            }
            if column.offline_count() as usize != off.len() {
                return Err(format!(
                    "column {} offline count {} differs from a recount {}",
                    col.index(),
                    column.offline_count(),
                    off.len()
                ));
            }
            if let Some(vec) = column.offline() {
                if vec.len() > self.config.offline_drop as usize {
                    return Err(format!(
                        "offline vector of column {} holds {} above offline_drop",
                        col.index(),
                        vec.len()
                    ));
                }
                off.sort_by(|a, b| self.members.cmp(*a, *b));
                if !check_sorted(vec, &self.members) || vec != off.as_slice() {
                    return Err(format!("offline vector of column {} stale", col.index()));
                }
            }
        }
        for class in readers.keys() {
            if self.columns.of_class(*class).is_none() {
                return Err(format!("class {} has readers but no column", class.get()));
            }
        }
        Ok(())
    }
}

#[allow(clippy::too_many_arguments)]
fn walk_rows(
    layout: &Sections,
    columns: &ColumnTable,
    members: &Members,
    col: ColId,
    counts: &ClassCounts,
    hidden: bool,
    range: Range,
    meter: &mut Meter,
) -> Vec<Row> {
    let (start, end) = (range.start(), range.end());
    let span = end.saturating_sub(start).saturating_add(1) as usize;
    let mut rows = Vec::with_capacity(span);
    let mut pos = 0u32;
    let mut slots = Vec::with_capacity(span);
    let labels = layout.labels();
    let mut sections: Vec<(Label, u32, Option<&BlockedList>)> = labels
        .iter()
        .zip(counts.sections.iter())
        .enumerate()
        .map(|(i, (l, c))| (*l, *c, layout.list(i)))
        .collect();
    if !hidden {
        sections.push((Label::Offline, counts.offline(), None));
    }
    for (label, count, list) in sections {
        meter.charge(2);
        if count == 0 {
            continue;
        }
        if pos > end {
            break;
        }
        let last = pos.saturating_add(count);
        if last < start {
            pos = last.saturating_add(1);
            continue;
        }
        if pos >= start {
            rows.push(Row::Group(Group { label, count }));
        }
        let first_member = pos.saturating_add(1);
        let from = start.max(first_member);
        let to = end.min(last);
        if from <= to {
            let skip = from.saturating_sub(first_member);
            let take = to.saturating_sub(from).saturating_add(1);
            slots.clear();
            match list {
                Some(list) => list.walk(Some(col), skip, take, &mut slots, meter),
                None => {
                    let offline = columns
                        .get(col)
                        .and_then(|c| c.offline())
                        .unwrap_or_default();
                    let s = skip as usize;
                    let e = s.saturating_add(take as usize).min(offline.len());
                    slots.extend_from_slice(offline.get(s..e).unwrap_or_default());
                    meter.charge(u64::from(take).saturating_mul(3));
                }
            }
            rows.extend(slots.iter().map(|s| Row::Member(members.user(*s))));
        }
        pos = last.saturating_add(1);
    }
    rows
}

fn group_by_ranges<P: Copy>(mut receivers: Vec<(&Ranges, P)>) -> Vec<(Ranges, Vec<P>)> {
    receivers.sort_by(|a, b| a.0.cmp(b.0));
    receivers
        .chunk_by(|a, b| a.0 == b.0)
        .filter_map(|run| {
            let (ranges, _) = run.first()?;
            Some(((*ranges).clone(), run.iter().map(|(_, pid)| *pid).collect()))
        })
        .collect()
}

fn keep_last_by_key<T: Copy, K: Ord>(items: &mut Vec<T>, key: impl Fn(&T) -> K) {
    items.sort_by_key(&key);
    items.dedup_by(|later, kept| {
        let same = key(later) == key(kept);
        if same {
            *kept = *later;
        }
        same
    });
}

fn casefold_differs(members: &Members, slot: Slot, display_name: &[u8]) -> bool {
    let folded = crate::casefold::fold(display_name);
    let clipped = folded
        .get(..crate::names::MAX_KEY.min(folded.len()))
        .unwrap_or_default();
    clipped != members.key(slot)
}

#[cfg(test)]
mod tests {
    use super::keep_last_by_key;
    use std::collections::BTreeMap;

    #[test]
    fn keep_last_by_key_matches_map_inserts() {
        let mut state = 0x2545_f491_4f6c_dd1du64;
        for _ in 0..500 {
            let mut items: Vec<(u8, u32)> = Vec::new();
            let mut map: BTreeMap<u8, u32> = BTreeMap::new();
            for value in 0..(state % 40) as u32 {
                state ^= state << 13;
                state ^= state >> 7;
                state ^= state << 17;
                let key = (state % 12) as u8;
                items.push((key, value));
                map.insert(key, value);
            }
            keep_last_by_key(&mut items, |(key, _)| *key);
            assert_eq!(items, map.into_iter().collect::<Vec<_>>());
        }
    }
}
