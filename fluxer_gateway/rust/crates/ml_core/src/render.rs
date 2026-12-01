// SPDX-License-Identifier: AGPL-3.0-or-later

use core::hash::Hash;
use std::collections::{BTreeSet, VecDeque};
use std::sync::Arc;

use crate::budget::{Budget, Meter};
use crate::core::{Dispatch, Frame, Group, OrderedDispatch, Row, SyncBody, Target};
use crate::digits;
use crate::fragments::{Fragments, Revs};
use crate::held::{self, Held};
use crate::ids::{GuildId, Slot, UserId};
use crate::members::Members;
use crate::ordered::{self, Op, Reason};
use crate::payloads::{Payload, PayloadCache, PayloadWriter};
use crate::pending::TimerAction;
use crate::ranges::Range;
use crate::sections::Label;

pub const MAX_FILL: usize = 1_000;

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct EncodedItem {
    pub user: UserId,
    pub list: Box<[u8]>,
    pub page: Box<[u8]>,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Kind {
    Legacy,
    Ops,
    Scroll,
    Full(Reason),
    Holes,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Sent<P> {
    pub target: Target<P>,
    pub payload: Payload,
    pub kind: Kind,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Rendered<P> {
    pub sent: Vec<Sent<P>>,
    pub timer: TimerAction,
    pub skipped_absent: u64,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Page {
    pub total: u32,
    pub payload: Payload,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub enum Done<P> {
    Sync(Rendered<P>),
    Page(Page),
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub enum Step<P> {
    Done(Done<P>),
    Partial(Vec<Sent<P>>),
    NeedItems(Vec<UserId>),
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub enum FillError {
    TooMany,
    Busy,
}

#[derive(Debug)]
enum Item<P> {
    Legacy(Dispatch<P>),
    Ordered(OrderedDispatch<P>),
}

#[derive(Debug)]
enum Work<P> {
    Sync {
        queue: VecDeque<Item<P>>,
        sent: Vec<Sent<P>>,
        timer: TimerAction,
        skipped_absent: u64,
    },
    Page {
        ids: Vec<UserId>,
        total: u32,
    },
}

#[derive(Debug)]
pub struct Job<P> {
    work: Work<P>,
    asked: Option<BTreeSet<UserId>>,
    missing: BTreeSet<UserId>,
}

impl<P> Job<P> {
    pub fn sync(
        dispatches: Vec<Dispatch<P>>,
        ordered: Vec<(usize, OrderedDispatch<P>)>,
        timer: TimerAction,
        skipped_absent: u64,
    ) -> Job<P> {
        let mut queue = VecDeque::with_capacity(dispatches.len().saturating_add(ordered.len()));
        let mut ordered = ordered.into_iter().peekable();
        for (at, dispatch) in dispatches.into_iter().enumerate() {
            while let Some((_, found)) = ordered.next_if(|(before, _)| *before <= at) {
                queue.push_back(Item::Ordered(found));
            }
            queue.push_back(Item::Legacy(dispatch));
        }
        queue.extend(ordered.map(|(_, found)| Item::Ordered(found)));
        Job {
            work: Work::Sync {
                queue,
                sent: Vec::new(),
                timer,
                skipped_absent,
            },
            asked: None,
            missing: BTreeSet::new(),
        }
    }

    pub fn page(ids: Vec<UserId>, total: u32) -> Job<P> {
        Job {
            work: Work::Page { ids, total },
            asked: None,
            missing: BTreeSet::new(),
        }
    }

    pub fn is_waiting(&self) -> bool {
        self.asked.is_some()
    }
}

pub struct Ctx<'a, P> {
    pub guild: GuildId,
    pub members: &'a Members,
    pub fragments: &'a mut Fragments,
    pub payloads: &'a mut PayloadCache,
    pub held: &'a mut Held<P>,
    pub budget: Budget,
    pub meter: Meter,
}

pub fn revs(members: &Members, slot: Slot) -> Revs {
    let presence = members.presence(slot);
    let shown = presence.status.shown_online(presence.connected);
    Revs {
        user: members.user(slot),
        member: members.member_rev(slot),
        presence: if shown { members.presence_rev(slot) } else { 0 },
        shown,
    }
}

fn label_code(label: Label) -> u64 {
    match label {
        Label::Role(id) => id.get(),
        Label::Online => u64::MAX,
        Label::Offline => u64::MAX.saturating_sub(1),
    }
}

fn stamp(members: &Members, body: &SyncBody, row_slots: &[Option<Slot>]) -> Vec<u64> {
    let words = body
        .ops
        .iter()
        .map(|op| op.rows.len().saturating_mul(6).saturating_add(3))
        .fold(
            body.groups.len().saturating_mul(2).saturating_add(3),
            usize::saturating_add,
        );
    let mut out = Vec::with_capacity(words);
    out.extend([
        u64::from(body.member_count),
        u64::from(body.online_count),
        body.groups.len() as u64,
    ]);
    for group in &body.groups {
        out.extend([label_code(group.label), u64::from(group.count)]);
    }
    let mut slots = row_slots.iter();
    for op in &body.ops {
        out.extend([1, u64::from(op.range.start()), u64::from(op.range.end())]);
        for row in &op.rows {
            match row {
                Row::Group(group) => {
                    out.extend([2, label_code(group.label), u64::from(group.count)])
                }
                Row::Member(user) => match slots.next().copied().flatten() {
                    Some(slot) => {
                        let r = revs(members, slot);
                        out.extend([
                            3,
                            u64::from(slot.get()),
                            user.get(),
                            u64::from(r.member),
                            u64::from(r.presence),
                            u64::from(r.shown),
                        ]);
                    }
                    None => out.extend([4, user.get()]),
                },
            }
        }
    }
    out
}

pub fn stamp_of(members: &Members, body: &SyncBody) -> Vec<u64> {
    let row_slots: Vec<Option<Slot>> = row_users(body).map(|user| members.find(user)).collect();
    stamp(members, body, &row_slots)
}

pub fn stamp_has_user(stamp: &[u64], user: u64) -> bool {
    let groups = stamp
        .get(2)
        .and_then(|n| usize::try_from(*n).ok())
        .unwrap_or(0);
    let mut at = groups.saturating_mul(2).saturating_add(3);
    while at < stamp.len() {
        let (width, user_at) = match stamp.get(at) {
            Some(1) | Some(2) => (3, None),
            Some(3) => (6, Some(2)),
            Some(4) => (2, Some(1)),
            _ => return false,
        };
        if user_at.and_then(|k| stamp.get(at.saturating_add(k))) == Some(&user) {
            return true;
        }
        at = at.saturating_add(width);
    }
    false
}

pub fn same_rows(a: &[u64], b: &[u64]) -> bool {
    if a.len() != b.len() || a.get(2).is_none() || a.get(2) != b.get(2) {
        return false;
    }
    let groups = a
        .get(2)
        .and_then(|n| usize::try_from(*n).ok())
        .unwrap_or(usize::MAX);
    let mut at = 3usize;
    for _ in 0..groups {
        if a.get(at).is_none() || a.get(at) != b.get(at) {
            return false;
        }
        at = at.saturating_add(2);
    }
    while at < a.len() {
        let (width, count) = match a.get(at) {
            Some(1) => (3, None),
            Some(2) => (3, Some(2)),
            Some(3) => (6, None),
            Some(4) => (2, None),
            _ => return false,
        };
        let end = at.saturating_add(width);
        let (Some(x), Some(y)) = (a.get(at..end), b.get(at..end)) else {
            return false;
        };
        let differs = x
            .iter()
            .zip(y)
            .enumerate()
            .any(|(k, (x, y))| Some(k) != count && x != y);
        if differs {
            return false;
        }
        at = end;
    }
    true
}

fn ranges_of(body: &SyncBody) -> Vec<Range> {
    body.ops.iter().map(|op| op.range).collect()
}

fn row_users(body: &SyncBody) -> impl Iterator<Item = UserId> + '_ {
    body.ops.iter().flat_map(|op| {
        op.rows.iter().filter_map(|row| match row {
            Row::Member(user) => Some(*user),
            Row::Group(_) => None,
        })
    })
}

fn list_needs<P>(
    ctx: &mut Ctx<'_, P>,
    missing: &BTreeSet<UserId>,
    rows: impl Iterator<Item = (UserId, Option<Slot>)>,
) -> (BTreeSet<UserId>, usize) {
    let mut needs = BTreeSet::new();
    let mut bytes = 0usize;
    for (user, slot) in rows {
        if missing.contains(&user) {
            continue;
        }
        let Some(slot) = slot else {
            continue;
        };
        match ctx.fragments.touch_list(slot, revs(ctx.members, slot)) {
            Some(len) => bytes = bytes.saturating_add(len).saturating_add(1),
            None => {
                needs.insert(user);
            }
        }
    }
    (needs, bytes)
}

fn sync_capacity(body: &SyncBody, items: usize) -> usize {
    const FRAME: usize = 192;
    const GROUP: usize = 64;
    const OP: usize = 64;
    let groups = body.groups.len().saturating_add(
        body.ops
            .iter()
            .flat_map(|op| op.rows.iter())
            .filter(|row| matches!(row, Row::Group(_)))
            .count(),
    );
    items
        .saturating_add(FRAME)
        .saturating_add(groups.saturating_mul(GROUP))
        .saturating_add(body.ops.len().saturating_mul(OP))
}

fn page_needs<P>(
    ctx: &mut Ctx<'_, P>,
    missing: &BTreeSet<UserId>,
    ids: &[UserId],
) -> BTreeSet<UserId> {
    let mut needs = BTreeSet::new();
    for user in ids {
        if missing.contains(user) {
            continue;
        }
        let Some(slot) = ctx.members.find(*user) else {
            continue;
        };
        if !ctx.fragments.touch_page(slot, revs(ctx.members, slot)) {
            needs.insert(*user);
        }
    }
    needs
}

fn group_id(out: &mut Vec<u8>, label: Label) {
    match label {
        Label::Role(id) => digits::quoted_int(out, id.get()),
        Label::Online => out.extend_from_slice(b"\"online\""),
        Label::Offline => out.extend_from_slice(b"\"offline\""),
    }
}

fn group_object(out: &mut Vec<u8>, group: &Group) {
    out.extend_from_slice(b"{\"count\":");
    digits::int(out, u64::from(group.count));
    out.extend_from_slice(b",\"id\":");
    group_id(out, group.label);
    out.push(b'}');
}

fn list_item<P>(
    out: &mut Vec<u8>,
    ctx: &Ctx<'_, P>,
    missing: &BTreeSet<UserId>,
    user: UserId,
    slot: Option<Slot>,
) -> bool {
    if missing.contains(&user) {
        return false;
    }
    let Some(slot) = slot else {
        return false;
    };
    match ctx.fragments.list_bytes(slot) {
        Some(bytes) => {
            out.extend_from_slice(bytes);
            true
        }
        None => false,
    }
}

fn page_item<P>(
    out: &mut Vec<u8>,
    ctx: &Ctx<'_, P>,
    missing: &BTreeSet<UserId>,
    user: UserId,
) -> bool {
    if missing.contains(&user) {
        return false;
    }
    let Some(slot) = ctx.members.find(user) else {
        return false;
    };
    match ctx.fragments.page_bytes(slot) {
        Some(bytes) => {
            out.extend_from_slice(bytes);
            true
        }
        None => false,
    }
}

pub type ItemWriter<'w> = dyn FnMut(&mut Vec<u8>, UserId) -> bool + 'w;

pub fn write_sync(guild: GuildId, body: &SyncBody, item: &mut ItemWriter<'_>) -> Vec<u8> {
    let mut out = Vec::with_capacity(256);
    write_sync_into(&mut out, guild, body, item);
    out
}

fn write_head(out: &mut Vec<u8>, guild: GuildId, body: &SyncBody) {
    let channel = body.channel.get();
    out.extend_from_slice(b"{\"channel_id\":");
    digits::quoted_int(out, channel);
    out.extend_from_slice(b",\"groups\":[");
    for (i, group) in body.groups.iter().enumerate() {
        if i > 0 {
            out.push(b',');
        }
        group_object(out, group);
    }
    out.extend_from_slice(b"],\"guild_id\":");
    digits::quoted_int(out, guild.get());
    out.extend_from_slice(b",\"id\":");
    digits::quoted_int(out, channel);
    out.extend_from_slice(b",\"member_count\":");
    digits::int(out, u64::from(body.member_count));
    out.extend_from_slice(b",\"online_count\":");
    digits::int(out, u64::from(body.online_count));
    out.extend_from_slice(b",\"ops\":[");
}

fn write_op(out: &mut Vec<u8>, rows: &[Row], start: u32, end: u32, item: &mut ItemWriter<'_>) {
    out.extend_from_slice(b"{\"items\":[");
    let mut first = true;
    for row in rows {
        let mark = out.len();
        if !first {
            out.push(b',');
        }
        let wrote = match row {
            Row::Group(group) => {
                out.extend_from_slice(b"{\"group\":");
                group_object(out, group);
                out.push(b'}');
                true
            }
            Row::Member(user) => item(out, *user),
        };
        if wrote {
            first = false;
        } else {
            out.truncate(mark);
        }
    }
    out.extend_from_slice(b"],\"op\":\"SYNC\",\"range\":[");
    digits::int(out, u64::from(start));
    out.push(b',');
    digits::int(out, u64::from(end));
    out.extend_from_slice(b"]}");
}

fn write_sync_into(out: &mut Vec<u8>, guild: GuildId, body: &SyncBody, item: &mut ItemWriter<'_>) {
    write_head(out, guild, body);
    for (i, op) in body.ops.iter().enumerate() {
        if i > 0 {
            out.push(b',');
        }
        write_op(out, &op.rows, op.range.start(), op.range.end(), item);
    }
    out.extend_from_slice(b"]}");
}

pub fn write_page(ids: &[UserId], total: u32, item: &mut ItemWriter<'_>) -> Vec<u8> {
    let mut out = Vec::with_capacity(page_capacity(ids));
    write_page_into(&mut out, ids, total, item);
    out
}

fn page_capacity(ids: &[UserId]) -> usize {
    ids.len().saturating_mul(128).saturating_add(32)
}

fn write_page_into(out: &mut Vec<u8>, ids: &[UserId], total: u32, item: &mut ItemWriter<'_>) {
    out.extend_from_slice(b"{\"members\":[");
    let mut first = true;
    for user in ids {
        let mark = out.len();
        if !first {
            out.push(b',');
        }
        if item(out, *user) {
            first = false;
        } else {
            out.truncate(mark);
        }
    }
    out.extend_from_slice(b"],\"total\":");
    digits::int(out, u64::from(total));
    out.push(b'}');
}

fn ask<P>(job: &mut Job<P>, needs: BTreeSet<UserId>) -> Step<P> {
    let users: Vec<UserId> = needs.iter().copied().take(MAX_FILL).collect();
    job.asked = Some(users.iter().copied().collect());
    Step::NeedItems(users)
}

struct Full {
    payload: Payload,
    complete: bool,
}

fn full_payload<P>(
    ctx: &mut Ctx<'_, P>,
    missing: &BTreeSet<UserId>,
    body: &SyncBody,
    ranges: &[Range],
    stamp: Vec<u64>,
    row_slots: &[Option<Slot>],
    rows: u64,
) -> Result<Full, BTreeSet<UserId>> {
    if let Some(payload) = ctx.payloads.get(body.channel, ranges, &stamp) {
        ctx.meter.charge(rows.saturating_add(16));
        return Ok(Full {
            payload,
            complete: true,
        });
    }
    let (needs, items) = list_needs(ctx, missing, row_users(body).zip(row_slots.iter().copied()));
    if !needs.is_empty() {
        return Err(needs);
    }
    let mut writer = PayloadWriter::with_capacity(sync_capacity(body, items));
    let mut slots = row_slots.iter();
    let mut complete = true;
    write_sync_into(writer.out(), ctx.guild, body, &mut |out, user| {
        let wrote = list_item(out, ctx, missing, user, slots.next().copied().flatten());
        complete &= wrote;
        wrote
    });
    let payload = writer.finish();
    ctx.meter.charge(
        rows.saturating_mul(4)
            .saturating_add(payload.len() as u64 / 64)
            .saturating_add(16),
    );
    if complete && !row_users(body).any(|u| missing.contains(&u)) {
        ctx.payloads
            .put(body.channel, ranges, stamp, payload.clone());
    }
    Ok(Full { payload, complete })
}

fn member_rows<'a>(rows: impl Iterator<Item = &'a Row> + 'a) -> impl Iterator<Item = UserId> + 'a {
    rows.filter_map(|row| match row {
        Row::Member(user) => Some(*user),
        Row::Group(_) => None,
    })
}

fn write_tail(
    out: &mut Vec<u8>,
    body: &SyncBody,
    version: u64,
    base: Option<u64>,
    steps: Option<&[u32]>,
) {
    out.extend_from_slice(b",\"ranges\":[");
    for (i, op) in body.ops.iter().enumerate() {
        if i > 0 {
            out.push(b',');
        }
        out.push(b'[');
        digits::int(out, u64::from(op.range.start()));
        out.push(b',');
        digits::int(out, u64::from(op.range.end()));
        out.push(b']');
    }
    out.extend_from_slice(b"],\"version\":");
    digits::int(out, version);
    if let Some(base) = base {
        out.extend_from_slice(b",\"base\":");
        digits::int(out, base);
    }
    if let Some(steps) = steps {
        out.extend_from_slice(b",\"steps\":[");
        for (i, count) in steps.iter().enumerate() {
            if i > 0 {
                out.push(b',');
            }
            digits::int(out, u64::from(*count));
        }
        out.push(b']');
    }
    out.extend_from_slice(b",\"digest\":");
    let digest = ordered::digest(body.ops.iter().flat_map(|op| op.rows.iter()));
    digits::int(out, u64::from(digest));
    out.push(b'}');
}

fn row_item<P>(out: &mut Vec<u8>, ctx: &Ctx<'_, P>, missing: &BTreeSet<UserId>, row: Row) -> bool {
    match row {
        Row::Group(group) => {
            out.extend_from_slice(b"{\"group\":");
            group_object(out, &group);
            out.push(b'}');
            true
        }
        Row::Member(user) => list_item(out, ctx, missing, user, ctx.members.find(user)),
    }
}

fn write_ops_into<P>(
    out: &mut Vec<u8>,
    ctx: &Ctx<'_, P>,
    missing: &BTreeSet<UserId>,
    body: &SyncBody,
    ops: &[Op],
) -> bool {
    write_head(out, ctx.guild, body);
    let mut complete = true;
    for (i, op) in ops.iter().enumerate() {
        if i > 0 {
            out.push(b',');
        }
        let (name, at, row): (&[u8], u32, Option<Row>) = match op {
            Op::Insert(at, row) => (b"INSERT", *at, Some(*row)),
            Op::Delete(at) => (b"DELETE", *at, None),
            Op::Update(at, row, _) => (b"UPDATE", *at, Some(*row)),
        };
        out.extend_from_slice(b"{\"op\":\"");
        out.extend_from_slice(name);
        out.extend_from_slice(b"\",\"index\":");
        digits::int(out, u64::from(at));
        if let Some(row) = row {
            out.extend_from_slice(b",\"item\":");
            complete &= row_item(out, ctx, missing, row);
        }
        out.push(b'}');
    }
    out.push(b']');
    complete
}

fn full_frame<P>(
    ctx: &mut Ctx<'_, P>,
    missing: &BTreeSet<UserId>,
    body: &SyncBody,
    version: u64,
) -> Result<(Payload, bool), BTreeSet<UserId>> {
    let ranges = ranges_of(body);
    let rows = body.ops.iter().map(|op| op.rows.len() as u64).sum::<u64>();
    let row_slots: Vec<Option<Slot>> = row_users(body).map(|user| ctx.members.find(user)).collect();
    let stamp = stamp(ctx.members, body, &row_slots);
    let full = full_payload(ctx, missing, body, &ranges, stamp, &row_slots, rows)?;
    if full.complete {
        let bytes = full.payload.as_bytes();
        let head = bytes.strip_suffix(b"}").unwrap_or(bytes);
        let mut writer = PayloadWriter::with_capacity(head.len().saturating_add(128));
        writer.out().extend_from_slice(head);
        write_tail(writer.out(), body, version, None, None);
        ctx.meter
            .charge((bytes.len() as u64 / 256).saturating_add(16));
        return Ok((writer.finish(), true));
    }
    let mut writer = PayloadWriter::with_capacity(sync_capacity(body, 0));
    let mut slots = row_slots.iter();
    write_sync_into(writer.out(), ctx.guild, body, &mut |out, user| {
        let mark = out.len();
        if !list_item(out, ctx, missing, user, slots.next().copied().flatten()) {
            out.truncate(mark);
            out.extend_from_slice(b"{}");
        }
        true
    });
    ctx.meter.charge(rows.saturating_mul(4).saturating_add(16));
    Ok((writer.finish(), false))
}

fn ordered_sent<P: Clone>(
    ctx: &mut Ctx<'_, P>,
    missing: &BTreeSet<UserId>,
    found: &OrderedDispatch<P>,
) -> Result<Sent<P>, BTreeSet<UserId>> {
    let body = &found.body;
    let full = |ctx: &mut Ctx<'_, P>, version: u64, reason: Reason| {
        full_frame(ctx, missing, body, version).map(|(payload, complete)| Sent {
            target: found.target.clone(),
            payload,
            kind: match complete {
                true => Kind::Full(reason),
                false => Kind::Holes,
            },
        })
    };
    match &found.frame {
        Frame::Full { version, reason } => full(ctx, *version, *reason),
        Frame::Ops {
            base,
            version,
            ops,
            steps,
        } => {
            let rows = ops.iter().filter_map(|op| op.row()).collect::<Vec<Row>>();
            let users = member_rows(rows.iter());
            let (needs, items) = list_needs(
                ctx,
                missing,
                users
                    .map(|user| (user, ctx.members.find(user)))
                    .collect::<Vec<_>>()
                    .into_iter(),
            );
            if !needs.is_empty() {
                return Err(needs);
            }
            let mut writer = PayloadWriter::with_capacity(
                items
                    .saturating_add(256)
                    .saturating_add(ops.len().saturating_mul(40))
                    .saturating_add(body.groups.len().saturating_mul(64)),
            );
            let complete = write_ops_into(writer.out(), ctx, missing, body, ops);
            if !complete {
                return full(ctx, *version, Reason::Items);
            }
            write_tail(writer.out(), body, *version, Some(*base), Some(steps));
            let payload = writer.finish();
            ctx.meter.charge(
                (ops.len() as u64)
                    .saturating_mul(4)
                    .saturating_add(payload.len() as u64 / 64)
                    .saturating_add(16),
            );
            Ok(Sent {
                target: found.target.clone(),
                payload,
                kind: Kind::Ops,
            })
        }
        Frame::Scroll {
            base,
            version,
            sync,
        } => {
            let users: Vec<(UserId, Option<Slot>)> =
                member_rows(sync.iter().flat_map(|op| op.rows.iter()))
                    .map(|user| (user, ctx.members.find(user)))
                    .collect();
            let (needs, items) = list_needs(ctx, missing, users.into_iter());
            if !needs.is_empty() {
                return Err(needs);
            }
            let mut writer = PayloadWriter::with_capacity(
                items
                    .saturating_add(256)
                    .saturating_add(sync.len().saturating_mul(64))
                    .saturating_add(body.groups.len().saturating_mul(64)),
            );
            let mut complete = true;
            write_head(writer.out(), ctx.guild, body);
            for (i, op) in sync.iter().enumerate() {
                if i > 0 {
                    writer.out().push(b',');
                }
                write_op(
                    writer.out(),
                    &op.rows,
                    op.range.start(),
                    op.range.end(),
                    &mut |out, user| {
                        let wrote = list_item(out, ctx, missing, user, ctx.members.find(user));
                        complete &= wrote;
                        wrote
                    },
                );
            }
            writer.out().push(b']');
            if !complete {
                return full(ctx, *version, Reason::Items);
            }
            let steps: Vec<u32> = match sync.len() {
                0 => Vec::new(),
                n => vec![u32::try_from(n).unwrap_or(u32::MAX)],
            };
            write_tail(writer.out(), body, *version, Some(*base), Some(&steps));
            let payload = writer.finish();
            ctx.meter
                .charge((payload.len() as u64 / 64).saturating_add(16));
            Ok(Sent {
                target: found.target.clone(),
                payload,
                kind: Kind::Scroll,
            })
        }
    }
}

pub fn drive<P: Copy + Eq + Hash>(ctx: &mut Ctx<'_, P>, job: &mut Job<P>) -> Step<P> {
    let missing = core::mem::take(&mut job.missing);
    let step = match &mut job.work {
        Work::Page { ids, total } => {
            let needs = page_needs(ctx, &missing, ids);
            if !needs.is_empty() {
                job.missing = missing;
                return ask(job, needs);
            }
            let mut writer = PayloadWriter::with_capacity(page_capacity(ids));
            write_page_into(writer.out(), ids, *total, &mut |out, user| {
                page_item(out, ctx, &missing, user)
            });
            Step::Done(Done::Page(Page {
                total: *total,
                payload: writer.finish(),
            }))
        }
        Work::Sync {
            queue,
            sent,
            timer,
            skipped_absent,
        } => loop {
            let Some(item) = queue.pop_front() else {
                break Step::Done(Done::Sync(Rendered {
                    sent: core::mem::take(sent),
                    timer: *timer,
                    skipped_absent: *skipped_absent,
                }));
            };
            let dispatch = match item {
                Item::Legacy(dispatch) => dispatch,
                Item::Ordered(found) => {
                    match ordered_sent(ctx, &missing, &found) {
                        Ok(done) => sent.push(done),
                        Err(needs) => {
                            queue.push_front(Item::Ordered(found));
                            job.missing = missing;
                            return ask(job, needs);
                        }
                    }
                    if !queue.is_empty() && !ctx.budget.fits(ctx.meter.spent()) {
                        job.missing = missing;
                        return Step::Partial(core::mem::take(sent));
                    }
                    continue;
                }
            };
            let body = &dispatch.body;
            let ranges = ranges_of(body);
            let rows = body.ops.iter().map(|op| op.rows.len() as u64).sum::<u64>();
            let row_slots: Vec<Option<Slot>> =
                row_users(body).map(|user| ctx.members.find(user)).collect();
            let stamp = stamp(ctx.members, body, &row_slots);
            let kept: Option<Arc<[u64]>> = match ctx.held.enabled() {
                true => Some(Arc::from(stamp.as_slice())),
                false => None,
            };
            let produced = full_payload(ctx, &missing, body, &ranges, stamp, &row_slots, rows);
            match produced {
                Err(needs) => {
                    queue.push_front(Item::Legacy(dispatch));
                    job.missing = missing;
                    return ask(job, needs);
                }
                Ok(Full { payload, complete }) => {
                    let pids: &[P] = match &dispatch.target {
                        Target::Sessions(pids) => pids,
                        Target::Session(pid) => core::slice::from_ref(pid),
                    };
                    let target = match (&kept, complete, &dispatch.target) {
                        (Some(stamp), true, Target::Sessions(_)) => {
                            let digest = held::digest(payload.as_bytes());
                            let fresh = ctx.held.unchanged(pids, body.channel, stamp, digest);
                            ctx.held.record(&fresh, body.channel, stamp, digest);
                            Target::Sessions(fresh)
                        }
                        (Some(stamp), true, Target::Session(_)) => {
                            let digest = held::digest(payload.as_bytes());
                            ctx.held.record(pids, body.channel, stamp, digest);
                            dispatch.target
                        }
                        _ => {
                            ctx.held.forget_all(pids);
                            dispatch.target
                        }
                    };
                    let empty = matches!(&target, Target::Sessions(found) if found.is_empty());
                    if !empty {
                        sent.push(Sent {
                            target,
                            payload,
                            kind: Kind::Legacy,
                        });
                    }
                }
            }
            if !queue.is_empty() && !ctx.budget.fits(ctx.meter.spent()) {
                job.missing = missing;
                return Step::Partial(core::mem::take(sent));
            }
        },
    };
    ctx.fragments.trim();
    step
}

pub fn fill_units(items: &[EncodedItem]) -> u64 {
    items.iter().fold(0u64, |units, item| {
        let bytes = item.list.len().saturating_add(item.page.len()) as u64;
        units.saturating_add(bytes / 64).saturating_add(16)
    })
}

pub fn fill<P: Copy + Eq + Hash>(
    ctx: &mut Ctx<'_, P>,
    job: &mut Job<P>,
    items: Vec<EncodedItem>,
) -> Result<Step<P>, FillError> {
    if items.len() > MAX_FILL {
        return Err(FillError::TooMany);
    }
    let Some(mut asked) = job.asked.take() else {
        return Err(FillError::Busy);
    };
    ctx.meter.charge(fill_units(&items));
    for item in items {
        if !asked.remove(&item.user) {
            continue;
        }
        let slot = ctx.members.find(item.user);
        match slot {
            Some(slot) if !item.list.is_empty() => {
                ctx.fragments
                    .put(slot, revs(ctx.members, slot), item.list, item.page);
            }
            _ => {
                job.missing.insert(item.user);
            }
        }
    }
    job.missing.extend(asked);
    Ok(drive(ctx, job))
}
