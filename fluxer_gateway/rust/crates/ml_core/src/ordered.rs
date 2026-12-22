// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeMap;

use smallvec::SmallVec;

use crate::core::{Group as Head, Row};
use crate::ids::{ClassId, UserId};
use crate::ranges::Ranges;
use crate::sections::Label;

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Why {
    Content,
    Fill,
    Count,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Op {
    Insert(u32, Row),
    Delete(u32),
    Update(u32, Row, Why),
}

impl Op {
    pub fn index(self) -> u32 {
        match self {
            Op::Insert(at, _) | Op::Delete(at) | Op::Update(at, _, _) => at,
        }
    }

    pub fn row(self) -> Option<Row> {
        match self {
            Op::Insert(_, row) | Op::Update(_, row, _) => Some(row),
            Op::Delete(_) => None,
        }
    }

    pub fn member(self) -> Option<UserId> {
        match self.row() {
            Some(Row::Member(user)) => Some(user),
            _ => None,
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Global {
    Insert(u32, Row),
    Delete(u32),
}

impl Global {
    pub fn index(self) -> u32 {
        match self {
            Global::Insert(at, _) | Global::Delete(at) => at,
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Reason {
    Subscribe,
    View,
    Barrier,
    Size,
    Check,
    Items,
    Evicted,
}

pub type Window = Vec<(u32, Row)>;

pub fn contains(ranges: &Ranges, index: u32) -> bool {
    ranges
        .iter()
        .any(|range| range.start() <= index && index <= range.end())
}

pub fn last_end(ranges: &Ranges) -> u32 {
    ranges.iter().map(|range| range.end()).max().unwrap_or(0)
}

fn locate(window: &Window, index: u32) -> Result<usize, usize> {
    window.binary_search_by_key(&index, |(at, _)| *at)
}

pub fn apply_op(window: &mut Window, op: Op) {
    match op {
        Op::Insert(at, row) => {
            let from = window.partition_point(|(i, _)| *i < at);
            for cell in window.iter_mut().skip(from) {
                cell.0 = cell.0.saturating_add(1);
            }
            window.insert(from, (at, row));
        }
        Op::Delete(at) => {
            let from = window.partition_point(|(i, _)| *i < at);
            if window.get(from).is_some_and(|(i, _)| *i == at) {
                window.remove(from);
            }
            for cell in window.iter_mut().skip(from) {
                cell.0 = cell.0.saturating_sub(1);
            }
        }
        Op::Update(at, row, _) => match locate(window, at) {
            Ok(found) => {
                if let Some(cell) = window.get_mut(found) {
                    cell.1 = row;
                }
            }
            Err(slot) => window.insert(slot, (at, row)),
        },
    }
}

pub fn prune(window: &mut Window, ranges: &Ranges) {
    window.retain(|(at, _)| contains(ranges, *at));
}

pub fn apply_steps(window: &mut Window, ops: &[Op], steps: &[u32], ranges: &Ranges) -> bool {
    let mut rest = ops;
    for count in steps {
        let take = *count as usize;
        if take == 0 || take > rest.len() {
            return false;
        }
        let (step, tail) = rest.split_at(take);
        for op in step {
            if !contains(ranges, op.index()) {
                return false;
            }
            apply_op(window, *op);
        }
        prune(window, ranges);
        rest = tail;
    }
    rest.is_empty()
}

pub fn finish(window: &mut Window, len: u32) {
    window.retain(|(at, _)| *at < len);
}

pub fn list_len(groups: &[Head]) -> u32 {
    groups.iter().fold(0u32, |len, group| {
        len.saturating_add(group.count).saturating_add(1)
    })
}

const FNV_OFFSET: u32 = 0x811c_9dc5;

const FNV_PRIME: u32 = 0x0100_0193;

fn fnv(hash: u32, bytes: &[u8]) -> u32 {
    bytes
        .iter()
        .fold(hash, |h, b| (h ^ u32::from(*b)).wrapping_mul(FNV_PRIME))
}

fn fnv_int(hash: u32, value: u64) -> u32 {
    let mut buf = [0u8; 20];
    let mut at = buf.len();
    let mut rest = value;
    while let Some(next) = at.checked_sub(1) {
        at = next;
        if let Some(cell) = buf.get_mut(at) {
            *cell = b'0'.wrapping_add((rest % 10) as u8);
        }
        rest /= 10;
        if rest == 0 {
            break;
        }
    }
    fnv(hash, buf.get(at..).unwrap_or_default())
}

pub fn digest<'a>(rows: impl Iterator<Item = &'a Row>) -> u32 {
    rows.fold(FNV_OFFSET, |hash, row| {
        let hash = match row {
            Row::Group(group) => {
                let hash = fnv(hash, b"g");
                let hash = match group.label {
                    Label::Role(id) => fnv_int(hash, id.get()),
                    Label::Online => fnv(hash, b"online"),
                    Label::Offline => fnv(hash, b"offline"),
                };
                fnv_int(fnv(hash, b":"), u64::from(group.count))
            }
            Row::Member(user) => fnv_int(fnv(hash, b"m"), user.get()),
        };
        fnv(hash, b",")
    })
}

pub fn members_of(window: &Window) -> u32 {
    window
        .iter()
        .filter(|(_, row)| matches!(row, Row::Member(_)))
        .count() as u32
}

pub fn over_cap(ops: usize, items: u32, window: &Window) -> bool {
    let rows = window.len();
    let members = members_of(window);
    (items > 0 && items >= members) || ops > rows.saturating_mul(2).saturating_add(4)
}

pub fn item_count(ops: &[Op]) -> u32 {
    ops.iter().filter(|op| op.member().is_some()).count() as u32
}

pub fn coalesce(log: &mut Vec<Op>, steps: &mut Vec<u32>) {
    let mut later: Vec<UserId> = Vec::new();
    let mut keep = vec![true; log.len()];
    for (at, op) in log.iter().enumerate().rev() {
        let Some(user) = op.member() else {
            continue;
        };
        if matches!(op, Op::Update(_, _, Why::Content))
            && later.contains(&user)
            && let Some(flag) = keep.get_mut(at)
        {
            *flag = false;
        }
        if !later.contains(&user) {
            later.push(user);
        }
    }
    let mut out_ops: Vec<Op> = Vec::with_capacity(log.len());
    let mut out_steps: Vec<u32> = Vec::with_capacity(steps.len());
    let mut run: Vec<(u32, Row)> = Vec::new();
    let mut at = 0usize;
    for count in steps.iter() {
        let take = *count as usize;
        let end = at.saturating_add(take).min(log.len());
        let kept: SmallVec<[Op; 8]> = log
            .get(at..end)
            .unwrap_or_default()
            .iter()
            .zip(keep.get(at..end).unwrap_or_default())
            .filter(|(_, flag)| **flag)
            .map(|(op, _)| *op)
            .collect();
        at = end;
        if kept.is_empty() {
            continue;
        }
        let counts_only = kept
            .iter()
            .all(|op| matches!(op, Op::Update(_, _, Why::Count)));
        if counts_only {
            for op in kept {
                if let Op::Update(index, row, _) = op {
                    match run.iter_mut().find(|(i, _)| *i == index) {
                        Some(cell) => cell.1 = row,
                        None => run.push((index, row)),
                    }
                }
            }
            continue;
        }
        flush_run(&mut run, &mut out_ops, &mut out_steps);
        out_steps.push(kept.len() as u32);
        out_ops.extend(kept);
    }
    flush_run(&mut run, &mut out_ops, &mut out_steps);
    *log = out_ops;
    *steps = out_steps;
}

fn flush_run(run: &mut Vec<(u32, Row)>, ops: &mut Vec<Op>, steps: &mut Vec<u32>) {
    if run.is_empty() {
        return;
    }
    run.sort_by_key(|(index, _)| *index);
    steps.push(run.len() as u32);
    ops.extend(
        run.drain(..)
            .map(|(index, row)| Op::Update(index, row, Why::Count)),
    );
}

pub fn counts_only(log: &[Op]) -> bool {
    !log.is_empty()
        && log
            .iter()
            .all(|op| matches!(op, Op::Update(_, _, Why::Count)))
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Edit<'a> {
    pub ops: &'a [Global],
    pub lo: u32,
    pub heads: &'a [Head],
    pub len: u32,
    pub member: Option<UserId>,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Cell {
    Known(Row),
    Placed(usize, Option<Row>),
}

fn range_unmoved(ops: &[Global], start: u32, end: u32) -> bool {
    let mut net = 0i64;
    for op in ops {
        let at = op.index();
        if at > end {
            continue;
        }
        if at >= start {
            return false;
        }
        net = match op {
            Global::Insert(..) => net.saturating_add(1),
            Global::Delete(_) => net.saturating_sub(1),
        };
    }
    net == 0
}

fn shift_from(cells: &mut [(u32, Cell)], at: u32, up: bool) {
    for cell in cells.iter_mut().filter(|(i, _)| *i >= at) {
        cell.0 = match up {
            true => cell.0.saturating_add(1),
            false => cell.0.saturating_sub(1),
        };
    }
}

pub fn record<P>(
    group: &mut OrderedGroup<P>,
    ranges: &Ranges,
    edit: &Edit<'_>,
    row_at: &mut dyn FnMut(u32) -> Option<Row>,
) -> usize {
    if group.reset.is_some() && group.synced.is_empty() {
        return 0;
    }
    let edge = last_end(ranges);
    if edit.lo > edge {
        return 0;
    }
    let mut cells: Vec<(u32, Cell)> = group
        .cur
        .iter()
        .map(|(at, row)| (*at, Cell::Known(*row)))
        .collect();
    let mut ops: Vec<Op> = Vec::new();
    let mut placed_member = false;
    let still = ranges
        .iter()
        .all(|range| range_unmoved(edit.ops, range.start(), range.end()));
    if !still {
        for global in edit.ops {
            let at = global.index();
            let Some(range) = ranges.iter().find(|range| range.end() >= at) else {
                continue;
            };
            let to = at.max(range.start());
            match global {
                Global::Insert(_, row) => {
                    let guess = (at >= range.start()).then_some(*row);
                    if guess.is_some()
                        && matches!(row, Row::Member(user) if Some(*user) == edit.member)
                    {
                        placed_member = true;
                    }
                    shift_from(&mut cells, to, true);
                    let slot = cells.partition_point(|(i, _)| *i < to);
                    cells.insert(slot, (to, Cell::Placed(ops.len(), guess)));
                    ops.push(Op::Insert(to, *row));
                }
                Global::Delete(_) => {
                    let slot = cells.partition_point(|(i, _)| *i < to);
                    if cells.get(slot).is_some_and(|(i, _)| *i == to) {
                        cells.remove(slot);
                    }
                    shift_from(&mut cells, to, false);
                    ops.push(Op::Delete(to));
                }
            }
        }
        let mut dropped: Vec<(usize, Option<Row>, u32)> = Vec::new();
        cells.retain(|(at, cell)| {
            let inside = contains(ranges, *at);
            if !inside && let Cell::Placed(op, guess) = cell {
                dropped.push((*op, *guess, *at));
            }
            inside
        });
        for (op, guess, at) in dropped {
            let row = guess
                .or_else(|| row_at(at.min(edit.len.saturating_sub(1))))
                .or_else(|| edit.heads.first().map(|head| Row::Group(*head)));
            if let (Some(row), Some(Op::Insert(index, _))) = (row, ops.get(op).copied())
                && let Some(slot) = ops.get_mut(op)
            {
                *slot = Op::Insert(index, row);
            }
        }
    }
    let mut beyond: Vec<u32> = cells
        .iter()
        .filter(|(at, _)| *at >= edit.len)
        .map(|(at, _)| *at)
        .collect();
    beyond.sort_unstable_by(|a, b| b.cmp(a));
    for at in beyond {
        let slot = cells.partition_point(|(i, _)| *i < at);
        if cells.get(slot).is_some_and(|(i, _)| *i == at) {
            cells.remove(slot);
        }
        ops.push(Op::Delete(at));
    }
    let mut next: Window = Vec::with_capacity(cells.len().saturating_add(2));
    let mut updates: Vec<Op> = Vec::new();
    let mut walk = cells.iter().peekable();
    for range in ranges.iter() {
        if range.start() >= edit.len {
            break;
        }
        let end = range.end().min(edit.len.saturating_sub(1));
        let mut at = range.start();
        while at <= end {
            while walk.peek().is_some_and(|(i, _)| *i < at) {
                walk.next();
            }
            let here = walk.peek().filter(|(i, _)| *i == at).map(|(_, cell)| *cell);
            let row = match here {
                None => row_at(at).inspect(|row| updates.push(Op::Update(at, *row, Why::Fill))),
                Some(Cell::Placed(op, guess)) => {
                    let row = guess.or_else(|| row_at(at));
                    if let (Some(row), Some(Op::Insert(index, _))) = (row, ops.get(op).copied())
                        && let Some(slot) = ops.get_mut(op)
                    {
                        *slot = Op::Insert(index, row);
                    }
                    row
                }
                Some(Cell::Known(Row::Group(head))) => {
                    match edit.heads.iter().find(|found| found.label == head.label) {
                        Some(found) if found.count == head.count => Some(Row::Group(head)),
                        Some(found) => {
                            let row = Row::Group(*found);
                            updates.push(Op::Update(at, row, Why::Count));
                            Some(row)
                        }
                        None => {
                            row_at(at).inspect(|row| updates.push(Op::Update(at, *row, Why::Fill)))
                        }
                    }
                }
                Some(Cell::Known(Row::Member(user))) => {
                    if Some(user) == edit.member && !placed_member {
                        updates.push(Op::Update(at, Row::Member(user), Why::Content));
                    }
                    Some(Row::Member(user))
                }
            };
            if let Some(row) = row {
                next.push((at, row));
            }
            at = match at.checked_add(1) {
                Some(n) => n,
                None => break,
            };
        }
    }
    ops.extend(updates);
    if ops.is_empty() {
        return 0;
    }
    let added = ops.len();
    group.items = group.items.saturating_add(item_count(&ops));
    group.steps.push(added as u32);
    group.log.extend(ops);
    group.cur = next;
    if over_cap(group.log.len(), group.items, &group.cur) {
        group.log.clear();
        group.steps.clear();
        group.items = 0;
        group.reset = Some(Reason::Size);
        group.synced.clear();
    }
    added
}

#[derive(Clone, Debug)]
pub struct OrderedGroup<P> {
    pub version: u64,
    pub rows: Window,
    pub cur: Window,
    pub log: Vec<Op>,
    pub steps: Vec<u32>,
    pub items: u32,
    pub reset: Option<Reason>,
    pub synced: Vec<P>,
    pub used: u64,
    pub users: Vec<UserId>,
    pub pids: Vec<P>,
}

impl<P: Copy + Ord> OrderedGroup<P> {
    pub fn fresh(reason: Reason) -> OrderedGroup<P> {
        OrderedGroup {
            version: 0,
            rows: Vec::new(),
            cur: Vec::new(),
            log: Vec::new(),
            steps: Vec::new(),
            items: 0,
            reset: Some(reason),
            synced: Vec::new(),
            used: 0,
            users: Vec::new(),
            pids: Vec::new(),
        }
    }

    pub fn dirty(&self) -> bool {
        self.reset.is_some() || !self.log.is_empty()
    }

    pub fn is_synced(&self, pid: &P) -> bool {
        self.synced.binary_search(pid).is_ok()
    }

    pub fn add_synced(&mut self, pid: P) {
        if let Err(at) = self.synced.binary_search(&pid) {
            self.synced.insert(at, pid);
        }
    }

    pub fn add_pid(&mut self, pid: P) {
        if let Err(at) = self.pids.binary_search(&pid) {
            self.pids.insert(at, pid);
        }
    }

    pub fn restart(&mut self, version: u64, window: Window) {
        self.version = version;
        self.users.clear();
        self.users
            .extend(window.iter().filter_map(|(_, row)| match row {
                Row::Member(user) => Some(*user),
                Row::Group(_) => None,
            }));
        self.users.sort_unstable();
        self.cur.clone_from(&window);
        self.rows = window;
        self.log.clear();
        self.steps.clear();
        self.items = 0;
    }

    pub fn settle(&mut self, version: u64, window: Window) {
        self.restart(version, window);
        self.reset = None;
        self.synced.clear();
    }

    pub fn showing(&self, user: UserId) -> bool {
        self.users.binary_search(&user).is_ok()
            || self.log.iter().any(|op| op.member() == Some(user))
    }

    pub fn bytes(&self) -> usize {
        let window = core::mem::size_of::<(u32, Row)>();
        [
            core::mem::size_of::<OrderedGroup<P>>(),
            core::mem::size_of::<(ClassId, Ranges)>(),
            self.rows.capacity().saturating_mul(window),
            self.cur.capacity().saturating_mul(window),
            self.log
                .capacity()
                .saturating_mul(core::mem::size_of::<Op>()),
            self.steps.capacity().saturating_mul(4),
            self.synced
                .capacity()
                .saturating_add(self.pids.capacity())
                .saturating_mul(core::mem::size_of::<P>()),
            self.users
                .capacity()
                .saturating_mul(core::mem::size_of::<UserId>()),
        ]
        .into_iter()
        .fold(0usize, usize::saturating_add)
    }
}

#[derive(Clone, Debug)]
pub struct Ordered<P> {
    seq: u64,
    tick: u64,
    budget: usize,
    groups: BTreeMap<(ClassId, Ranges), OrderedGroup<P>>,
    lost: Vec<(ClassId, Reason)>,
    evictions: u64,
}

impl<P: Copy + Ord> Ordered<P> {
    pub fn new(epoch: u64, budget: usize) -> Ordered<P> {
        Ordered {
            seq: epoch,
            tick: 0,
            budget,
            groups: BTreeMap::new(),
            lost: Vec::new(),
            evictions: 0,
        }
    }

    pub fn is_empty(&self) -> bool {
        self.groups.is_empty() && self.lost.is_empty()
    }

    pub fn len(&self) -> usize {
        self.groups.len()
    }

    pub fn clear(&mut self) {
        self.groups.clear();
        self.lost.clear();
    }

    pub fn mark_lost(&mut self, class: ClassId, reason: Reason) {
        if !self.lost.iter().any(|(found, _)| *found == class) {
            self.lost.push((class, reason));
        }
    }

    pub fn lost_classes(&self) -> Vec<ClassId> {
        self.lost.iter().map(|(class, _)| *class).collect()
    }

    pub fn take_lost(&mut self, class: ClassId) -> Option<Reason> {
        let at = self.lost.iter().position(|(found, _)| *found == class)?;
        Some(self.lost.swap_remove(at).1)
    }

    pub fn retain_classes(&mut self, mut keep: impl FnMut(ClassId) -> bool) {
        self.groups.retain(|(class, _), _| keep(*class));
        self.lost.retain(|(class, _)| keep(*class));
    }

    pub fn next_version(&mut self) -> u64 {
        self.seq = self.seq.saturating_add(1);
        self.seq
    }

    pub fn touch(&mut self) -> u64 {
        self.tick = self.tick.saturating_add(1);
        self.tick
    }

    pub fn evictions(&self) -> u64 {
        self.evictions
    }

    pub fn get(&self, key: &(ClassId, Ranges)) -> Option<&OrderedGroup<P>> {
        self.groups.get(key)
    }

    pub fn get_mut(&mut self, key: &(ClassId, Ranges)) -> Option<&mut OrderedGroup<P>> {
        self.groups.get_mut(key)
    }

    pub fn entry(&mut self, key: (ClassId, Ranges), reason: Reason) -> &mut OrderedGroup<P> {
        self.groups
            .entry(key)
            .or_insert_with(|| OrderedGroup::fresh(reason))
    }

    pub fn remove(&mut self, key: &(ClassId, Ranges)) {
        self.groups.remove(key);
    }

    pub fn classes(&self) -> SmallVec<[ClassId; 4]> {
        let mut out: SmallVec<[ClassId; 4]> = SmallVec::new();
        for ((class, _), group) in &self.groups {
            if (group.reset.is_none() || !group.synced.is_empty()) && out.last() != Some(class) {
                out.push(*class);
            }
        }
        out
    }

    pub fn of_class(
        &mut self,
        class: ClassId,
    ) -> impl Iterator<Item = (&Ranges, &mut OrderedGroup<P>)> {
        self.groups
            .iter_mut()
            .filter(move |((c, _), _)| *c == class)
            .map(|((_, ranges), group)| (ranges, group))
    }

    pub fn ranges(&self) -> impl Iterator<Item = &Ranges> {
        self.groups.keys().map(|(_, ranges)| ranges)
    }

    pub fn keys_of(&self, class: ClassId) -> Vec<Ranges> {
        self.groups
            .keys()
            .filter(|(c, _)| *c == class)
            .map(|(_, ranges)| ranges.clone())
            .collect()
    }

    pub fn dirty_classes(&self) -> SmallVec<[ClassId; 4]> {
        let mut out: SmallVec<[ClassId; 4]> = SmallVec::new();
        for ((class, _), group) in &self.groups {
            if group.dirty() && out.last() != Some(class) {
                out.push(*class);
            }
        }
        out
    }

    pub fn class_dirty(&self, class: ClassId) -> bool {
        self.groups
            .iter()
            .any(|((c, _), group)| *c == class && group.dirty())
    }

    pub fn reset(&mut self, class: Option<ClassId>, reason: Reason) {
        for ((c, _), group) in self.groups.iter_mut() {
            if class.is_none_or(|wanted| wanted == *c) {
                group.log.clear();
                group.steps.clear();
                group.items = 0;
                group.synced.clear();
                group.reset = Some(reason);
            }
        }
    }

    pub fn showing(&self, user: UserId, out: &mut Vec<P>) {
        for group in self.groups.values() {
            if group.showing(user) {
                out.extend(group.pids.iter().copied());
            }
        }
    }

    pub fn bytes(&self) -> usize {
        self.groups
            .values()
            .map(OrderedGroup::bytes)
            .fold(0usize, usize::saturating_add)
    }

    pub fn trim(&mut self) {
        let mut bytes = self.bytes();
        while bytes > self.budget {
            let Some(oldest) = self
                .groups
                .iter()
                .min_by_key(|(_, group)| group.used)
                .map(|(key, _)| key.clone())
            else {
                break;
            };
            if let Some(gone) = self.groups.remove(&oldest) {
                bytes = bytes.saturating_sub(gone.bytes());
                self.evictions = self.evictions.saturating_add(1);
                self.mark_lost(oldest.0, Reason::Evicted);
            }
        }
    }
}
