// SPDX-License-Identifier: AGPL-3.0-or-later

use serde::Serialize;

use crate::qos::mode::Level;

pub const CLASS_MAX: u8 = 4;
pub const CLASS_GRACE_PERMILLE: [u32; CLASS_MAX as usize + 1] = [1_000, 1_000, 1_500, 2_000, 2_000];

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
pub struct LadderTimings {
    pub window_ms: u64,
    pub grace_camera_ms: u64,
    pub grace_screen_ms: u64,
    pub grace_native_screen_ms: u64,
    pub ack_settle_ms: u64,
    pub compliant_permille: u32,
    pub pace_permille: u32,
    pub police_permille: u32,
    pub gross_permille: u32,
    pub framerate_over_permille: u32,
    pub pause_drop_permille: u32,
    pub pace_windows: u32,
    pub shed_after_pace_windows: u32,
    pub thin_windows: u32,
    pub police_windows: u32,
    pub single_layer_police_windows: u32,
    pub pause_windows: u32,
    pub resolution_pause_windows: u32,
    pub revoke_windows: u32,
    pub disconnect_windows: u32,
    pub gross_windows: u32,
    pub leave_windows: u32,
    pub leave_pause_windows: u32,
    pub restore_layer_windows: u32,
    pub revoke_cooldown_ms: u64,
    pub revoke_cooldown_max_ms: u64,
    pub limits_dwell_ms: u64,
}

impl Default for LadderTimings {
    fn default() -> Self {
        Self {
            window_ms: 1_000,
            grace_camera_ms: 3_000,
            grace_screen_ms: 3_000,
            grace_native_screen_ms: 6_000,
            ack_settle_ms: 500,
            compliant_permille: 1_050,
            pace_permille: 1_150,
            police_permille: 1_500,
            gross_permille: 3_000,
            framerate_over_permille: 1_100,
            pause_drop_permille: 200,
            pace_windows: 3,
            shed_after_pace_windows: 5,
            thin_windows: 3,
            police_windows: 2,
            single_layer_police_windows: 10,
            pause_windows: 10,
            resolution_pause_windows: 5,
            revoke_windows: 10,
            disconnect_windows: 10,
            gross_windows: 2,
            leave_windows: 5,
            leave_pause_windows: 10,
            restore_layer_windows: 2,
            revoke_cooldown_ms: 60_000,
            revoke_cooldown_max_ms: 600_000,
            limits_dwell_ms: 10_000,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Cause {
    Load,
    Bitrate,
    Framerate,
    Layers,
    Resolution,
    Attested,
    Gross,
}

impl Cause {
    pub const ALL: [Self; 7] = [
        Self::Load,
        Self::Bitrate,
        Self::Framerate,
        Self::Layers,
        Self::Resolution,
        Self::Attested,
        Self::Gross,
    ];

    pub fn label(self) -> &'static str {
        match self {
            Self::Load => "load",
            Self::Bitrate => "bitrate",
            Self::Framerate => "framerate",
            Self::Layers => "layers",
            Self::Resolution => "resolution",
            Self::Attested => "attested",
            Self::Gross => "gross",
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Client {
    Negotiated,
    Legacy,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Kind {
    Camera,
    Screen,
    NativeScreen,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Window {
    pub ratio_permille: u32,
    pub framerate_permille: u32,
    pub droppable_frames: bool,
    pub resolution_over: bool,
    pub attested_over: bool,
    pub excess_layers: u8,
    pub dropped_permille: u32,
    pub sending: bool,
    pub load_paced: bool,
    pub told: bool,
}

impl Window {
    pub fn compliant(self, timings: &LadderTimings) -> bool {
        self.ratio_permille <= timings.compliant_permille
            && self.framerate_permille <= timings.framerate_over_permille
            && !self.resolution_over
            && !self.attested_over
            && self.excess_layers == 0
            && !self.load_paced
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Movement {
    Escalate,
    Relax,
    RestoreLayer,
    Reset,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
pub struct Transition {
    pub from: Level,
    pub to: Level,
    pub cause: Option<Cause>,
    pub movement: Movement,
    pub at_ms: u64,
    pub shed_layers: u8,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
struct Streaks {
    pace: u32,
    police: u32,
    thin: u32,
    paced_breach: u32,
    thin_over: u32,
    single_over: u32,
    dropped: u32,
    resolution: u32,
    paused_sending: u32,
    revoked_sending: u32,
    gross: u32,
    compliant: u32,
    restore: u32,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Ladder {
    kind: Kind,
    client: Client,
    class: u8,
    single_layer: bool,
    level: Level,
    cause: Option<Cause>,
    entered_ms: u64,
    grace_until_ms: u64,
    lowered_until_ms: u64,
    cooldown_until_ms: Option<u64>,
    shed_layers: u8,
    streaks: Streaks,
}

impl Ladder {
    pub fn new(kind: Kind, client: Client, class: u8, single_layer: bool) -> Self {
        Self {
            kind,
            client,
            class: class.min(CLASS_MAX),
            single_layer,
            level: Level::Inform,
            cause: None,
            entered_ms: 0,
            grace_until_ms: 0,
            lowered_until_ms: 0,
            cooldown_until_ms: None,
            shed_layers: 0,
            streaks: Streaks::default(),
        }
    }

    pub fn level(&self) -> Level {
        self.level
    }

    pub fn cause(&self) -> Option<Cause> {
        self.cause
    }

    pub fn shed_layers(&self) -> u8 {
        self.shed_layers
    }

    pub fn grace_until_ms(&self) -> u64 {
        self.grace_until_ms
    }

    pub fn in_grace(&self, now_ms: u64) -> bool {
        now_ms < self.grace_until_ms
    }

    pub fn set_class(&mut self, class: u8) {
        self.class = class.min(CLASS_MAX);
    }

    pub fn set_single_layer(&mut self, single_layer: bool) {
        self.single_layer = single_layer;
    }

    pub fn set_client(&mut self, client: Client) {
        self.client = client;
    }

    pub fn grace_ms(&self, timings: &LadderTimings) -> u64 {
        let base = match self.kind {
            Kind::Camera => timings.grace_camera_ms,
            Kind::Screen => timings.grace_screen_ms,
            Kind::NativeScreen => timings.grace_native_screen_ms,
        };
        base * u64::from(CLASS_GRACE_PERMILLE[usize::from(self.class)]) / 1_000
    }

    pub fn policy_changed(
        &mut self,
        now_ms: u64,
        rose: bool,
        lowered: bool,
        timings: &LadderTimings,
    ) -> Option<Transition> {
        if lowered {
            self.grace_until_ms = now_ms + self.grace_ms(timings);
            self.lowered_until_ms = self.grace_until_ms;
        }
        if !rose || self.level == Level::Disconnect {
            return None;
        }
        let from = self.level;
        self.level = Level::Inform;
        self.cause = None;
        self.entered_ms = now_ms;
        self.shed_layers = 0;
        self.cooldown_until_ms = None;
        self.streaks = Streaks::default();
        (from != Level::Inform).then_some(Transition {
            from,
            to: Level::Inform,
            cause: None,
            movement: Movement::Reset,
            at_ms: now_ms,
            shed_layers: 0,
        })
    }

    pub fn acked(&mut self, now_ms: u64, timings: &LadderTimings) {
        let settled = now_ms + timings.ack_settle_ms;
        if settled < self.grace_until_ms {
            self.grace_until_ms = settled;
        }
    }

    pub fn revoked(&mut self, now_ms: u64, cooldown_ms: u64) {
        self.cooldown_until_ms = Some(now_ms + cooldown_ms);
    }

    pub fn cooldown_until_ms(&self) -> Option<u64> {
        self.cooldown_until_ms
    }

    pub fn rejoined(&mut self, now_ms: u64) {
        self.restart(now_ms);
    }

    pub fn enforced(&mut self, now_ms: u64, timings: &LadderTimings) {
        self.restart(now_ms);
        self.grace_until_ms = now_ms + self.grace_ms(timings);
        self.lowered_until_ms = self.grace_until_ms;
    }

    fn restart(&mut self, now_ms: u64) {
        self.level = Level::Inform;
        self.cause = None;
        self.entered_ms = now_ms;
        self.shed_layers = 0;
        self.cooldown_until_ms = None;
        self.grace_until_ms = 0;
        self.lowered_until_ms = 0;
        self.streaks = Streaks::default();
    }

    pub fn clear(&mut self, now_ms: u64) -> Option<Transition> {
        if self.level == Level::Disconnect {
            return None;
        }
        let from = self.level;
        self.restart(now_ms);
        (from != Level::Inform).then_some(Transition {
            from,
            to: Level::Inform,
            cause: None,
            movement: Movement::Reset,
            at_ms: now_ms,
            shed_layers: 0,
        })
    }

    fn cap(&self, cause: Cause, told: bool) -> Level {
        let cap = match cause {
            Cause::Load | Cause::Attested => Level::Shed,
            Cause::Resolution => Level::Pause,
            Cause::Bitrate | Cause::Framerate | Cause::Layers | Cause::Gross => Level::Disconnect,
        };
        let cap = if self.client == Client::Legacy && !told {
            cap.min(Level::Police)
        } else {
            cap
        };
        if self.single_layer && cause == Cause::Attested {
            Level::Inform
        } else {
            cap
        }
    }

    pub fn window(
        &mut self,
        now_ms: u64,
        window: Window,
        frozen: bool,
        timings: &LadderTimings,
    ) -> Option<Transition> {
        if self.level == Level::Disconnect {
            return None;
        }
        let compliant = self.compliant_at_level(window, timings);
        let started = now_ms.saturating_sub(timings.window_ms);
        let evidence = started >= self.grace_until_ms;
        self.track(window, evidence, started >= self.lowered_until_ms, timings);
        self.streaks.compliant = if compliant {
            self.streaks.compliant + 1
        } else {
            0
        };
        if let Some(transition) = self.relax(now_ms, window, compliant, timings) {
            return Some(transition);
        }
        if frozen {
            return None;
        }
        let (next, cause) = self.next(now_ms, window, timings)?;
        Some(self.escalate(now_ms, next, cause, window))
    }

    fn compliant_at_level(&self, window: Window, timings: &LadderTimings) -> bool {
        match self.level {
            Level::Pause => {
                !window.sending
                    || (window.ratio_permille <= timings.compliant_permille
                        && !window.resolution_over
                        && !window.attested_over)
            }
            Level::Revoke => !window.sending,
            _ => window.compliant(timings),
        }
    }

    fn track(&mut self, window: Window, evidence: bool, settled: bool, timings: &LadderTimings) {
        let bump = |streak: &mut u32, active: bool| {
            *streak = if active && evidence { *streak + 1 } else { 0 }
        };
        let streaks = &mut self.streaks;
        bump(
            &mut streaks.pace,
            window.ratio_permille > timings.pace_permille,
        );
        bump(
            &mut streaks.police,
            window.ratio_permille > timings.police_permille,
        );
        bump(
            &mut streaks.thin,
            window.framerate_permille > timings.framerate_over_permille && window.droppable_frames,
        );
        bump(
            &mut streaks.paced_breach,
            self.level == Level::Pace && window.ratio_permille > timings.pace_permille,
        );
        bump(
            &mut streaks.thin_over,
            self.level == Level::Thin
                && (window.framerate_permille > timings.framerate_over_permille
                    || window.ratio_permille > timings.pace_permille),
        );
        bump(
            &mut streaks.single_over,
            self.single_layer && window.ratio_permille > timings.pace_permille,
        );
        bump(
            &mut streaks.dropped,
            self.level == Level::Police && window.dropped_permille > timings.pause_drop_permille,
        );
        bump(&mut streaks.resolution, window.resolution_over);
        bump(
            &mut streaks.paused_sending,
            self.level == Level::Pause
                && window.sending
                && window.ratio_permille > timings.compliant_permille,
        );
        bump(
            &mut streaks.revoked_sending,
            self.level == Level::Revoke && window.sending,
        );
        bump(
            &mut streaks.gross,
            settled && window.ratio_permille > timings.gross_permille,
        );
    }

    fn relax(
        &mut self,
        now_ms: u64,
        window: Window,
        compliant: bool,
        timings: &LadderTimings,
    ) -> Option<Transition> {
        let from = self.level;
        let to = match self.level {
            Level::Inform | Level::Disconnect => return None,
            Level::Revoke => {
                if self.cooldown_until_ms.is_some_and(|until| now_ms >= until) && !window.sending {
                    Level::Inform
                } else {
                    return None;
                }
            }
            Level::Pause => {
                if self.streaks.compliant >= timings.leave_pause_windows {
                    Level::Police
                } else {
                    return None;
                }
            }
            Level::Shed => {
                if !compliant || self.streaks.compliant < timings.leave_windows {
                    self.streaks.restore = 0;
                    return None;
                }
                self.streaks.restore += 1;
                if self.streaks.restore < timings.restore_layer_windows {
                    return None;
                }
                self.streaks.restore = 0;
                self.shed_layers = self.shed_layers.saturating_sub(1);
                if self.shed_layers > 0 {
                    return Some(Transition {
                        from,
                        to: from,
                        cause: self.cause,
                        movement: Movement::RestoreLayer,
                        at_ms: now_ms,
                        shed_layers: self.shed_layers,
                    });
                }
                Level::Inform
            }
            Level::Pace | Level::Thin | Level::Police => {
                if self.streaks.compliant >= timings.leave_windows {
                    Level::Inform
                } else {
                    return None;
                }
            }
        };
        let cause = self.cause;
        self.level = to;
        self.entered_ms = now_ms;
        self.streaks.compliant = 0;
        if to == Level::Inform {
            self.cause = None;
            self.shed_layers = 0;
            self.cooldown_until_ms = None;
        }
        Some(Transition {
            from,
            to,
            cause,
            movement: Movement::Relax,
            at_ms: now_ms,
            shed_layers: self.shed_layers,
        })
    }

    fn next(&self, now_ms: u64, window: Window, timings: &LadderTimings) -> Option<(Level, Cause)> {
        let streaks = &self.streaks;
        let grace_over = !self.in_grace(now_ms);
        let mut candidates: Vec<(Level, Cause)> = Vec::new();
        if window.load_paced {
            candidates.push((Level::Pace, Cause::Load));
        }
        if grace_over {
            if streaks.gross >= timings.gross_windows {
                candidates.push((Level::Disconnect, Cause::Gross));
            }
            if streaks.pace >= timings.pace_windows {
                candidates.push((Level::Pace, Cause::Bitrate));
            }
            if streaks.paced_breach >= timings.shed_after_pace_windows {
                candidates.push((Level::Shed, Cause::Bitrate));
            }
            if streaks.police >= timings.police_windows {
                candidates.push((Level::Police, Cause::Bitrate));
            }
            if self.single_layer && streaks.single_over >= timings.single_layer_police_windows {
                candidates.push((Level::Police, Cause::Bitrate));
            }
            if window.excess_layers > 0 {
                candidates.push((Level::Shed, Cause::Layers));
            }
            if window.resolution_over {
                if self.single_layer {
                    if streaks.resolution > timings.resolution_pause_windows {
                        candidates.push((Level::Pause, Cause::Resolution));
                    }
                } else {
                    candidates.push((Level::Shed, Cause::Resolution));
                }
            }
            if window.attested_over {
                candidates.push((Level::Shed, Cause::Attested));
            }
            if streaks.thin >= timings.thin_windows {
                candidates.push((Level::Thin, Cause::Framerate));
            }
            if self.level == Level::Thin && streaks.thin_over >= timings.thin_windows {
                candidates.push((Level::Police, self.cause.unwrap_or(Cause::Framerate)));
            }
            if streaks.dropped >= timings.pause_windows {
                candidates.push((Level::Pause, self.cause.unwrap_or(Cause::Bitrate)));
            }
        }
        if streaks.paused_sending >= timings.revoke_windows {
            candidates.push((Level::Revoke, self.cause.unwrap_or(Cause::Bitrate)));
        }
        if self.level == Level::Revoke && streaks.revoked_sending >= timings.disconnect_windows {
            candidates.push((Level::Disconnect, self.cause.unwrap_or(Cause::Bitrate)));
        }
        let capped: Vec<(Level, Cause)> = candidates
            .into_iter()
            .filter(|(level, _)| !(self.single_layer && *level == Level::Shed))
            .filter(|(level, cause)| *level <= self.cap(*cause, window.told))
            .filter(|(level, _)| *level > self.level)
            .collect();
        let skip = capped.iter().copied().find(|(level, cause)| {
            *cause == Cause::Gross && *level == Level::Disconnect
                || *cause == Cause::Resolution && *level == Level::Pause && self.single_layer
        });
        if skip.is_some() {
            return skip;
        }
        let (level, cause) = capped
            .into_iter()
            .min_by_key(|(level, cause)| (*level, *cause))?;
        if self.level == Level::Inform && level > Level::Pace && cause == Cause::Bitrate {
            return Some((Level::Pace, cause));
        }
        Some((level, cause))
    }

    fn escalate(&mut self, now_ms: u64, next: Level, cause: Cause, window: Window) -> Transition {
        let from = self.level;
        self.level = next;
        self.cause = Some(cause);
        self.entered_ms = now_ms;
        self.streaks.compliant = 0;
        self.streaks.restore = 0;
        if next == Level::Shed {
            self.shed_layers = self.shed_layers.max(window.excess_layers.max(1));
        }
        Transition {
            from,
            to: next,
            cause: Some(cause),
            movement: Movement::Escalate,
            at_ms: now_ms,
            shed_layers: self.shed_layers,
        }
    }
}
