// SPDX-License-Identifier: AGPL-3.0-or-later

pub const FREEZE_WINDOW_FRAMES: usize = 30;

pub const FREEZE_MIN_FRAMES: usize = 5;

pub const FREEZE_MIN_INCREASE_MICROS: u64 = 150_000;

pub const PAUSE_MIN_MICROS: u64 = 5_000_000;

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct VideoRenderStats {
    pub frames_rendered: u64,
    pub freeze_count: u64,
    pub freeze_micros: u64,
    pub pause_count: u64,
    pub pause_micros: u64,
    pub inter_frame_delay_micros: u64,
    pub squared_inter_frame_delay_micros: u128,
    pub frames_decoded: u64,
    pub decode_micros: u64,
}

impl VideoRenderStats {
    #[must_use]
    pub fn harmonic_fps(&self) -> Option<f64> {
        if self.squared_inter_frame_delay_micros == 0 {
            return None;
        }
        Some(
            self.inter_frame_delay_micros as f64 * 1e6
                / self.squared_inter_frame_delay_micros as f64,
        )
    }
}

#[derive(Debug, Clone)]
pub struct VideoRenderMeter {
    stats: VideoRenderStats,
    last_render_micros: Option<u64>,
    last_activity_micros: Option<u64>,
    last_receive_micros: Option<u64>,
    inactive: bool,
    open_freeze_micros: Option<u64>,
    window: [u64; FREEZE_WINDOW_FRAMES],
    window_len: usize,
    window_next: usize,
    window_sum: u64,
}

impl Default for VideoRenderMeter {
    fn default() -> Self {
        Self::new()
    }
}

impl VideoRenderMeter {
    #[must_use]
    pub fn new() -> Self {
        Self {
            stats: VideoRenderStats::default(),
            last_render_micros: None,
            last_activity_micros: None,
            last_receive_micros: None,
            inactive: false,
            open_freeze_micros: None,
            window: [0; FREEZE_WINDOW_FRAMES],
            window_len: 0,
            window_next: 0,
            window_sum: 0,
        }
    }

    #[must_use]
    pub fn stats(&self) -> VideoRenderStats {
        self.stats
    }

    pub fn received(&mut self, now_micros: u64) {
        self.note_inactivity(now_micros);
        self.last_activity_micros = self.last_activity_micros.max(Some(now_micros));
        self.last_receive_micros = self.last_receive_micros.max(Some(now_micros));
    }

    pub fn observe(&mut self, now_micros: u64) {
        let Some(last) = self.last_render_micros else {
            return;
        };
        self.note_inactivity(now_micros);
        let receiving = self
            .last_receive_micros
            .is_some_and(|receive| receive > last);
        if self.inactive || !receiving {
            return;
        }
        let elapsed = now_micros.saturating_sub(last);
        match self.open_freeze_micros {
            None => {
                if !self.is_freeze(elapsed) {
                    return;
                }
                self.stats.freeze_count += 1;
                self.stats.freeze_micros += elapsed;
                self.open_freeze_micros = Some(elapsed);
            }
            Some(committed) => {
                if elapsed > committed {
                    self.stats.freeze_micros += elapsed - committed;
                    self.open_freeze_micros = Some(elapsed);
                }
            }
        }
    }

    pub fn rendered(&mut self, now_micros: u64) {
        self.stats.frames_rendered += 1;
        self.note_inactivity(now_micros);
        let last = self.last_render_micros.replace(now_micros);
        let open = self.open_freeze_micros.take();
        let paused = std::mem::replace(&mut self.inactive, false);
        self.last_activity_micros = Some(now_micros);
        let Some(last) = last else {
            return;
        };
        let delay = now_micros.saturating_sub(last);
        self.stats.inter_frame_delay_micros += delay;
        self.stats.squared_inter_frame_delay_micros += u128::from(delay) * u128::from(delay);
        if paused {
            self.stats.pause_count += 1;
            self.stats.pause_micros += delay.saturating_sub(open.unwrap_or(0));
            return;
        }
        let freeze = self.is_freeze(delay);
        self.push(delay);
        if let Some(open) = open {
            self.stats.freeze_micros += delay.saturating_sub(open);
        } else if freeze {
            self.stats.freeze_count += 1;
            self.stats.freeze_micros += delay;
        }
    }

    pub fn decoded(&mut self, micros: u64) {
        self.stats.frames_decoded += 1;
        self.stats.decode_micros += micros;
    }

    pub fn stopped(&mut self) {
        self.last_render_micros = None;
        self.last_activity_micros = None;
        self.last_receive_micros = None;
        self.inactive = false;
        self.open_freeze_micros = None;
        self.window_len = 0;
        self.window_next = 0;
        self.window_sum = 0;
    }

    fn note_inactivity(&mut self, now_micros: u64) {
        if self.last_render_micros.is_some()
            && self
                .last_activity_micros
                .is_some_and(|activity| now_micros.saturating_sub(activity) >= PAUSE_MIN_MICROS)
        {
            self.inactive = true;
        }
    }

    fn is_freeze(&self, delay: u64) -> bool {
        let full = self.window_len == FREEZE_WINDOW_FRAMES;
        let len = if full {
            FREEZE_WINDOW_FRAMES
        } else {
            self.window_len + 1
        };
        if len < FREEZE_MIN_FRAMES {
            return false;
        }
        let evicted = if full {
            self.window[self.window_next]
        } else {
            0
        };
        let average = (self.window_sum + delay - evicted) / len as u64;
        delay >= (3 * average).max(average + FREEZE_MIN_INCREASE_MICROS)
    }

    fn push(&mut self, delay: u64) {
        if self.window_len == FREEZE_WINDOW_FRAMES {
            self.window_sum -= self.window[self.window_next];
        } else {
            self.window_len += 1;
        }
        self.window[self.window_next] = delay;
        self.window_sum += delay;
        self.window_next = (self.window_next + 1) % FREEZE_WINDOW_FRAMES;
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct VideoSendStats {
    pub frames_encoded: u64,
    pub frames_dropped_by_sender: u64,
    pub encode_micros: u64,
}

impl VideoSendStats {
    pub fn encoded(&mut self, micros: u64) {
        self.frames_encoded += 1;
        self.encode_micros += micros;
    }

    pub fn dropped(&mut self) {
        self.frames_dropped_by_sender += 1;
    }
}
