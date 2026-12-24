use crate::downsampled_render_buffer::DownsampledRenderBuffer;

const HISTORY_SUB_BLOCKS: usize = 16;
const MAX_LAG_SUB_BLOCKS: usize = 75;
const WINDOW_SUB_BLOCKS: usize = 3;
const WARM_UP_SUB_BLOCKS: usize = 3;
const PRE_EMPHASIS: f32 = 0.85;
const QUIET_CAPTURE_POWER: f32 = 4.0;
const MIN_RENDER_POWER: f32 = 24.0 * 24.0;
const MAX_CAPTURE_TO_RENDER_POWER: f32 = 0.75;
const MATCH_CORRELATION: f32 = 0.6;
const STRONG_CORRELATION: f32 = 0.87;
const COHERENCE: f32 = 0.6;
const ECHO_COHERENCE: f32 = 0.75;
const STABLE_LAG_VOTES: u8 = 3;
const MIN_GAIN_RATIO: f32 = 0.5;
const MAX_GAIN_RATIO: f32 = 2.0;
const SIMILAR_CHAIN: u8 = 3;
const SIMILAR_CHAIN_GAP_SUB_BLOCKS: usize = 32;
const SIMILAR_LAG_TOLERANCE: usize = 32;

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum RenderMatchLevel {
    None,
    Similar,
    Coherent,
    Echo,
}

#[derive(Debug)]
pub(crate) struct RenderMatch {
    sub_block_size: usize,
    capture: Vec<f32>,
    render: Vec<f32>,
    last_capture_sample: f32,
    sub_blocks: usize,
    lag: usize,
    gain: f32,
    votes: u8,
    similar_lag: usize,
    since_similar: usize,
    similar_chain: u8,
    level: RenderMatchLevel,
}

impl RenderMatch {
    pub(crate) fn new(sub_block_size: usize) -> Self {
        assert!(sub_block_size > 0);
        Self {
            sub_block_size,
            capture: vec![0.0; HISTORY_SUB_BLOCKS * sub_block_size],
            render: vec![0.0; (HISTORY_SUB_BLOCKS + MAX_LAG_SUB_BLOCKS) * sub_block_size + 1],
            last_capture_sample: 0.0,
            sub_blocks: 0,
            lag: 0,
            gain: 0.0,
            votes: 0,
            similar_lag: 0,
            since_similar: usize::MAX,
            similar_chain: 0,
            level: RenderMatchLevel::None,
        }
    }

    pub(crate) fn reset(&mut self) {
        self.last_capture_sample = 0.0;
        self.sub_blocks = 0;
        self.votes = 0;
        self.since_similar = usize::MAX;
        self.similar_chain = 0;
        self.level = RenderMatchLevel::None;
    }

    pub(crate) fn level(&self) -> RenderMatchLevel {
        self.level
    }

    pub(crate) fn update(&mut self, render: &DownsampledRenderBuffer, capture: &[f32]) {
        assert_eq!(capture.len(), self.sub_block_size);
        self.level = RenderMatchLevel::None;
        self.since_similar = self.since_similar.saturating_add(1);
        self.push_capture(capture);
        self.sub_blocks = (self.sub_blocks + 1).min(HISTORY_SUB_BLOCKS);
        if self.sub_blocks < WARM_UP_SUB_BLOCKS {
            return;
        }
        let window = WINDOW_SUB_BLOCKS * self.sub_block_size;
        let capture_energy = energy(&self.capture[..window]);
        if capture_energy < QUIET_CAPTURE_POWER * window as f32 {
            self.votes = 0;
            return;
        }
        let render_len = render.size.min(self.render.len());
        if render_len <= window {
            self.votes = 0;
            return;
        }
        self.load_render(render, render_len);
        let Some((lag, correlation, gain)) = self.best_lag(window, render_len, capture_energy)
        else {
            self.votes = 0;
            return;
        };
        let ratio = gain / self.gain;
        self.votes = if lag == self.lag && (MIN_GAIN_RATIO..=MAX_GAIN_RATIO).contains(&ratio) {
            self.votes.saturating_add(1)
        } else {
            1
        };
        self.lag = lag;
        self.gain = gain;
        let coherence = self.coherence_over_history(lag, render_len);
        let stable_lag = self.votes >= STABLE_LAG_VOTES;
        let strong = correlation > STRONG_CORRELATION;
        self.level = if coherence >= ECHO_COHERENCE || (stable_lag && strong) {
            RenderMatchLevel::Echo
        } else if coherence >= COHERENCE {
            RenderMatchLevel::Coherent
        } else if stable_lag || strong {
            self.similar_level(lag)
        } else {
            RenderMatchLevel::None
        };
    }

    fn similar_level(&mut self, lag: usize) -> RenderMatchLevel {
        let chained = self.since_similar <= SIMILAR_CHAIN_GAP_SUB_BLOCKS
            && lag.abs_diff(self.similar_lag) <= SIMILAR_LAG_TOLERANCE;
        self.similar_chain = if chained {
            self.similar_chain.saturating_add(1)
        } else {
            1
        };
        self.similar_lag = lag;
        self.since_similar = 0;
        if self.similar_chain >= SIMILAR_CHAIN {
            RenderMatchLevel::Coherent
        } else {
            RenderMatchLevel::Similar
        }
    }

    fn push_capture(&mut self, capture: &[f32]) {
        let history = self.capture.len();
        self.capture
            .copy_within(..history - capture.len(), capture.len());
        for (newest_first, &sample) in self.capture[..capture.len()].iter_mut().rev().zip(capture) {
            *newest_first = sample - PRE_EMPHASIS * self.last_capture_sample;
            self.last_capture_sample = sample;
        }
    }

    fn load_render(&mut self, render: &DownsampledRenderBuffer, render_len: usize) {
        assert!(render.read < render.size);
        let past = &mut self.render[..render_len];
        let first = render_len.min(render.size - render.read);
        past[..first].copy_from_slice(&render.buffer[render.read..render.read + first]);
        past[first..].copy_from_slice(&render.buffer[..render_len - first]);
        for index in 0..render_len - 1 {
            past[index] -= PRE_EMPHASIS * past[index + 1];
        }
    }

    fn best_lag(
        &self,
        window: usize,
        render_len: usize,
        capture_energy: f32,
    ) -> Option<(usize, f32, f32)> {
        let past = &self.render[..render_len - 1];
        let capture = &self.capture[..window];
        let mut render_energy = energy(&past[..window]);
        let mut best = MATCH_CORRELATION * MATCH_CORRELATION * capture_energy;
        let mut candidate = None;
        let lags = MAX_LAG_SUB_BLOCKS * self.sub_block_size + 1;
        for (lag, render_window) in past.windows(window).take(lags).enumerate() {
            if lag > 0 {
                let added = render_window[window - 1];
                let removed = past[lag - 1];
                render_energy += added * added - removed * removed;
            }
            if render_energy < MIN_RENDER_POWER * window as f32
                || capture_energy > render_energy * MAX_CAPTURE_TO_RENDER_POWER
            {
                continue;
            }
            let product = dot(render_window, capture);
            if product * product > best * render_energy {
                best = product * product / render_energy;
                candidate = Some((lag, product / render_energy));
            }
        }
        candidate.map(|(lag, gain)| (lag, (best / capture_energy).sqrt(), gain))
    }

    fn coherence_over_history(&self, lag: usize, render_len: usize) -> f32 {
        let history = self.capture.len();
        if self.sub_blocks < HISTORY_SUB_BLOCKS || lag + history >= render_len {
            return 0.0;
        }
        let render = &self.render[lag..lag + history];
        let near = energy(&self.capture);
        let far = energy(render);
        if near > far {
            return 0.0;
        }
        dot(render, &self.capture).abs() / (near * far).max(1.0).sqrt()
    }
}

fn energy(x: &[f32]) -> f32 {
    dot(x, x)
}

fn dot(a: &[f32], b: &[f32]) -> f32 {
    assert_eq!(a.len(), b.len());
    let (a_chunks, a_tail) = a.as_chunks::<4>();
    let (b_chunks, b_tail) = b.as_chunks::<4>();
    let mut sums = [0.0f32; 4];
    for (x, y) in a_chunks.iter().zip(b_chunks) {
        for lane in 0..4 {
            sums[lane] += x[lane] * y[lane];
        }
    }
    let tail: f32 = a_tail.iter().zip(b_tail).map(|(x, y)| x * y).sum();
    sums.iter().sum::<f32>() + tail
}

#[cfg(test)]
mod tests {
    use super::*;

    const SUB_BLOCK: usize = 16;
    const BUFFER: usize = 4096;
    const SUB_BLOCKS: usize = 400;

    struct Noise(u32);

    impl Noise {
        fn next(&mut self) -> f32 {
            self.0 = self.0.wrapping_mul(1_664_525).wrapping_add(1_013_904_223);
            (self.0 >> 8) as f32 / (1u32 << 24) as f32 * 6000.0 - 3000.0
        }
    }

    fn levels(capture_of: impl Fn(&[f32], usize) -> f32) -> Vec<RenderMatchLevel> {
        let mut render_noise = Noise(7);
        let render: Vec<f32> = (0..SUB_BLOCKS * SUB_BLOCK)
            .map(|_| render_noise.next())
            .collect();
        let mut buffer = DownsampledRenderBuffer::new(BUFFER);
        let mut render_match = RenderMatch::new(SUB_BLOCK);
        let mut out = Vec::with_capacity(SUB_BLOCKS);
        for sub_block in 0..SUB_BLOCKS {
            buffer.update_write_index(-(SUB_BLOCK as i32));
            let start = sub_block * SUB_BLOCK;
            for (offset, &sample) in render[start..start + SUB_BLOCK].iter().rev().enumerate() {
                let index = (buffer.write + offset) % BUFFER;
                buffer.buffer[index] = sample;
            }
            buffer.read = buffer.write;
            let capture: Vec<f32> = (start..start + SUB_BLOCK)
                .map(|index| capture_of(&render, index))
                .collect();
            render_match.update(&buffer, &capture);
            out.push(render_match.level());
        }
        out
    }

    #[test]
    fn a_delayed_render_copy_is_echo() {
        const DELAY: usize = 400;
        let levels =
            levels(|render, index| index.checked_sub(DELAY).map_or(0.0, |i| 0.5 * render[i]));
        let settled = &levels[(DELAY / SUB_BLOCK) + HISTORY_SUB_BLOCKS + 1..];
        assert!(settled.iter().all(|level| *level == RenderMatchLevel::Echo));
    }

    #[test]
    fn independent_capture_never_follows_the_render() {
        let mut near = Noise(11);
        let captured: Vec<f32> = (0..SUB_BLOCKS * SUB_BLOCK)
            .map(|_| 0.5 * near.next())
            .collect();
        let levels = levels(|_, index| captured[index]);
        assert!(
            levels
                .iter()
                .all(|level| *level < RenderMatchLevel::Coherent)
        );
    }

    #[test]
    fn quiet_capture_matches_nothing() {
        let levels = levels(|_, _| 0.0);
        assert!(levels.iter().all(|level| *level == RenderMatchLevel::None));
    }
}
