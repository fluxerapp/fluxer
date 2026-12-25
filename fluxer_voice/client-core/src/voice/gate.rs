// SPDX-License-Identifier: AGPL-3.0-or-later

use std::f32::consts::PI;

use crate::dsp::FRAME_SAMPLES;

pub const FADE_IN_SAMPLES: usize = FRAME_SAMPLES / 2;

pub const FADE_OUT_SAMPLES: usize = FRAME_SAMPLES;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum GateMode {
    VoiceActivity,
    PushToTalk,
    Open,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum VoiceGate {
    Closed,
    Onset,
    Open,
}

impl VoiceGate {
    pub const fn is_open(self) -> bool {
        !matches!(self, VoiceGate::Closed)
    }
}

#[derive(Debug, Clone)]
pub struct MicGate {
    mode: GateMode,
    dtx: bool,
    second_half: bool,
    started: bool,
    previous_open: bool,
    packet: Option<VoiceGate>,
    closing: bool,
    fade_in: [f32; FADE_IN_SAMPLES],
    fade_out: [f32; FADE_OUT_SAMPLES],
}

impl MicGate {
    pub fn new(mode: GateMode) -> Self {
        let mut fade_in = [0.0; FADE_IN_SAMPLES];
        for (index, gain) in fade_in.iter_mut().enumerate() {
            let phase = (index as f32 + 0.5) / FADE_IN_SAMPLES as f32;
            *gain = 0.5 * (1.0 - (PI * phase).cos());
        }
        let mut fade_out = [0.0; FADE_OUT_SAMPLES];
        for (index, gain) in fade_out.iter_mut().enumerate() {
            let phase = (index as f32 + 0.5) / FADE_OUT_SAMPLES as f32;
            *gain = 0.5 * (1.0 + (PI * phase).cos());
        }
        Self {
            mode,
            dtx: false,
            second_half: false,
            started: false,
            previous_open: false,
            packet: None,
            closing: false,
            fade_in,
            fade_out,
        }
    }

    pub fn set_mode(&mut self, mode: GateMode) {
        self.mode = mode;
    }

    pub fn mode(&self) -> GateMode {
        self.mode
    }

    pub fn set_dtx(&mut self, dtx: bool) {
        self.dtx = dtx;
    }

    pub fn reset(&mut self) {
        self.second_half = false;
        self.started = false;
        self.previous_open = false;
        self.packet = None;
        self.closing = false;
    }

    fn wants(&self, speaking: bool) -> bool {
        match self.mode {
            GateMode::VoiceActivity => speaking,
            GateMode::PushToTalk | GateMode::Open => true,
        }
    }

    pub fn process(&mut self, pcm: &mut [f32], channels: u16, speaking: bool) -> Option<VoiceGate> {
        let width = usize::from(channels.max(1));
        assert_eq!(pcm.len(), FRAME_SAMPLES * width);
        let wants = self.wants(speaking);
        if self.second_half {
            self.second_half = false;
            return Some(self.finish_packet(pcm, wants));
        }
        self.second_half = true;
        let first = !self.started;
        self.started = true;
        self.packet = if self.previous_open {
            if wants {
                Some(VoiceGate::Open)
            } else if self.dtx {
                None
            } else {
                self.closing = true;
                fade(pcm, width, &self.fade_out);
                Some(VoiceGate::Open)
            }
        } else if !wants {
            None
        } else if first || self.mode != GateMode::VoiceActivity {
            if speaking {
                fade(pcm, width, &self.fade_in);
            }
            Some(VoiceGate::Open)
        } else {
            Some(VoiceGate::Onset)
        };
        None
    }

    fn finish_packet(&mut self, pcm: &mut [f32], wants: bool) -> VoiceGate {
        if self.closing {
            self.closing = false;
            self.packet = None;
            self.previous_open = false;
            pcm.fill(0.0);
            return VoiceGate::Open;
        }
        let gate = match self.packet.take() {
            Some(gate) => gate,
            None if wants => VoiceGate::Onset,
            None => VoiceGate::Closed,
        };
        self.previous_open = gate.is_open();
        gate
    }
}

fn fade(pcm: &mut [f32], width: usize, gains: &[f32]) {
    for (frame, gain) in pcm.chunks_exact_mut(width).zip(gains) {
        for sample in frame {
            *sample *= gain;
        }
    }
}
