// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::{Instant, SystemTime, UNIX_EPOCH};

use crate::media_contract::{
    RTCP_CUMULATIVE_LOST_MAX, RTCP_CUMULATIVE_LOST_MIN, RTCP_NACK_SEQUENCES_MAX, RTCP_REPORTS_MAX,
};
use bytes::{BufMut, Bytes, BytesMut};

use crate::rtp::VoiceRtpError;

pub const RTCP_PACKET_LEN_MIN: usize = 8;
pub const RTCP_LTR_ACK_ID: &[u8; 4] = b"LTR1";

pub const RTCP_PROTOCOL_CASE_NAME: &str = "rtcp-v2";

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub struct RtcpProtocolBound {
    pub case_name: &'static str,
    pub value: u64,
    pub unit: &'static str,
}

pub const RTCP_PROTOCOL_BOUNDS: &[RtcpProtocolBound] = &[
    RtcpProtocolBound {
        case_name: "packet-minimum",
        value: RTCP_PACKET_LEN_MIN as u64,
        unit: "bytes",
    },
    RtcpProtocolBound {
        case_name: "report-blocks-maximum",
        value: RTCP_REPORTS_MAX as u64,
        unit: "entries",
    },
    RtcpProtocolBound {
        case_name: "nack-sequences-maximum",
        value: RTCP_NACK_SEQUENCES_MAX as u64,
        unit: "sequences",
    },
];

const NTP_UNIX_EPOCH_OFFSET_SECS: u64 = 2_208_988_800;
const RTT_MS_MAX: u32 = 60_000;
const RTCP_HEADER_LEN: usize = 4;
const RTCP_REPORT_BLOCK_LEN: usize = 24;
const RTCP_SR_FIXED_LEN: usize = 28;
const RTCP_RR_FIXED_LEN: usize = 8;
const RTCP_FEEDBACK_FIXED_LEN: usize = 12;
const RTCP_PT_SR: u8 = 200;
const RTCP_PT_RR: u8 = 201;
const RTCP_PT_RTPFB: u8 = 205;
const RTCP_PT_PSFB: u8 = 206;
const RTCP_FMT_MASK: u8 = 0x1F;
const RTCP_REMB_ID: &[u8; 4] = b"REMB";
pub(crate) const RTCP_REMB_SSRC_COUNT: u8 = 1;
pub(crate) const RTCP_REMB_LEN: usize = 24;
const RTCP_REMB_MANTISSA_BITS: u32 = 18;
const RTCP_REMB_MANTISSA_MAX: u32 = (1 << RTCP_REMB_MANTISSA_BITS) - 1;
const RTCP_NACK_PAIR_LEN: usize = 4;
const RTCP_LTR_ACK_FCI_LEN: usize = 16;
const RTCP_LTR_ACK_LEN: usize = RTCP_FEEDBACK_FIXED_LEN + RTCP_LTR_ACK_FCI_LEN;
const RTCP_LTR_ACK_FLAG_FRAME_NUMBER: u8 = 0x01;

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum RtcpPacketKind {
    SenderReport,
    ReceiverReport,
    Remb,
    TransportCc,
    Pli,
    Fir,
    Nack,
    LtrAck,
}

impl RtcpPacketKind {
    pub const ALL: &[Self] = &[
        Self::SenderReport,
        Self::ReceiverReport,
        Self::Remb,
        Self::TransportCc,
        Self::Pli,
        Self::Fir,
        Self::Nack,
        Self::LtrAck,
    ];

    pub const fn case_name(self) -> &'static str {
        match self {
            Self::SenderReport => "sender-report",
            Self::ReceiverReport => "receiver-report",
            Self::Remb => "remb",
            Self::TransportCc => "transport-cc",
            Self::Pli => "pli",
            Self::Fir => "fir",
            Self::Nack => "nack",
            Self::LtrAck => "ltr-ack",
        }
    }

    pub const fn packet_type(self) -> u8 {
        match self {
            Self::SenderReport => RTCP_PT_SR,
            Self::ReceiverReport => RTCP_PT_RR,
            Self::TransportCc | Self::Nack => RTCP_PT_RTPFB,
            Self::Remb | Self::Pli | Self::Fir | Self::LtrAck => RTCP_PT_PSFB,
        }
    }

    pub const fn format(self) -> Option<u8> {
        match self {
            Self::SenderReport | Self::ReceiverReport => None,
            Self::Nack | Self::Pli => Some(1),
            Self::Fir => Some(4),
            Self::Remb | Self::TransportCc | Self::LtrAck => Some(15),
        }
    }
}

#[must_use]
pub fn ntp_now() -> u64 {
    ntp_from_unix(|| {
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .expect("system clock precedes the Unix epoch")
    })
}

fn ntp_from_unix(since_unix_epoch: impl FnOnce() -> std::time::Duration) -> u64 {
    let since_epoch = since_unix_epoch();
    let seconds_since_ntp_epoch = since_epoch
        .as_secs()
        .checked_add(NTP_UNIX_EPOCH_OFFSET_SECS)
        .expect("NTP seconds fit u64");
    let era_seconds = u32::try_from(seconds_since_ntp_epoch & u64::from(u32::MAX))
        .expect("masked NTP seconds fit u32");
    let fraction = (u64::from(since_epoch.subsec_nanos()) << 32) / 1_000_000_000;
    (u64::from(era_seconds) << 32) | fraction
}

#[derive(Debug, Clone, Copy)]
pub struct MediaClock {
    epoch_instant: Instant,
    epoch_ntp: u64,
}

impl MediaClock {
    pub fn new() -> Self {
        Self {
            epoch_instant: Instant::now(),
            epoch_ntp: ntp_now(),
        }
    }

    pub fn ntp_time(self, now: Instant) -> u64 {
        let elapsed = now
            .checked_duration_since(self.epoch_instant)
            .expect("media clock observations are monotonic");
        let units = elapsed
            .as_nanos()
            .checked_mul(1u128 << 32)
            .expect("media clock NTP multiplication fits u128")
            / 1_000_000_000;
        let units = u64::try_from(units).expect("media clock lifetime NTP units fit u64");
        self.epoch_ntp.wrapping_add(units)
    }

    pub fn rtp_time(self, now: Instant, clock_rate_hz: u32) -> u32 {
        assert!(clock_rate_hz > 0);
        let elapsed = now
            .checked_duration_since(self.epoch_instant)
            .expect("media clock observations are monotonic");
        let ticks = elapsed
            .as_nanos()
            .checked_mul(u128::from(clock_rate_hz))
            .expect("media clock RTP multiplication fits u128")
            / 1_000_000_000;
        u32::try_from(ticks & u128::from(u32::MAX)).expect("masked RTP timestamp fits u32")
    }
}

impl Default for MediaClock {
    fn default() -> Self {
        Self::new()
    }
}

#[must_use]
pub fn ntp_from_micros(micros: u64) -> u64 {
    let seconds = micros / 1_000_000;
    let fraction = ((micros % 1_000_000) << 32) / 1_000_000;
    (seconds << 32).wrapping_add(fraction)
}

#[must_use]
pub fn ntp_to_micros(ntp_time: u64) -> u64 {
    let seconds = ntp_time >> 32;
    let fraction = ntp_time & u64::from(u32::MAX);
    let fraction_micros = (fraction * 1_000_000 + (1 << 31)) >> 32;
    seconds
        .checked_mul(1_000_000)
        .expect("NTP seconds in microseconds fit u64")
        + fraction_micros
}

#[must_use]
pub fn rtp_time_at(
    anchor_rtp_time: u32,
    anchor_micros: u64,
    now_micros: u64,
    clock_rate_hz: u32,
) -> u32 {
    assert!(clock_rate_hz > 0);
    let elapsed = i128::from(now_micros) - i128::from(anchor_micros);
    let ticks = elapsed * i128::from(clock_rate_hz);
    let ticks = if ticks >= 0 {
        (ticks + 500_000) / 1_000_000
    } else {
        (ticks - 500_000) / 1_000_000
    };
    let wrapped = ticks.rem_euclid(1i128 << 32);
    anchor_rtp_time.wrapping_add(u32::try_from(wrapped).expect("wrapped RTP ticks fit u32"))
}

#[must_use]
pub fn ntp_to_compact(ntp_time: u64) -> u32 {
    u32::try_from((ntp_time >> 16) & u64::from(u32::MAX))
        .expect("masked compact NTP timestamp fits u32")
}

#[must_use]
pub fn rtt_ms_from_report(now_compact: u32, last_sender_report: u32, delay: u32) -> Option<u32> {
    if last_sender_report == 0 {
        return None;
    }
    let elapsed = now_compact.wrapping_sub(last_sender_report);
    let rtt_units = elapsed.checked_sub(delay)?;
    let rtt_ms = (u64::from(rtt_units) * 1000) >> 16;
    if rtt_ms > u64::from(RTT_MS_MAX) {
        return Some(RTT_MS_MAX);
    }
    Some(u32::try_from(rtt_ms).expect("bounded RTCP RTT milliseconds fit u32"))
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SenderReportInput {
    pub ssrc: u32,
    pub ntp_time: u64,
    pub rtp_time: u32,
    pub packet_count: u32,
    pub octet_count: u32,
}

pub(crate) trait RtcpPacketWriter {
    fn encoded_len(&self) -> usize;

    fn write_to(self, output: &mut BytesMut);
}

#[must_use]
pub struct SenderReportWriter {
    input: SenderReportInput,
}

impl SenderReportWriter {
    pub fn new(input: SenderReportInput) -> Result<Self, VoiceRtpError> {
        if input.ssrc == 0 {
            return Err(VoiceRtpError::SsrcZero);
        }
        Ok(Self { input })
    }
}

impl RtcpPacketWriter for SenderReportWriter {
    fn encoded_len(&self) -> usize {
        RTCP_SR_FIXED_LEN
    }

    fn write_to(self, output: &mut BytesMut) {
        let initial_len = prepare_rtcp_output(output, self.encoded_len());
        put_rtcp_header(
            output,
            0,
            RtcpPacketKind::SenderReport.packet_type(),
            RTCP_SR_FIXED_LEN,
        );
        output.put_u32(self.input.ssrc);
        output.put_u64(self.input.ntp_time);
        output.put_u32(self.input.rtp_time);
        output.put_u32(self.input.packet_count);
        output.put_u32(self.input.octet_count);
        assert_eq!(output.len() - initial_len, RTCP_SR_FIXED_LEN);
        assert!((output.len() - initial_len).is_multiple_of(4));
    }
}

pub fn build_sender_report(input: &SenderReportInput) -> Result<Bytes, VoiceRtpError> {
    let writer = SenderReportWriter::new(*input)?;
    Ok(build_owned_rtcp(writer))
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct ReceiverReportEntry {
    pub source_ssrc: u32,
    pub fraction_lost: u8,
    pub total_lost: i32,
    pub last_sequence_number: u32,
    pub jitter: u32,
    pub last_sender_report: u32,
    pub delay: u32,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct FullIntraRequestEntry {
    pub media_ssrc: u32,
    pub sequence_number: u8,
}

#[must_use]
pub struct ReceiverReportWriter<'a> {
    reporter_ssrc: u32,
    entries: &'a [ReceiverReportEntry],
    encoded_len: usize,
}

impl<'a> ReceiverReportWriter<'a> {
    pub fn new(
        reporter_ssrc: u32,
        entries: &'a [ReceiverReportEntry],
    ) -> Result<Self, VoiceRtpError> {
        let encoded_len = validate_receiver_report(reporter_ssrc, entries)?;
        Ok(Self {
            reporter_ssrc,
            entries,
            encoded_len,
        })
    }
}

impl RtcpPacketWriter for ReceiverReportWriter<'_> {
    fn encoded_len(&self) -> usize {
        self.encoded_len
    }

    fn write_to(self, output: &mut BytesMut) {
        let initial_len = prepare_rtcp_output(output, self.encoded_len);
        assert!(self.entries.len() <= usize::from(RTCP_FMT_MASK));
        let report_count =
            u8::try_from(self.entries.len()).expect("bounded RTCP report count fits u8");
        put_rtcp_header(
            output,
            report_count,
            RtcpPacketKind::ReceiverReport.packet_type(),
            self.encoded_len,
        );
        output.put_u32(self.reporter_ssrc);
        for entry in self.entries {
            write_receiver_report_entry(output, entry);
        }
        assert_eq!(output.len() - initial_len, self.encoded_len);
        assert!((output.len() - initial_len).is_multiple_of(4));
    }
}

pub fn build_receiver_report(
    reporter_ssrc: u32,
    entries: &[ReceiverReportEntry],
) -> Result<Bytes, VoiceRtpError> {
    let writer = ReceiverReportWriter::new(reporter_ssrc, entries)?;
    Ok(build_owned_rtcp(writer))
}

fn validate_receiver_report(
    reporter_ssrc: u32,
    entries: &[ReceiverReportEntry],
) -> Result<usize, VoiceRtpError> {
    if reporter_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    if entries.len() > RTCP_REPORTS_MAX {
        return Err(VoiceRtpError::TooManyReports {
            len: entries.len(),
            limit: RTCP_REPORTS_MAX,
        });
    }
    for entry in entries {
        if entry.source_ssrc == 0 {
            return Err(VoiceRtpError::SsrcZero);
        }
        if entry.total_lost < RTCP_CUMULATIVE_LOST_MIN {
            return Err(VoiceRtpError::CumulativeLostOutOfRange {
                total_lost: entry.total_lost,
            });
        }
        if entry.total_lost > RTCP_CUMULATIVE_LOST_MAX {
            return Err(VoiceRtpError::CumulativeLostOutOfRange {
                total_lost: entry.total_lost,
            });
        }
    }
    let reports_len = entries
        .len()
        .checked_mul(RTCP_REPORT_BLOCK_LEN)
        .expect("bounded RTCP report length fits usize");
    let packet_len = RTCP_RR_FIXED_LEN
        .checked_add(reports_len)
        .expect("bounded RTCP packet length fits usize");
    assert!(entries.len() <= usize::from(RTCP_FMT_MASK));
    assert!(packet_len.is_multiple_of(4));
    Ok(packet_len)
}

fn write_receiver_report_entry(output: &mut BytesMut, entry: &ReceiverReportEntry) {
    let initial_len = prepare_rtcp_output(output, RTCP_REPORT_BLOCK_LEN);
    output.put_u32(entry.source_ssrc);
    output.put_u8(entry.fraction_lost);
    put_i24(output, entry.total_lost);
    output.put_u32(entry.last_sequence_number);
    output.put_u32(entry.jitter);
    output.put_u32(entry.last_sender_report);
    output.put_u32(entry.delay);
    assert_eq!(output.len() - initial_len, RTCP_REPORT_BLOCK_LEN);
}

pub fn build_remb(
    sender_ssrc: u32,
    media_ssrc: u32,
    bitrate_bps: u32,
) -> Result<Bytes, VoiceRtpError> {
    if sender_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    if media_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    let (exponent, mantissa) = encode_remb_bitrate(bitrate_bps);
    let mut out = BytesMut::with_capacity(RTCP_REMB_LEN);
    put_rtcp_header(
        &mut out,
        RtcpPacketKind::Remb
            .format()
            .expect("REMB declares an RTCP format"),
        RtcpPacketKind::Remb.packet_type(),
        RTCP_REMB_LEN,
    );
    out.put_u32(sender_ssrc);
    out.put_u32(0);
    out.put_slice(RTCP_REMB_ID);
    out.put_u8(RTCP_REMB_SSRC_COUNT);
    let high_mantissa = u8::try_from(mantissa >> 16).expect("REMB high mantissa bits fit u8");
    out.put_u8((exponent << 2) | (high_mantissa & 0x03));
    out.put_u16(u16::try_from(mantissa & u32::from(u16::MAX)).expect("REMB mantissa fits u16"));
    out.put_u32(media_ssrc);
    assert_eq!(out.len(), RTCP_REMB_LEN);
    assert!(out.len().is_multiple_of(4));
    Ok(out.freeze())
}

pub fn build_pli(sender_ssrc: u32, media_ssrc: u32) -> Result<Bytes, VoiceRtpError> {
    let writer = PliWriter::new(sender_ssrc, media_ssrc)?;
    Ok(build_owned_rtcp(writer))
}

#[must_use]
pub struct PliWriter {
    sender_ssrc: u32,
    media_ssrc: u32,
}

impl PliWriter {
    pub fn new(sender_ssrc: u32, media_ssrc: u32) -> Result<Self, VoiceRtpError> {
        validate_feedback_ssrcs(sender_ssrc, media_ssrc)?;
        Ok(Self {
            sender_ssrc,
            media_ssrc,
        })
    }
}

impl RtcpPacketWriter for PliWriter {
    fn encoded_len(&self) -> usize {
        RTCP_FEEDBACK_FIXED_LEN
    }

    fn write_to(self, output: &mut BytesMut) {
        let initial_len = prepare_rtcp_output(output, self.encoded_len());
        put_rtcp_header(
            output,
            RtcpPacketKind::Pli
                .format()
                .expect("PLI declares an RTCP format"),
            RtcpPacketKind::Pli.packet_type(),
            RTCP_FEEDBACK_FIXED_LEN,
        );
        output.put_u32(self.sender_ssrc);
        output.put_u32(self.media_ssrc);
        assert_eq!(output.len() - initial_len, RTCP_FEEDBACK_FIXED_LEN);
        assert!((output.len() - initial_len).is_multiple_of(4));
    }
}

pub fn build_ltr_ack(
    sender_ssrc: u32,
    media_ssrc: u32,
    reference_rtp_timestamp: u32,
    reference_frame_number: Option<u32>,
) -> Result<Bytes, VoiceRtpError> {
    let writer = LtrAckWriter::new(
        sender_ssrc,
        media_ssrc,
        reference_rtp_timestamp,
        reference_frame_number,
    )?;
    Ok(build_owned_rtcp(writer))
}

#[must_use]
pub struct LtrAckWriter {
    sender_ssrc: u32,
    media_ssrc: u32,
    reference_rtp_timestamp: u32,
    reference_frame_number: Option<u32>,
}

impl LtrAckWriter {
    pub fn new(
        sender_ssrc: u32,
        media_ssrc: u32,
        reference_rtp_timestamp: u32,
        reference_frame_number: Option<u32>,
    ) -> Result<Self, VoiceRtpError> {
        validate_feedback_ssrcs(sender_ssrc, media_ssrc)?;
        Ok(Self {
            sender_ssrc,
            media_ssrc,
            reference_rtp_timestamp,
            reference_frame_number,
        })
    }
}

impl RtcpPacketWriter for LtrAckWriter {
    fn encoded_len(&self) -> usize {
        RTCP_LTR_ACK_LEN
    }

    fn write_to(self, output: &mut BytesMut) {
        let initial_len = prepare_rtcp_output(output, self.encoded_len());
        put_rtcp_header(
            output,
            RtcpPacketKind::LtrAck
                .format()
                .expect("LTR ACK declares an RTCP format"),
            RtcpPacketKind::LtrAck.packet_type(),
            RTCP_LTR_ACK_LEN,
        );
        output.put_u32(self.sender_ssrc);
        output.put_u32(self.media_ssrc);
        output.put_slice(RTCP_LTR_ACK_ID);
        write_ltr_ack_reference(
            output,
            self.reference_rtp_timestamp,
            self.reference_frame_number,
        );
        assert_eq!(output.len() - initial_len, RTCP_LTR_ACK_LEN);
        assert!((output.len() - initial_len).is_multiple_of(4));
    }
}

fn write_ltr_ack_reference(
    output: &mut BytesMut,
    reference_rtp_timestamp: u32,
    reference_frame_number: Option<u32>,
) {
    let initial_len = prepare_rtcp_output(output, RTCP_LTR_ACK_FCI_LEN - 4);
    let frame_number = match reference_frame_number {
        Some(frame_number) => {
            output.put_u8(RTCP_LTR_ACK_FLAG_FRAME_NUMBER);
            frame_number
        }
        None => {
            output.put_u8(0);
            0
        }
    };
    output.put_slice(&[0; 3]);
    output.put_u32(reference_rtp_timestamp);
    output.put_u32(frame_number);
    assert_eq!(output.len() - initial_len, RTCP_LTR_ACK_FCI_LEN - 4);
}

pub fn build_nack(
    sender_ssrc: u32,
    media_ssrc: u32,
    lost_sequences: &[u16],
) -> Result<Bytes, VoiceRtpError> {
    let writer = NackWriter::new(sender_ssrc, media_ssrc, lost_sequences)?;
    Ok(build_owned_rtcp(writer))
}

#[derive(Debug, Clone, Copy)]
struct RtcpNackPair {
    packet_id: u16,
    lost_packets: u16,
}

impl RtcpNackPair {
    const EMPTY: Self = Self {
        packet_id: 0,
        lost_packets: 0,
    };
}

#[must_use]
pub struct NackWriter {
    sender_ssrc: u32,
    media_ssrc: u32,
    pairs: [RtcpNackPair; RTCP_NACK_SEQUENCES_MAX],
    pair_count: usize,
    encoded_len: usize,
}

impl NackWriter {
    pub fn new(
        sender_ssrc: u32,
        media_ssrc: u32,
        lost_sequences: &[u16],
    ) -> Result<Self, VoiceRtpError> {
        validate_feedback_ssrcs(sender_ssrc, media_ssrc)?;
        validate_nack_sequences(lost_sequences)?;
        let mut pairs = [RtcpNackPair::EMPTY; RTCP_NACK_SEQUENCES_MAX];
        let pair_count = pack_nack_pairs(lost_sequences, &mut pairs);
        let encoded_len = nack_packet_len(pair_count);
        Ok(Self {
            sender_ssrc,
            media_ssrc,
            pairs,
            pair_count,
            encoded_len,
        })
    }
}

impl RtcpPacketWriter for NackWriter {
    fn encoded_len(&self) -> usize {
        self.encoded_len
    }

    fn write_to(self, output: &mut BytesMut) {
        let initial_len = prepare_rtcp_output(output, self.encoded_len);
        put_rtcp_header(
            output,
            RtcpPacketKind::Nack
                .format()
                .expect("NACK declares an RTCP format"),
            RtcpPacketKind::Nack.packet_type(),
            self.encoded_len,
        );
        output.put_u32(self.sender_ssrc);
        output.put_u32(self.media_ssrc);
        for pair in &self.pairs[..self.pair_count] {
            output.put_u16(pair.packet_id);
            output.put_u16(pair.lost_packets);
        }
        assert_eq!(output.len() - initial_len, self.encoded_len);
        assert!(self.pair_count <= RTCP_NACK_SEQUENCES_MAX);
    }
}

fn validate_feedback_ssrcs(sender_ssrc: u32, media_ssrc: u32) -> Result<(), VoiceRtpError> {
    if sender_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    if media_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    Ok(())
}

fn validate_nack_sequences(lost_sequences: &[u16]) -> Result<(), VoiceRtpError> {
    if lost_sequences.is_empty() {
        return Err(VoiceRtpError::EmptyPayload);
    }
    if lost_sequences.len() > RTCP_NACK_SEQUENCES_MAX {
        return Err(VoiceRtpError::TooManyNacks {
            len: lost_sequences.len(),
            limit: RTCP_NACK_SEQUENCES_MAX,
        });
    }
    Ok(())
}

fn nack_packet_len(pair_count: usize) -> usize {
    assert!(pair_count > 0);
    assert!(pair_count <= RTCP_NACK_SEQUENCES_MAX);
    let pairs_len = pair_count
        .checked_mul(RTCP_NACK_PAIR_LEN)
        .expect("bounded RTCP NACK pair length fits usize");
    RTCP_FEEDBACK_FIXED_LEN
        .checked_add(pairs_len)
        .expect("bounded RTCP NACK packet length fits usize")
}

fn build_owned_rtcp<W>(writer: W) -> Bytes
where
    W: RtcpPacketWriter,
{
    let encoded_len = writer.encoded_len();
    assert!(encoded_len >= RTCP_PACKET_LEN_MIN);
    assert!(encoded_len.is_multiple_of(4));
    let mut output = BytesMut::with_capacity(encoded_len);
    writer.write_to(&mut output);
    assert_eq!(output.len(), encoded_len);
    output.freeze()
}

fn prepare_rtcp_output(output: &BytesMut, encoded_len: usize) -> usize {
    assert!(encoded_len >= RTCP_HEADER_LEN);
    assert!(encoded_len.is_multiple_of(4));
    let available = output
        .capacity()
        .checked_sub(output.len())
        .expect("RTCP output length does not exceed capacity");
    assert!(available >= encoded_len);
    output.len()
}

fn put_rtcp_header(out: &mut BytesMut, format: u8, packet_type: u8, packet_len: usize) {
    assert!(format <= RTCP_FMT_MASK);
    assert!(packet_len >= RTCP_HEADER_LEN);
    assert!(packet_len.is_multiple_of(4));
    let initial_len = prepare_rtcp_output(out, packet_len);
    let words_less_one = packet_len / 4 - 1;
    let encoded_words = u16::try_from(words_less_one).expect("bounded RTCP word count fits u16");
    out.put_u8(0x80 | format);
    out.put_u8(packet_type);
    out.put_u16(encoded_words);
    assert_eq!(out.len() - initial_len, RTCP_HEADER_LEN);
}

fn encode_remb_bitrate(bitrate_bps: u32) -> (u8, u32) {
    let bit_width = u32::BITS - bitrate_bps.leading_zeros();
    let exponent = match bit_width.cmp(&RTCP_REMB_MANTISSA_BITS) {
        std::cmp::Ordering::Greater => bit_width - RTCP_REMB_MANTISSA_BITS,
        std::cmp::Ordering::Equal | std::cmp::Ordering::Less => 0,
    };
    let exponent = u8::try_from(exponent).expect("REMB exponent fits u8");
    let mantissa = bitrate_bps >> exponent;
    assert!(exponent < 64);
    assert!(mantissa <= RTCP_REMB_MANTISSA_MAX);
    (exponent, mantissa)
}

fn pack_nack_pairs(
    lost_sequences: &[u16],
    pairs: &mut [RtcpNackPair; RTCP_NACK_SEQUENCES_MAX],
) -> usize {
    assert!(!lost_sequences.is_empty());
    assert!(lost_sequences.len() <= RTCP_NACK_SEQUENCES_MAX);
    pairs[0].packet_id = lost_sequences[0];
    let mut pair_count = 1usize;
    for &sequence in &lost_sequences[1..] {
        let pair = &mut pairs[pair_count - 1];
        if sequence == pair.packet_id {
            continue;
        }
        if sequence > pair.packet_id {
            let distance = sequence - pair.packet_id;
            if distance <= 16 {
                let bit = distance.checked_sub(1).expect("positive NACK distance");
                pair.lost_packets |= 1 << bit;
                continue;
            }
        }
        assert!(pair_count < RTCP_NACK_SEQUENCES_MAX);
        pairs[pair_count].packet_id = sequence;
        pair_count += 1;
    }
    assert!(pair_count > 0);
    assert!(pair_count <= lost_sequences.len());
    pair_count
}

fn put_i24(out: &mut BytesMut, value: i32) {
    assert!((RTCP_CUMULATIVE_LOST_MIN..=RTCP_CUMULATIVE_LOST_MAX).contains(&value));
    let encoded = value.to_be_bytes();
    out.put_slice(&encoded[1..]);
}
