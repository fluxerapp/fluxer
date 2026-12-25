// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::media_contract::{RTCP_FEEDBACK_MAX, RTCP_NACK_SEQUENCES_MAX, RTCP_REPORTS_MAX};
use crate::rtp::VoiceRtpError;
use crate::rtp::rtcp::{
    FullIntraRequestEntry, RTCP_LTR_ACK_ID, RTCP_PACKET_LEN_MIN, RTCP_REMB_LEN,
    RTCP_REMB_SSRC_COUNT, ReceiverReportEntry, RtcpPacketKind, SenderReportInput,
};
use crate::rtp::rtcp_transport_cc::{
    TransportCcFeedbackRef, TransportCcFeedbackScratch, parse_transport_cc_packet,
};

pub const REMB_BITRATE_BPS_MAX: u32 = u32::MAX;

const RTCP_HEADER_LEN: usize = 4;
const RTCP_PADDING_MASK: u8 = 0x20;
const RTCP_REPORT_BLOCK_LEN: usize = 24;
const RTCP_SR_FIXED_LEN: usize = 28;
const RTCP_RR_FIXED_LEN: usize = 8;
const RTCP_FEEDBACK_FIXED_LEN: usize = 12;
const RTCP_PT_SR: u8 = RtcpPacketKind::SenderReport.packet_type();
const RTCP_PT_RR: u8 = RtcpPacketKind::ReceiverReport.packet_type();
const RTCP_PT_RTPFB: u8 = RtcpPacketKind::Nack.packet_type();
const RTCP_PT_PSFB: u8 = RtcpPacketKind::Pli.packet_type();
const RTCP_FMT_MASK: u8 = 0x1F;
const RTCP_FMT_NACK: u8 = RtcpPacketKind::Nack
    .format()
    .expect("NACK declares an RTCP format");
const RTCP_FMT_TCC: u8 = RtcpPacketKind::TransportCc
    .format()
    .expect("transport CC declares an RTCP format");
const RTCP_FMT_PLI: u8 = RtcpPacketKind::Pli
    .format()
    .expect("PLI declares an RTCP format");
const RTCP_FMT_FIR: u8 = RtcpPacketKind::Fir
    .format()
    .expect("FIR declares an RTCP format");
const RTCP_FMT_AFB: u8 = RtcpPacketKind::Remb
    .format()
    .expect("application feedback declares an RTCP format");
const RTCP_REMB_ID: &[u8; 4] = b"REMB";
const RTCP_FIR_ENTRY_LEN: usize = 8;
const RTCP_LTR_ACK_FCI_LEN: usize = 16;
const RTCP_LTR_ACK_LEN: usize = RTCP_FEEDBACK_FIXED_LEN + RTCP_LTR_ACK_FCI_LEN;
const RTCP_LTR_ACK_FLAG_FRAME_NUMBER: u8 = 0x01;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RtcpFeedbackRef<'a> {
    SenderReport(SenderReportInput),
    ReceiverReport {
        reporter_ssrc: u32,
        reports: &'a [ReceiverReportEntry],
    },
    Remb {
        sender_ssrc: u32,
        media_ssrc: u32,
        bitrate_bps: u32,
    },
    TransportCc {
        packet_status_count: u16,
    },
    Pli {
        sender_ssrc: u32,
        media_ssrc: u32,
    },
    Fir {
        sender_ssrc: u32,
        entries: &'a [FullIntraRequestEntry],
    },
    Nack {
        sender_ssrc: u32,
        media_ssrc: u32,
        lost: &'a [u16],
    },
    LtrAck {
        sender_ssrc: u32,
        media_ssrc: u32,
        reference_rtp_timestamp: u32,
        reference_frame_number: Option<u32>,
    },
}

#[derive(Debug, Clone)]
pub struct RtcpFeedbackScratch {
    reports: [ReceiverReportEntry; RTCP_REPORTS_MAX],
    fir_entries: [FullIntraRequestEntry; RTCP_FEEDBACK_MAX],
    lost: [u16; RTCP_NACK_SEQUENCES_MAX],
    transport_cc: TransportCcFeedbackScratch,
}

impl Default for RtcpFeedbackScratch {
    fn default() -> Self {
        Self {
            reports: [ReceiverReportEntry::default(); RTCP_REPORTS_MAX],
            fir_entries: [FullIntraRequestEntry::default(); RTCP_FEEDBACK_MAX],
            lost: [0; RTCP_NACK_SEQUENCES_MAX],
            transport_cc: TransportCcFeedbackScratch::default(),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RtcpFeedbackVisit<'a> {
    Feedback(RtcpFeedbackRef<'a>),
    TransportCc(TransportCcFeedbackRef<'a>),
}

pub fn visit_feedback_with_transport_cc<F>(
    datagram: &[u8],
    scratch: &mut RtcpFeedbackScratch,
    mut visitor: F,
) -> Result<usize, VoiceRtpError>
where
    F: FnMut(RtcpFeedbackVisit<'_>),
{
    if datagram.is_empty() {
        return Err(VoiceRtpError::EmptyPayload);
    }
    if !rtcp_compound_is_bounded(datagram) {
        return Err(VoiceRtpError::Unmarshal);
    }
    let validated = visit_feedback_packets(datagram, scratch, &mut |_| {})?;
    let emitted = visit_feedback_packets(datagram, scratch, &mut visitor)?;
    assert_eq!(emitted, validated);
    assert!(emitted <= RTCP_FEEDBACK_MAX);
    Ok(emitted)
}

fn visit_feedback_packets<F>(
    datagram: &[u8],
    scratch: &mut RtcpFeedbackScratch,
    visitor: &mut F,
) -> Result<usize, VoiceRtpError>
where
    F: FnMut(RtcpFeedbackVisit<'_>),
{
    assert!(!datagram.is_empty());
    assert!(datagram.len().is_multiple_of(4));
    let mut offset = 0usize;
    let mut emitted = 0usize;
    while offset < datagram.len() {
        let packet_len = rtcp_packet_len(&datagram[offset..])?;
        let packet_end = offset
            .checked_add(packet_len)
            .expect("bounded RTCP packet end fits usize");
        let packet = &datagram[offset..packet_end];
        let packet = rtcp_packet_payload(packet, packet_end == datagram.len())?;
        if packet_is_transport_cc(packet) {
            let feedback = parse_transport_cc_packet(packet, &mut scratch.transport_cc)?;
            visitor(RtcpFeedbackVisit::TransportCc(feedback));
            assert!(emitted < RTCP_FEEDBACK_MAX);
            emitted += 1;
            offset = packet_end;
            continue;
        }
        if visit_feedback_packet(packet, scratch, &mut |item| {
            visitor(RtcpFeedbackVisit::Feedback(item));
        })? {
            assert!(emitted < RTCP_FEEDBACK_MAX);
            emitted += 1;
        }
        offset = packet_end;
    }
    assert!(emitted <= RTCP_FEEDBACK_MAX);
    Ok(emitted)
}

fn packet_is_transport_cc(packet: &[u8]) -> bool {
    assert!(packet.len() >= RTCP_HEADER_LEN);
    if packet[1] != RTCP_PT_RTPFB {
        return false;
    }
    packet[0] & RTCP_FMT_MASK == RTCP_FMT_TCC
}

fn rtcp_compound_is_bounded(datagram: &[u8]) -> bool {
    if !datagram.len().is_multiple_of(4) {
        return false;
    }
    let mut offset = 0usize;
    let mut packet_count = 0usize;
    while offset < datagram.len() {
        if packet_count >= RTCP_FEEDBACK_MAX {
            return false;
        }
        let Some(header_end) = offset.checked_add(RTCP_HEADER_LEN) else {
            return false;
        };
        if header_end > datagram.len() {
            return false;
        }
        if datagram[offset] >> 6 != 2 {
            return false;
        }
        let words = usize::from(u16::from_be_bytes([
            datagram[offset + 2],
            datagram[offset + 3],
        ]));
        let Some(packet_len) = words.checked_add(1).and_then(|len| len.checked_mul(4)) else {
            return false;
        };
        if packet_len < RTCP_PACKET_LEN_MIN {
            return false;
        }
        let Some(next) = offset.checked_add(packet_len) else {
            return false;
        };
        if next > datagram.len() {
            return false;
        }
        let packet = &datagram[offset..next];
        let is_final = next == datagram.len();
        if rtcp_packet_payload(packet, is_final).is_err() {
            return false;
        }
        offset = next;
        packet_count += 1;
    }
    assert!(packet_count <= RTCP_FEEDBACK_MAX);
    offset == datagram.len()
}

fn rtcp_packet_payload(packet: &[u8], is_final: bool) -> Result<&[u8], VoiceRtpError> {
    if packet.len() < RTCP_HEADER_LEN {
        return Err(VoiceRtpError::Unmarshal);
    }
    if packet[0] & RTCP_PADDING_MASK == 0 {
        return Ok(packet);
    }
    if !is_final {
        return Err(VoiceRtpError::Unmarshal);
    }
    let padding_len = usize::from(packet[packet.len() - 1]);
    if padding_len == 0 {
        return Err(VoiceRtpError::Unmarshal);
    }
    let payload_len_max = packet.len() - RTCP_HEADER_LEN;
    if padding_len > payload_len_max {
        return Err(VoiceRtpError::Unmarshal);
    }
    let payload_end = packet.len() - padding_len;
    assert!(payload_end >= RTCP_HEADER_LEN);
    assert!(payload_end < packet.len());
    Ok(&packet[..payload_end])
}

fn rtcp_packet_len(packet: &[u8]) -> Result<usize, VoiceRtpError> {
    if packet.len() < RTCP_HEADER_LEN {
        return Err(VoiceRtpError::Unmarshal);
    }
    let words = usize::from(u16::from_be_bytes([packet[2], packet[3]]));
    let packet_len = words
        .checked_add(1)
        .and_then(|len| len.checked_mul(4))
        .ok_or(VoiceRtpError::Unmarshal)?;
    if packet_len < RTCP_PACKET_LEN_MIN {
        return Err(VoiceRtpError::Unmarshal);
    }
    if packet_len > packet.len() {
        return Err(VoiceRtpError::Unmarshal);
    }
    assert!(packet_len >= RTCP_HEADER_LEN);
    Ok(packet_len)
}

fn visit_feedback_packet<F>(
    packet: &[u8],
    scratch: &mut RtcpFeedbackScratch,
    visitor: &mut F,
) -> Result<bool, VoiceRtpError>
where
    F: FnMut(RtcpFeedbackRef<'_>),
{
    let count_or_fmt = packet[0] & RTCP_FMT_MASK;
    match packet[1] {
        RTCP_PT_SR => visit_sender_report(packet, visitor),
        RTCP_PT_RR => visit_receiver_report(packet, usize::from(count_or_fmt), scratch, visitor),
        RTCP_PT_RTPFB => visit_transport_feedback(packet, count_or_fmt, scratch, visitor),
        RTCP_PT_PSFB => visit_payload_feedback(packet, count_or_fmt, scratch, visitor),
        _ => Ok(false),
    }
}

fn visit_sender_report<F>(packet: &[u8], visitor: &mut F) -> Result<bool, VoiceRtpError>
where
    F: FnMut(RtcpFeedbackRef<'_>),
{
    if packet.len() < RTCP_SR_FIXED_LEN {
        return Err(VoiceRtpError::Unmarshal);
    }
    let report_count = usize::from(packet[0] & RTCP_FMT_MASK);
    let reports_len = report_count
        .checked_mul(RTCP_REPORT_BLOCK_LEN)
        .ok_or(VoiceRtpError::Unmarshal)?;
    let need = RTCP_SR_FIXED_LEN
        .checked_add(reports_len)
        .ok_or(VoiceRtpError::Unmarshal)?;
    if packet.len() < need {
        return Err(VoiceRtpError::Unmarshal);
    }
    let sender_ssrc = read_u32(packet, 4);
    if sender_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    for index in 0..report_count {
        let offset = RTCP_SR_FIXED_LEN + index * RTCP_REPORT_BLOCK_LEN;
        if read_u32(packet, offset) == 0 {
            return Err(VoiceRtpError::SsrcZero);
        }
    }
    visitor(RtcpFeedbackRef::SenderReport(SenderReportInput {
        ssrc: sender_ssrc,
        ntp_time: read_u64(packet, 8),
        rtp_time: read_u32(packet, 16),
        packet_count: read_u32(packet, 20),
        octet_count: read_u32(packet, 24),
    }));
    Ok(true)
}

fn visit_receiver_report<F>(
    packet: &[u8],
    report_count: usize,
    scratch: &mut RtcpFeedbackScratch,
    visitor: &mut F,
) -> Result<bool, VoiceRtpError>
where
    F: FnMut(RtcpFeedbackRef<'_>),
{
    if report_count > RTCP_REPORTS_MAX {
        return Err(VoiceRtpError::TooManyReports {
            len: report_count,
            limit: RTCP_REPORTS_MAX,
        });
    }
    let reports_len = report_count
        .checked_mul(RTCP_REPORT_BLOCK_LEN)
        .ok_or(VoiceRtpError::Unmarshal)?;
    let need = RTCP_RR_FIXED_LEN
        .checked_add(reports_len)
        .ok_or(VoiceRtpError::Unmarshal)?;
    if packet.len() < need {
        return Err(VoiceRtpError::Unmarshal);
    }
    let reporter_ssrc = read_u32(packet, 4);
    if reporter_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    for (index, slot) in scratch.reports[..report_count].iter_mut().enumerate() {
        let offset = RTCP_RR_FIXED_LEN + index * RTCP_REPORT_BLOCK_LEN;
        let report = read_report_block(packet, offset);
        if report.source_ssrc == 0 {
            return Err(VoiceRtpError::SsrcZero);
        }
        *slot = report;
    }
    visitor(RtcpFeedbackRef::ReceiverReport {
        reporter_ssrc,
        reports: &scratch.reports[..report_count],
    });
    Ok(true)
}

fn visit_transport_feedback<F>(
    packet: &[u8],
    fmt: u8,
    scratch: &mut RtcpFeedbackScratch,
    visitor: &mut F,
) -> Result<bool, VoiceRtpError>
where
    F: FnMut(RtcpFeedbackRef<'_>),
{
    match fmt {
        RTCP_FMT_NACK => visit_nack(packet, scratch, visitor),
        RTCP_FMT_TCC => visit_transport_cc(packet, scratch, visitor),
        _ => Ok(false),
    }
}

fn visit_payload_feedback<F>(
    packet: &[u8],
    fmt: u8,
    scratch: &mut RtcpFeedbackScratch,
    visitor: &mut F,
) -> Result<bool, VoiceRtpError>
where
    F: FnMut(RtcpFeedbackRef<'_>),
{
    match fmt {
        RTCP_FMT_PLI => visit_pli(packet, visitor),
        RTCP_FMT_FIR => visit_fir(packet, scratch, visitor),
        RTCP_FMT_AFB => visit_application_feedback(packet, visitor),
        _ => Ok(false),
    }
}

fn visit_application_feedback<F>(packet: &[u8], visitor: &mut F) -> Result<bool, VoiceRtpError>
where
    F: FnMut(RtcpFeedbackRef<'_>),
{
    if packet.len() < RTCP_FEEDBACK_FIXED_LEN + 4 {
        return Ok(false);
    }
    let name = &packet[12..16];
    if name == RTCP_REMB_ID {
        return visit_remb(packet, visitor);
    }
    if name == RTCP_LTR_ACK_ID {
        return visit_ltr_ack(packet, visitor);
    }
    Ok(false)
}

fn visit_ltr_ack<F>(packet: &[u8], visitor: &mut F) -> Result<bool, VoiceRtpError>
where
    F: FnMut(RtcpFeedbackRef<'_>),
{
    if packet.len() != RTCP_LTR_ACK_LEN {
        return Err(VoiceRtpError::Unmarshal);
    }
    let sender_ssrc = read_u32(packet, 4);
    let media_ssrc = read_u32(packet, 8);
    if sender_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    if media_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    let flags = packet[16];
    if flags & !RTCP_LTR_ACK_FLAG_FRAME_NUMBER != 0 {
        return Err(VoiceRtpError::Unmarshal);
    }
    if packet[17..20] != [0; 3] {
        return Err(VoiceRtpError::Unmarshal);
    }
    let reference_frame_number = if flags & RTCP_LTR_ACK_FLAG_FRAME_NUMBER != 0 {
        Some(read_u32(packet, 24))
    } else {
        if packet[24..28] != [0; 4] {
            return Err(VoiceRtpError::Unmarshal);
        }
        None
    };
    visitor(RtcpFeedbackRef::LtrAck {
        sender_ssrc,
        media_ssrc,
        reference_rtp_timestamp: read_u32(packet, 20),
        reference_frame_number,
    });
    Ok(true)
}

fn visit_pli<F>(packet: &[u8], visitor: &mut F) -> Result<bool, VoiceRtpError>
where
    F: FnMut(RtcpFeedbackRef<'_>),
{
    if packet.len() != RTCP_FEEDBACK_FIXED_LEN {
        return Err(VoiceRtpError::Unmarshal);
    }
    let sender_ssrc = read_u32(packet, 4);
    let media_ssrc = read_u32(packet, 8);
    if sender_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    if media_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    visitor(RtcpFeedbackRef::Pli {
        sender_ssrc,
        media_ssrc,
    });
    Ok(true)
}

fn visit_fir<F>(
    packet: &[u8],
    scratch: &mut RtcpFeedbackScratch,
    visitor: &mut F,
) -> Result<bool, VoiceRtpError>
where
    F: FnMut(RtcpFeedbackRef<'_>),
{
    if packet.len() < RTCP_FEEDBACK_FIXED_LEN + RTCP_FIR_ENTRY_LEN {
        return Err(VoiceRtpError::Unmarshal);
    }
    let fci_len = packet.len() - RTCP_FEEDBACK_FIXED_LEN;
    if !fci_len.is_multiple_of(RTCP_FIR_ENTRY_LEN) {
        return Err(VoiceRtpError::Unmarshal);
    }
    let entry_count = fci_len / RTCP_FIR_ENTRY_LEN;
    if entry_count > RTCP_FEEDBACK_MAX {
        return Err(VoiceRtpError::TooManyFirEntries {
            len: entry_count,
            limit: RTCP_FEEDBACK_MAX,
        });
    }
    let sender_ssrc = read_u32(packet, 4);
    if sender_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    if read_u32(packet, 8) != 0 {
        return Err(VoiceRtpError::Unmarshal);
    }
    for (index, slot) in scratch.fir_entries[..entry_count].iter_mut().enumerate() {
        let offset = RTCP_FEEDBACK_FIXED_LEN + index * RTCP_FIR_ENTRY_LEN;
        let media_ssrc = read_u32(packet, offset);
        if media_ssrc == 0 {
            return Err(VoiceRtpError::SsrcZero);
        }
        if packet[offset + 5..offset + RTCP_FIR_ENTRY_LEN] != [0; 3] {
            return Err(VoiceRtpError::Unmarshal);
        }
        *slot = FullIntraRequestEntry {
            media_ssrc,
            sequence_number: packet[offset + 4],
        };
    }
    visitor(RtcpFeedbackRef::Fir {
        sender_ssrc,
        entries: &scratch.fir_entries[..entry_count],
    });
    Ok(true)
}

fn visit_nack<F>(
    packet: &[u8],
    scratch: &mut RtcpFeedbackScratch,
    visitor: &mut F,
) -> Result<bool, VoiceRtpError>
where
    F: FnMut(RtcpFeedbackRef<'_>),
{
    if packet.len() < RTCP_FEEDBACK_FIXED_LEN {
        return Err(VoiceRtpError::Unmarshal);
    }
    let feedback_len = packet.len() - RTCP_FEEDBACK_FIXED_LEN;
    if feedback_len == 0 {
        return Err(VoiceRtpError::Unmarshal);
    }
    if !feedback_len.is_multiple_of(4) {
        return Err(VoiceRtpError::Unmarshal);
    }
    let sender_ssrc = read_u32(packet, 4);
    let media_ssrc = read_u32(packet, 8);
    if sender_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    if media_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    let mut lost_len = 0usize;
    let mut offset = RTCP_FEEDBACK_FIXED_LEN;
    while offset < packet.len() {
        let pair_end = offset.checked_add(4).ok_or(VoiceRtpError::Unmarshal)?;
        if pair_end > packet.len() {
            return Err(VoiceRtpError::Unmarshal);
        }
        push_nack_pair(packet, offset, &mut scratch.lost, &mut lost_len)?;
        offset = pair_end;
    }
    visitor(RtcpFeedbackRef::Nack {
        sender_ssrc,
        media_ssrc,
        lost: &scratch.lost[..lost_len],
    });
    Ok(true)
}

fn visit_remb<F>(packet: &[u8], visitor: &mut F) -> Result<bool, VoiceRtpError>
where
    F: FnMut(RtcpFeedbackRef<'_>),
{
    if packet.len() != RTCP_REMB_LEN {
        return Err(VoiceRtpError::Unmarshal);
    }
    if &packet[12..16] != RTCP_REMB_ID {
        return Ok(false);
    }
    if read_u32(packet, 8) != 0 {
        return Err(VoiceRtpError::Unmarshal);
    }
    if packet[16] != RTCP_REMB_SSRC_COUNT {
        return Err(VoiceRtpError::Unmarshal);
    }
    let sender_ssrc = read_u32(packet, 4);
    let media_ssrc = read_u32(packet, 20);
    if sender_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    if media_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    visitor(RtcpFeedbackRef::Remb {
        sender_ssrc,
        media_ssrc,
        bitrate_bps: parse_remb_bitrate(packet)?,
    });
    Ok(true)
}

fn visit_transport_cc<F>(
    packet: &[u8],
    scratch: &mut RtcpFeedbackScratch,
    visitor: &mut F,
) -> Result<bool, VoiceRtpError>
where
    F: FnMut(RtcpFeedbackRef<'_>),
{
    let feedback = parse_transport_cc_packet(packet, &mut scratch.transport_cc)?;
    visitor(RtcpFeedbackRef::TransportCc {
        packet_status_count: feedback.packet_status_count,
    });
    Ok(true)
}

fn read_report_block(packet: &[u8], offset: usize) -> ReceiverReportEntry {
    ReceiverReportEntry {
        source_ssrc: read_u32(packet, offset),
        fraction_lost: packet[offset + 4],
        total_lost: read_i24(packet, offset + 5),
        last_sequence_number: read_u32(packet, offset + 8),
        jitter: read_u32(packet, offset + 12),
        last_sender_report: read_u32(packet, offset + 16),
        delay: read_u32(packet, offset + 20),
    }
}

fn push_nack_pair(
    packet: &[u8],
    offset: usize,
    lost: &mut [u16],
    lost_len: &mut usize,
) -> Result<(), VoiceRtpError> {
    let packet_id = read_u16(packet, offset);
    push_lost_sequence(packet_id, lost, lost_len)?;
    let bitmask = read_u16(packet, offset + 2);
    for bit in 0..16 {
        if bitmask & (1 << bit) == 0 {
            continue;
        }
        let sequence = packet_id.wrapping_add(bit + 1);
        push_lost_sequence(sequence, lost, lost_len)?;
    }
    Ok(())
}

fn push_lost_sequence(
    sequence: u16,
    lost: &mut [u16],
    lost_len: &mut usize,
) -> Result<(), VoiceRtpError> {
    if *lost_len >= RTCP_NACK_SEQUENCES_MAX {
        return Err(VoiceRtpError::TooManyNacks {
            len: lost_len
                .checked_add(1)
                .expect("bounded RTCP NACK count fits usize"),
            limit: RTCP_NACK_SEQUENCES_MAX,
        });
    }
    lost[*lost_len] = sequence;
    *lost_len += 1;
    assert!(*lost_len <= RTCP_NACK_SEQUENCES_MAX);
    Ok(())
}

fn parse_remb_bitrate(packet: &[u8]) -> Result<u32, VoiceRtpError> {
    let exponent = packet[17] >> 2;
    let mantissa = u32::from(packet[17] & 0x03) << 16;
    let mantissa = mantissa | u32::from(packet[18]) << 8;
    let mantissa = mantissa | u32::from(packet[19]);
    if mantissa == 0 {
        return Ok(0);
    }
    let exponent_bits = u32::from(exponent);
    if exponent_bits >= u32::BITS {
        return Err(VoiceRtpError::RembBitrateOutOfRange { exponent, mantissa });
    }
    if mantissa > REMB_BITRATE_BPS_MAX >> exponent_bits {
        return Err(VoiceRtpError::RembBitrateOutOfRange { exponent, mantissa });
    }
    Ok(mantissa << exponent_bits)
}

fn read_u16(packet: &[u8], offset: usize) -> u16 {
    u16::from_be_bytes([packet[offset], packet[offset + 1]])
}

fn read_u24(packet: &[u8], offset: usize) -> u32 {
    u32::from_be_bytes([0, packet[offset], packet[offset + 1], packet[offset + 2]])
}

fn read_i24(packet: &[u8], offset: usize) -> i32 {
    let unsigned = read_u24(packet, offset);
    if unsigned & 0x0080_0000 == 0 {
        return i32::try_from(unsigned).expect("positive signed 24-bit value fits i32");
    }
    i32::from_be_bytes((unsigned | 0xFF00_0000).to_be_bytes())
}

fn read_u32(packet: &[u8], offset: usize) -> u32 {
    u32::from_be_bytes([
        packet[offset],
        packet[offset + 1],
        packet[offset + 2],
        packet[offset + 3],
    ])
}

fn read_u64(packet: &[u8], offset: usize) -> u64 {
    u64::from_be_bytes([
        packet[offset],
        packet[offset + 1],
        packet[offset + 2],
        packet[offset + 3],
        packet[offset + 4],
        packet[offset + 5],
        packet[offset + 6],
        packet[offset + 7],
    ])
}
