// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_client_core::VideoRtpCodec;
use fluxer_voice_desktop::video::codec::encoder_name_candidates;
use fluxer_voice_desktop::video::encode::ffmpeg::encoder_present;
use fluxer_voice_desktop::video::hw_probe::{HardwareEncoders, hardware_encoders};

fn main() {
    let hardware: &HardwareEncoders = hardware_encoders();
    println!("backend\tcodec\tencoder\tcompiled\tdevice\tconfirmed");
    for status in hardware.rows() {
        let row = status.row;
        let confirmed = status.device && hardware.is_confirmed(row);
        println!(
            "{}\t{}\t{}\t{}\t{}\t{}",
            row.backend.as_str(),
            row.codec.as_str(),
            row.encoder,
            status.compiled,
            status.device,
            confirmed
        );
    }
    for codec in VideoRtpCodec::ALL {
        for &encoder in encoder_name_candidates(codec) {
            println!(
                "software\t{}\t{}\t{}\t-\t-",
                codec.as_str(),
                encoder,
                encoder_present(encoder)
            );
        }
    }
}
