// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::server::response::{MediaBytesResponse, media_bytes_response};
use axum::{
    http::{HeaderMap, Method, header},
    response::Response,
};
use bytes::Bytes;

const DEFAULT_SOUND_CONTENT_TYPE: &str = "audio/mpeg";

macro_rules! default_sound {
    ($id:literal, $slug:literal) => {
        (
            concat!("soundboard-sounds/", $id),
            include_bytes!(concat!(
                "../../assets/soundboard-default-sounds/",
                $slug,
                ".mp3"
            ))
            .as_slice(),
        )
    };
}

const DEFAULT_SOUNDS: [(&str, &[u8]); 14] = [
    default_sound!(1, "duck-quack"),
    default_sound!(2, "air-horn"),
    default_sound!(3, "crickets"),
    default_sound!(4, "golf-clap"),
    default_sound!(5, "sad-trombone"),
    default_sound!(6, "rimshot"),
    default_sound!(7, "cheer"),
    default_sound!(8, "applause"),
    default_sound!(9, "drumroll"),
    default_sound!(10, "record-scratch"),
    default_sound!(11, "gasp"),
    default_sound!(12, "laugh-track"),
    default_sound!(13, "boing"),
    default_sound!(14, "fanfare"),
];

pub(in crate::server) fn default_sound_bytes(key: &str) -> Option<&'static [u8]> {
    DEFAULT_SOUNDS
        .iter()
        .find(|(sound_key, _)| *sound_key == key)
        .map(|(_, bytes)| *bytes)
}

pub(in crate::server) fn serve_default_sound(
    method: Method,
    bytes: &'static [u8],
    headers: &HeaderMap,
) -> Response {
    media_bytes_response(MediaBytesResponse {
        method,
        data: Bytes::from_static(bytes),
        content_type: DEFAULT_SOUND_CONTENT_TYPE,
        range_header: headers.get(header::RANGE).and_then(|v| v.to_str().ok()),
        disposition: None,
    })
}
