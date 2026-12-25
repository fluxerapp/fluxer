// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::sfu::media_write_epoch::MediaWriteBarrier;

pub(super) async fn await_media_write_barriers(barriers: Vec<MediaWriteBarrier>) {
    for barrier in barriers {
        barrier.wait().await;
    }
}
