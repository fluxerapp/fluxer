// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashSet;
use std::sync::{Mutex, PoisonError};

use super::formats::DmabufPolicy;
use super::policy::{PortalFailure, RestoreToken};

pub trait ShareOpener {
    type Share;
    type Stream;
    type StreamError;

    fn open_share(
        &mut self,
        restore_token: Option<RestoreToken>,
    ) -> Result<Self::Share, PortalFailure>;

    fn issued_token(share: &Self::Share) -> Option<RestoreToken>;

    fn open_stream(
        &mut self,
        share: &mut Self::Share,
        dmabuf: DmabufPolicy,
    ) -> Result<Self::Stream, Self::StreamError>;

    fn closed_during_negotiation(error: &Self::StreamError) -> bool;

    fn close_share(&mut self, share: Self::Share);
}

#[derive(Debug)]
pub struct Opened<S, T> {
    pub share: S,
    pub stream: T,
    pub dmabuf_downgraded: bool,
}

#[derive(Debug, PartialEq, Eq)]
pub enum OpenFailure<E> {
    Portal(PortalFailure),
    Stream {
        error: E,
        restore_token: Option<RestoreToken>,
    },
}

pub type OpenResult<O> = Result<
    Opened<<O as ShareOpener>::Share, <O as ShareOpener>::Stream>,
    OpenFailure<<O as ShareOpener>::StreamError>,
>;

pub fn open_with_dmabuf_fallback<O: ShareOpener>(
    opener: &mut O,
    restore_token: Option<RestoreToken>,
    dmabuf: DmabufPolicy,
) -> OpenResult<O> {
    let offered_dmabuf = matches!(dmabuf, DmabufPolicy::Formats(_));
    let mut share = opener
        .open_share(restore_token)
        .map_err(OpenFailure::Portal)?;
    let error = match opener.open_stream(&mut share, dmabuf) {
        Ok(stream) => {
            return Ok(Opened {
                share,
                stream,
                dmabuf_downgraded: false,
            });
        }
        Err(error) => error,
    };
    let issued = O::issued_token(&share);
    opener.close_share(share);
    if !offered_dmabuf || !O::closed_during_negotiation(&error) || issued.is_none() {
        return Err(OpenFailure::Stream {
            error,
            restore_token: issued,
        });
    }
    let mut share = opener.open_share(issued).map_err(OpenFailure::Portal)?;
    match opener.open_stream(&mut share, DmabufPolicy::Disabled) {
        Ok(stream) => Ok(Opened {
            share,
            stream,
            dmabuf_downgraded: true,
        }),
        Err(error) => {
            let restore_token = O::issued_token(&share);
            opener.close_share(share);
            Err(OpenFailure::Stream {
                error,
                restore_token,
            })
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct DowngradeKey {
    pub desktop: String,
    pub encoder: &'static str,
}

impl DowngradeKey {
    pub fn current(encoder: &'static str) -> Self {
        Self {
            desktop: std::env::var("XDG_CURRENT_DESKTOP").unwrap_or_default(),
            encoder,
        }
    }
}

static DOWNGRADED: Mutex<Option<HashSet<DowngradeKey>>> = Mutex::new(None);

pub fn remember_dmabuf_downgrade(key: DowngradeKey) {
    DOWNGRADED
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .get_or_insert_with(HashSet::new)
        .insert(key);
}

pub fn dmabuf_downgraded(key: &DowngradeKey) -> bool {
    DOWNGRADED
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .as_ref()
        .is_some_and(|keys| keys.contains(key))
}
