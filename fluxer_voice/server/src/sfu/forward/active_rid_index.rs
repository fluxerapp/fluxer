// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, HashMap};
use std::sync::Arc;

use crate::sfu::session::{SessionKey, TrackSource};

#[derive(Default)]
struct PublisherActiveRids {
    camera: BTreeMap<Arc<str>, usize>,
    screen: BTreeMap<Arc<str>, usize>,
    camera_edges: BTreeMap<SessionKey, Vec<Arc<str>>>,
    screen_edges: BTreeMap<SessionKey, Vec<Arc<str>>>,
}

impl PublisherActiveRids {
    fn source(&self, source: TrackSource) -> &BTreeMap<Arc<str>, usize> {
        match source {
            TrackSource::Camera => &self.camera,
            TrackSource::ScreenVideo => &self.screen,
            TrackSource::Mic | TrackSource::ScreenAudio | TrackSource::Rtx => {
                unreachable!("active rid indexing requires a video source")
            }
        }
    }

    fn source_mut(&mut self, source: TrackSource) -> &mut BTreeMap<Arc<str>, usize> {
        match source {
            TrackSource::Camera => &mut self.camera,
            TrackSource::ScreenVideo => &mut self.screen,
            TrackSource::Mic | TrackSource::ScreenAudio | TrackSource::Rtx => {
                unreachable!("active rid indexing requires a video source")
            }
        }
    }

    fn edges_mut(&mut self, source: TrackSource) -> &mut BTreeMap<SessionKey, Vec<Arc<str>>> {
        match source {
            TrackSource::Camera => &mut self.camera_edges,
            TrackSource::ScreenVideo => &mut self.screen_edges,
            TrackSource::Mic | TrackSource::ScreenAudio | TrackSource::Rtx => {
                unreachable!("active rid indexing requires a video source")
            }
        }
    }

    fn is_empty(&self) -> bool {
        self.camera.is_empty()
            && self.screen.is_empty()
            && self.camera_edges.is_empty()
            && self.screen_edges.is_empty()
    }
}

#[derive(Default)]
pub(super) struct ActiveRidIndex {
    publishers: HashMap<SessionKey, PublisherActiveRids>,
}

impl ActiveRidIndex {
    pub(super) fn active(&self, publisher: &SessionKey, source: TrackSource) -> Vec<Arc<str>> {
        self.publishers
            .get(publisher)
            .map(|entry| entry.source(source).keys().cloned().collect())
            .unwrap_or_default()
    }

    pub(super) fn replace_publisher(
        &mut self,
        publisher: &SessionKey,
        camera_edges: BTreeMap<SessionKey, Vec<Arc<str>>>,
        screen_edges: BTreeMap<SessionKey, Vec<Arc<str>>>,
    ) {
        let mut entry = PublisherActiveRids {
            camera_edges,
            screen_edges,
            ..PublisherActiveRids::default()
        };
        for rid in entry.camera_edges.values().flatten() {
            let count = entry.camera.entry(rid.clone()).or_default();
            *count = count
                .checked_add(1)
                .expect("active rid subscriber count exhausted");
        }
        for rid in entry.screen_edges.values().flatten() {
            let count = entry.screen.entry(rid.clone()).or_default();
            *count = count
                .checked_add(1)
                .expect("active rid subscriber count exhausted");
        }
        if entry.is_empty() {
            self.publishers.remove(publisher);
        } else {
            self.publishers.insert(publisher.clone(), entry);
        }
    }

    pub(super) fn replace_edge(
        &mut self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        source: TrackSource,
        current: Vec<Arc<str>>,
    ) {
        let entry = self.publishers.entry(publisher.clone()).or_default();
        let previous = entry
            .edges_mut(source)
            .remove(subscriber)
            .unwrap_or_default();
        for rid in previous {
            let counts = entry.source_mut(source);
            let count = counts
                .get_mut(&rid)
                .expect("active rid contribution must exist");
            *count = count
                .checked_sub(1)
                .expect("active rid contribution must remain positive");
            if *count == 0 {
                counts.remove(&rid);
            }
        }
        for rid in &current {
            let count = entry.source_mut(source).entry(rid.clone()).or_default();
            *count = count
                .checked_add(1)
                .expect("active rid subscriber count exhausted");
        }
        if !current.is_empty() {
            entry.edges_mut(source).insert(subscriber.clone(), current);
        }
        if entry.is_empty() {
            self.publishers.remove(publisher);
        }
    }

    pub(super) fn remove_publisher(&mut self, publisher: &SessionKey) {
        self.publishers.remove(publisher);
    }
}
