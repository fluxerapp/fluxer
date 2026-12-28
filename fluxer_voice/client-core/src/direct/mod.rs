// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod ice;
pub mod interfaces;
pub mod link;
pub mod netmon;
pub mod stun;
pub mod turn;

use std::net::SocketAddr;
use std::time::Instant;

use ice::{IceAgent, IceTransmit, Route, SocketId};
use turn::{TurnClient, TurnEvent};

pub struct Relay {
    pub socket: SocketId,
    pub client: TurnClient,
    pub servers_rev: u32,
    pub retiring: bool,
    pub held: bool,
}

impl std::fmt::Debug for Relay {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("Relay")
            .field("socket", &self.socket)
            .field("servers_rev", &self.servers_rev)
            .field("retiring", &self.retiring)
            .field("held", &self.held)
            .finish_non_exhaustive()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RelayEvent {
    pub socket: SocketId,
    pub servers_rev: u32,
}

#[derive(Debug)]
pub struct LinkCore {
    pub agent: IceAgent,
    pub relays: Vec<Relay>,
    pub turn_events: Vec<(RelayEvent, TurnEvent)>,
}

pub struct Outgoing {
    pub socket: SocketId,
    pub destination: SocketAddr,
    pub bytes: Vec<u8>,
    pub route: Option<Route>,
}

impl std::fmt::Debug for Outgoing {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("Outgoing")
            .field("socket", &self.socket)
            .field("len", &self.bytes.len())
            .finish_non_exhaustive()
    }
}

impl LinkCore {
    #[must_use]
    pub fn new(agent: IceAgent) -> Self {
        Self {
            agent,
            relays: Vec::new(),
            turn_events: Vec::new(),
        }
    }

    #[must_use]
    pub fn relay(&self, socket: SocketId) -> Option<&Relay> {
        self.relays.iter().find(|relay| relay.socket == socket)
    }

    pub fn remove_relays(&mut self, mut remove: impl FnMut(&Relay) -> bool) {
        let mut released = 0usize;
        self.relays.retain(|relay| {
            if !remove(relay) {
                return true;
            }
            if relay.held {
                released += 1;
            }
            false
        });
        for _ in 0..released {
            self.agent.gather_release();
        }
    }

    pub fn relay_mut(&mut self, socket: SocketId) -> Option<&mut Relay> {
        self.relays.iter_mut().find(|relay| relay.socket == socket)
    }

    pub fn collect_events(&mut self) {
        for relay in &mut self.relays {
            while let Some(event) = relay.client.poll_event() {
                self.turn_events.push((
                    RelayEvent {
                        socket: relay.socket,
                        servers_rev: relay.servers_rev,
                    },
                    event,
                ));
            }
        }
    }

    pub fn drain_outgoing(&mut self, out: &mut Vec<Outgoing>) {
        while let Some(IceTransmit { route, bytes }) = self.agent.poll_transmit() {
            if route.relay {
                let Some(relay) = self.relay(route.socket) else {
                    continue;
                };
                let Some(wrapped) = relay.client.send_indication(route.remote, &bytes) else {
                    continue;
                };
                out.push(Outgoing {
                    socket: route.socket,
                    destination: relay.client.server(),
                    bytes: wrapped,
                    route: Some(route),
                });
            } else {
                out.push(Outgoing {
                    socket: route.socket,
                    destination: route.remote,
                    bytes,
                    route: Some(route),
                });
            }
        }
        for relay in &mut self.relays {
            while let Some(bytes) = relay.client.poll_transmit() {
                out.push(Outgoing {
                    socket: relay.socket,
                    destination: relay.client.server(),
                    bytes,
                    route: None,
                });
            }
        }
        self.collect_events();
    }

    #[must_use]
    pub fn next_timeout(&self, pacer: &ice::CheckPacer) -> Option<Instant> {
        let mut next = self.agent.poll_timeout(pacer);
        for relay in &self.relays {
            if let Some(at) = relay.client.poll_timeout() {
                next = Some(next.map_or(at, |current| current.min(at)));
            }
        }
        next
    }

    pub fn handle_timeout(&mut self, now: Instant, pacer: &mut ice::CheckPacer) {
        self.agent.handle_timeout(now, pacer);
        for relay in &mut self.relays {
            relay.client.handle_timeout(now);
        }
        self.collect_events();
    }
}
