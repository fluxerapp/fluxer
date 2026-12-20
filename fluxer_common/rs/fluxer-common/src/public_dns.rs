// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::public_ip::is_public_ip;
use reqwest::ClientBuilder;
use reqwest::dns::{Addrs, Name, Resolve, Resolving};
use std::net::SocketAddr;
use std::sync::Arc;
use thiserror::Error;
use tokio::net::lookup_host;

pub const MAX_PUBLIC_DNS_ADDRESSES: usize = 64;

#[derive(Clone, Copy, Debug, Error, Eq, PartialEq)]
pub enum PublicDnsError {
    #[error("host lookup failed")]
    LookupFailed,
    #[error("host resolved to no address")]
    NoAddress,
    #[error("host resolved into blocked address space")]
    BlockedAddress,
    #[error("host resolved to too many network addresses")]
    TooManyAddresses,
}

pub fn restrict_to_public(builder: ClientBuilder, private_hosts: &[String]) -> ClientBuilder {
    builder.no_proxy().dns_resolver(PublicDnsResolver {
        private_hosts: private_hosts.into(),
    })
}

struct PublicDnsResolver {
    private_hosts: Arc<[String]>,
}

impl Resolve for PublicDnsResolver {
    fn resolve(&self, name: Name) -> Resolving {
        let allow_private = is_private_host(name.as_str(), &self.private_hosts);
        let host = name.as_str().to_owned();
        Box::pin(async move {
            let looked_up = lookup_host((host.as_str(), 0))
                .await
                .map_err(|_| PublicDnsError::LookupFailed)?;
            let screened = screen(looked_up, allow_private)?;
            Ok(Box::new(screened.into_iter()) as Addrs)
        })
    }
}

pub fn is_private_host(host: &str, private_hosts: &[String]) -> bool {
    let host = host.strip_suffix('.').unwrap_or(host);
    private_hosts
        .iter()
        .any(|private| private.eq_ignore_ascii_case(host))
}

pub fn screen(
    addresses: impl Iterator<Item = SocketAddr>,
    allow_private: bool,
) -> Result<Vec<SocketAddr>, PublicDnsError> {
    let mut screened = Vec::with_capacity(MAX_PUBLIC_DNS_ADDRESSES);
    for address in addresses {
        if screened.len() == MAX_PUBLIC_DNS_ADDRESSES {
            return Err(PublicDnsError::TooManyAddresses);
        }
        if !allow_private && !is_public_ip(address.ip()) {
            return Err(PublicDnsError::BlockedAddress);
        }
        screened.push(address);
    }
    if screened.is_empty() {
        return Err(PublicDnsError::NoAddress);
    }
    Ok(screened)
}

pub fn public_dns_failure(error: &(dyn std::error::Error + 'static)) -> Option<PublicDnsError> {
    let mut current = Some(error);
    while let Some(error) = current {
        if let Some(failure) = error.downcast_ref::<PublicDnsError>() {
            return Some(*failure);
        }
        current = error.source();
    }
    None
}

#[cfg(test)]
mod tests {
    use super::*;

    fn socket_addresses(literal: &str, count: usize) -> Vec<SocketAddr> {
        let address = literal.parse().expect("test address literal parses");
        (0..count).map(|_| SocketAddr::new(address, 443)).collect()
    }

    #[test]
    fn resolved_address_sets_are_bounded_and_fail_closed() {
        assert_eq!(
            Err(PublicDnsError::NoAddress),
            screen(std::iter::empty(), false)
        );
        let at_limit = socket_addresses("93.184.216.34", MAX_PUBLIC_DNS_ADDRESSES);
        assert_eq!(Ok(at_limit.clone()), screen(at_limit.into_iter(), false));
        let over_limit = socket_addresses("93.184.216.34", MAX_PUBLIC_DNS_ADDRESSES + 1);
        assert_eq!(
            Err(PublicDnsError::TooManyAddresses),
            screen(over_limit.into_iter(), false)
        );
        let mut mixed = socket_addresses("93.184.216.34", 2);
        mixed.extend(socket_addresses("169.254.169.254", 1));
        assert_eq!(
            Err(PublicDnsError::BlockedAddress),
            screen(mixed.into_iter(), false)
        );
    }

    #[test]
    fn only_configured_private_hosts_may_resolve_into_private_space() {
        let private_hosts = ["push.internal.example".to_owned()];
        assert!(is_private_host("push.internal.example.", &private_hosts));
        assert!(is_private_host("PUSH.internal.example", &private_hosts));
        assert!(!is_private_host("evil.example", &private_hosts));
        let lan = socket_addresses("192.168.1.20", 1);
        assert_eq!(
            Err(PublicDnsError::BlockedAddress),
            screen(lan.clone().into_iter(), false)
        );
        assert_eq!(Ok(lan.clone()), screen(lan.into_iter(), true));
    }

    #[test]
    fn failures_are_found_anywhere_in_the_error_chain() {
        #[derive(Debug, Error)]
        #[error("connect failed")]
        struct Wrapper(#[source] PublicDnsError);
        assert_eq!(
            Some(PublicDnsError::BlockedAddress),
            public_dns_failure(&Wrapper(PublicDnsError::BlockedAddress))
        );
        assert_eq!(None, public_dns_failure(&std::fmt::Error));
    }

    #[tokio::test]
    async fn a_restricted_client_refuses_names_that_resolve_into_blocked_space() {
        let client = restrict_to_public(reqwest::Client::builder(), &[])
            .build()
            .expect("the client builds");
        let error = client
            .get("http://localhost/")
            .send()
            .await
            .expect_err("localhost resolves into blocked address space");
        assert_eq!(
            Some(PublicDnsError::BlockedAddress),
            public_dns_failure(&error)
        );
    }
}
