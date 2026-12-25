// SPDX-License-Identifier: AGPL-3.0-or-later

use std::net::IpAddr;
use std::time::Duration;

use ipnet::IpNet;

const CLOUDFLARE_RANGES: [&str; 22] = [
    "173.245.48.0/20",
    "103.21.244.0/22",
    "103.22.200.0/22",
    "103.31.4.0/22",
    "141.101.64.0/18",
    "108.162.192.0/18",
    "190.93.240.0/20",
    "188.114.96.0/20",
    "197.234.240.0/22",
    "198.41.128.0/17",
    "162.158.0.0/15",
    "104.16.0.0/13",
    "104.24.0.0/14",
    "172.64.0.0/13",
    "131.0.72.0/22",
    "2400:cb00::/32",
    "2606:4700::/32",
    "2803:f800::/32",
    "2405:b500::/32",
    "2405:8100::/32",
    "2a06:98c0::/29",
    "2c0f:f248::/32",
];

const LOOKUP_TIMEOUT: Duration = Duration::from_secs(10);

pub fn is_cloudflare(address: IpAddr) -> bool {
    CLOUDFLARE_RANGES.iter().any(|range| {
        range
            .parse::<IpNet>()
            .is_ok_and(|network| network.contains(&address))
    })
}

pub fn public_bind(address: IpAddr) -> Option<IpAddr> {
    let local = match address {
        IpAddr::V4(v4) => {
            v4.is_private()
                || v4.is_loopback()
                || v4.is_link_local()
                || v4.is_unspecified()
                || v4.octets()[0] == 100 && v4.octets()[1] & 0xc0 == 64
        }
        IpAddr::V6(v6) => {
            v6.is_loopback()
                || v6.is_unspecified()
                || v6.is_unique_local()
                || v6.is_unicast_link_local()
        }
    };
    (!local).then_some(address)
}

fn listed(addresses: &[IpAddr]) -> String {
    addresses
        .iter()
        .map(ToString::to_string)
        .collect::<Vec<_>>()
        .join(", ")
}

pub fn check(name: &str, resolved: &[IpAddr], own: &[IpAddr]) -> Result<(), String> {
    if let Some(proxy) = resolved.iter().copied().find(|ip| is_cloudflare(*ip)) {
        return Err(format!(
            "media host is proxied: {name} resolves to {proxy}, a Cloudflare address, and QUIC media can't pass a proxy"
        ));
    }
    let foreign: Vec<IpAddr> = resolved
        .iter()
        .copied()
        .filter(|ip| own.iter().any(|mine| mine.is_ipv4() == ip.is_ipv4()) && !own.contains(ip))
        .collect();
    if foreign.is_empty() {
        return Ok(());
    }
    Err(format!(
        "media host is proxied: {name} resolves to {}, not to this node's {}",
        listed(&foreign),
        listed(own)
    ))
}

pub async fn warn_if_proxied(name: String, port: u16, own: Vec<IpAddr>) {
    let lookup = tokio::time::timeout(
        LOOKUP_TIMEOUT,
        tokio::net::lookup_host((name.as_str(), port)),
    )
    .await;
    let Ok(Ok(addresses)) = lookup else {
        return;
    };
    let resolved: Vec<IpAddr> = addresses.map(|address| address.ip()).collect();
    if let Err(problem) = check(&name, &resolved, &own) {
        tracing::warn!(
            event = "voice_media_host_proxied",
            host = %name,
            "{problem}"
        );
    }
}
