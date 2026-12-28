// SPDX-License-Identifier: AGPL-3.0-or-later

use std::io;
use std::net::{IpAddr, Ipv4Addr, Ipv6Addr, SocketAddr, UdpSocket};

use fluxer_voice_protocol::direct::VOICE_DIRECT_LOCAL_HOST_CANDIDATES_MAX;

use super::ice::NetworkCost;

pub const ADDRESSES_SCAN_MAX: usize = 256;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum InterfaceKind {
    Ethernet,
    Wifi,
    Cellular,
    Tunnel,
    Loopback,
    Other,
}

impl InterfaceKind {
    #[must_use]
    pub const fn physical(self) -> bool {
        matches!(self, Self::Ethernet | Self::Wifi)
    }

    #[must_use]
    pub const fn cost(self) -> NetworkCost {
        match self {
            Self::Ethernet => NetworkCost::Ethernet,
            Self::Wifi => NetworkCost::Wifi,
            Self::Cellular => NetworkCost::Cellular,
            Self::Tunnel => NetworkCost::Vpn,
            Self::Loopback | Self::Other => NetworkCost::Unknown,
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct LocalAddress {
    pub ip: IpAddr,
    pub ifindex: u32,
    pub kind: InterfaceKind,
    pub temporary: bool,
    pub deprecated: bool,
}

impl std::fmt::Debug for LocalAddress {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("LocalAddress")
            .field("ipv4", &self.ip.is_ipv4())
            .field("kind", &self.kind)
            .field("temporary", &self.temporary)
            .field("deprecated", &self.deprecated)
            .finish_non_exhaustive()
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct DefaultRoutes {
    pub v4: Option<IpAddr>,
    pub v6: Option<IpAddr>,
}

#[must_use]
pub fn default_route_source(target: SocketAddr) -> Option<IpAddr> {
    let bind = match target {
        SocketAddr::V4(_) => SocketAddr::new(IpAddr::V4(Ipv4Addr::UNSPECIFIED), 0),
        SocketAddr::V6(_) => SocketAddr::new(IpAddr::V6(Ipv6Addr::UNSPECIFIED), 0),
    };
    let socket = UdpSocket::bind(bind).ok()?;
    socket.connect(target).ok()?;
    let local = socket.local_addr().ok()?.ip();
    (!local.is_unspecified()).then_some(local)
}

#[must_use]
pub fn default_routes(targets: &[SocketAddr]) -> DefaultRoutes {
    let v4 = targets
        .iter()
        .find(|target| target.is_ipv4())
        .and_then(|target| default_route_source(*target));
    let v6 = targets
        .iter()
        .find(|target| target.is_ipv6())
        .and_then(|target| default_route_source(*target));
    DefaultRoutes { v4, v6 }
}

fn documentation(ip: IpAddr) -> bool {
    match ip {
        IpAddr::V4(v4) => {
            let [a, b, c, _] = v4.octets();
            matches!((a, b, c), (192, 0, 2) | (198, 51, 100) | (203, 0, 113))
        }
        IpAddr::V6(v6) => {
            let segments = v6.segments();
            segments[0] == 0x2001 && segments[1] == 0x0db8
        }
    }
}

fn shareable(ip: IpAddr) -> bool {
    if ip.is_unspecified() || ip.is_loopback() || ip.is_multicast() || documentation(ip) {
        return false;
    }
    match ip {
        IpAddr::V4(v4) => !v4.is_link_local() && !v4.is_broadcast(),
        IpAddr::V6(v6) => !v6.is_unicast_link_local() && v6.to_ipv4_mapped().is_none(),
    }
}

fn shared_cgnat(ip: Ipv4Addr) -> bool {
    let [a, b, _, _] = ip.octets();
    a == 100 && (64..128).contains(&b)
}

fn unique_local(ip: Ipv6Addr) -> bool {
    ip.segments()[0] & 0xfe00 == 0xfc00
}

#[must_use]
pub fn host_addresses(all: &[LocalAddress], defaults: DefaultRoutes) -> Vec<LocalAddress> {
    let find =
        |ip: Option<IpAddr>| ip.and_then(|ip| all.iter().copied().find(|address| address.ip == ip));
    let default_v4 = find(defaults.v4);
    let default_v6 = find(defaults.v6);
    let tunnel_default = default_v4.is_some_and(|address| address.kind == InterfaceKind::Tunnel)
        || default_v6.is_some_and(|address| address.kind == InterfaceKind::Tunnel);
    let mut chosen: Vec<LocalAddress> = Vec::with_capacity(VOICE_DIRECT_LOCAL_HOST_CANDIDATES_MAX);
    let push = |address: LocalAddress, chosen: &mut Vec<LocalAddress>| {
        if chosen.len() < VOICE_DIRECT_LOCAL_HOST_CANDIDATES_MAX
            && !chosen.iter().any(|existing| existing.ip == address.ip)
            && shareable(address.ip)
            && !address.deprecated
        {
            chosen.push(address);
        }
    };
    if let Some(address) = default_v6
        && let IpAddr::V6(v6) = address.ip
        && (address.temporary || unique_local(v6))
    {
        push(address, &mut chosen);
    }
    if let Some(address) = default_v4
        && let IpAddr::V4(v4) = address.ip
        && (!shared_cgnat(v4) || address.kind.physical())
    {
        push(address, &mut chosen);
    }
    if tunnel_default {
        return chosen;
    }
    for address in all {
        if let IpAddr::V4(v4) = address.ip
            && v4.is_private()
            && address.kind.physical()
        {
            push(*address, &mut chosen);
        }
    }
    chosen
}

pub fn local_addresses() -> io::Result<Vec<LocalAddress>> {
    platform::local_addresses()
}

#[cfg(target_os = "linux")]
mod platform {
    use std::io;
    use std::mem::size_of;
    use std::net::{IpAddr, Ipv4Addr, Ipv6Addr};

    use super::{ADDRESSES_SCAN_MAX, InterfaceKind, LocalAddress};

    const NLMSG_HDR_LEN: usize = 16;
    const NLMSG_DONE: u16 = 3;
    const NLMSG_ERROR: u16 = 2;
    const NLM_F_REQUEST: u16 = 0x01;
    const NLM_F_DUMP: u16 = 0x300;
    const RTM_GETLINK: u16 = 18;
    const RTM_NEWLINK: u16 = 16;
    const RTM_GETADDR: u16 = 22;
    const RTM_NEWADDR: u16 = 20;
    const IFLA_IFNAME: u16 = 3;
    const IFA_ADDRESS: u16 = 1;
    const IFA_LOCAL: u16 = 2;
    const IFA_FLAGS: u16 = 8;
    const IFA_F_TEMPORARY: u32 = 0x01;
    const IFA_F_DADFAILED: u32 = 0x08;
    const IFA_F_DEPRECATED: u32 = 0x20;
    const IFA_F_TENTATIVE: u32 = 0x40;
    const IFF_UP: u32 = 0x1;
    const IFF_LOOPBACK: u32 = 0x8;
    const IFF_POINTOPOINT: u32 = 0x10;
    const ARPHRD_ETHER: u16 = 1;
    const ARPHRD_PPP: u16 = 512;
    const ARPHRD_LOOPBACK: u16 = 772;
    const ARPHRD_NONE: u16 = 0xFFFE;
    const ARPHRD_TUNNEL_MIN: u16 = 768;
    const ARPHRD_TUNNEL_MAX: u16 = 779;
    const ARPHRD_RAWIP: u16 = 519;
    const RECV_BYTES: usize = 32 * 1024;
    const MESSAGES_MAX: usize = 4_096;

    struct Netlink(libc::c_int);

    impl Drop for Netlink {
        fn drop(&mut self) {
            unsafe { libc::close(self.0) };
        }
    }

    #[derive(Clone)]
    struct Link {
        index: u32,
        kind: InterfaceKind,
        up: bool,
    }

    fn open() -> io::Result<Netlink> {
        let fd = unsafe {
            libc::socket(
                libc::AF_NETLINK,
                libc::SOCK_RAW | libc::SOCK_CLOEXEC,
                libc::NETLINK_ROUTE,
            )
        };
        if fd < 0 {
            return Err(io::Error::last_os_error());
        }
        Ok(Netlink(fd))
    }

    fn request(socket: &Netlink, kind: u16, family: u8, sequence: u32) -> io::Result<()> {
        let mut message = [0u8; NLMSG_HDR_LEN + 16];
        let len = if kind == RTM_GETLINK {
            NLMSG_HDR_LEN + 16
        } else {
            NLMSG_HDR_LEN + 8
        };
        message[0..4].copy_from_slice(&u32::try_from(len).expect("request fits").to_ne_bytes());
        message[4..6].copy_from_slice(&kind.to_ne_bytes());
        message[6..8].copy_from_slice(&(NLM_F_REQUEST | NLM_F_DUMP).to_ne_bytes());
        message[8..12].copy_from_slice(&sequence.to_ne_bytes());
        message[NLMSG_HDR_LEN] = family;
        let mut address: libc::sockaddr_nl = unsafe { std::mem::zeroed() };
        address.nl_family = libc::AF_NETLINK as libc::sa_family_t;
        let sent = unsafe {
            libc::sendto(
                socket.0,
                message.as_ptr().cast(),
                len,
                0,
                (&raw const address).cast(),
                size_of::<libc::sockaddr_nl>() as libc::socklen_t,
            )
        };
        if sent < 0 {
            return Err(io::Error::last_os_error());
        }
        Ok(())
    }

    fn dump(
        socket: &Netlink,
        sequence: u32,
        mut on_message: impl FnMut(u16, &[u8]),
    ) -> io::Result<()> {
        let mut buffer = vec![0u8; RECV_BYTES];
        let mut messages = 0usize;
        loop {
            let received =
                unsafe { libc::recv(socket.0, buffer.as_mut_ptr().cast(), buffer.len(), 0) };
            if received < 0 {
                let error = io::Error::last_os_error();
                if error.kind() == io::ErrorKind::Interrupted {
                    continue;
                }
                return Err(error);
            }
            let received = usize::try_from(received).expect("recv length is non-negative");
            let mut offset = 0;
            while offset + NLMSG_HDR_LEN <= received {
                let header = &buffer[offset..];
                let len = u32::from_ne_bytes(header[0..4].try_into().expect("4 bytes")) as usize;
                let kind = u16::from_ne_bytes(header[4..6].try_into().expect("2 bytes"));
                let message_sequence =
                    u32::from_ne_bytes(header[8..12].try_into().expect("4 bytes"));
                if len < NLMSG_HDR_LEN || offset + len > received {
                    return Err(io::Error::from(io::ErrorKind::InvalidData));
                }
                messages += 1;
                if messages > MESSAGES_MAX {
                    return Err(io::Error::from(io::ErrorKind::InvalidData));
                }
                if message_sequence == sequence {
                    match kind {
                        NLMSG_DONE => return Ok(()),
                        NLMSG_ERROR => return Err(io::Error::from(io::ErrorKind::Other)),
                        _ => on_message(kind, &header[NLMSG_HDR_LEN..len]),
                    }
                }
                offset += (len + 3) & !3;
            }
        }
    }

    fn attributes(mut data: &[u8], mut on_attribute: impl FnMut(u16, &[u8])) {
        while data.len() >= 4 {
            let len = usize::from(u16::from_ne_bytes([data[0], data[1]]));
            let kind = u16::from_ne_bytes([data[2], data[3]]) & 0x3FFF;
            if len < 4 || len > data.len() {
                return;
            }
            on_attribute(kind, &data[4..len]);
            let advance = ((len + 3) & !3).min(data.len());
            data = &data[advance..];
        }
    }

    fn wireless(name: &str) -> bool {
        if name.is_empty() || name.contains('/') || name.contains("..") {
            return false;
        }
        std::path::Path::new("/sys/class/net")
            .join(name)
            .join("wireless")
            .exists()
            || std::path::Path::new("/sys/class/net")
                .join(name)
                .join("phy80211")
                .exists()
    }

    fn classify(arp: u16, flags: u32, name: &str) -> InterfaceKind {
        if flags & IFF_LOOPBACK != 0 || arp == ARPHRD_LOOPBACK {
            return InterfaceKind::Loopback;
        }
        let tunnel_name = [
            "tun",
            "tap",
            "wg",
            "tailscale",
            "ppp",
            "utun",
            "ipsec",
            "zt",
            "nordlynx",
            "proton",
            "mullvad",
        ]
        .iter()
        .any(|prefix| name.starts_with(prefix));
        if arp == ARPHRD_NONE
            || arp == ARPHRD_PPP
            || (ARPHRD_TUNNEL_MIN..=ARPHRD_TUNNEL_MAX).contains(&arp)
            || flags & IFF_POINTOPOINT != 0 && arp != ARPHRD_RAWIP
            || tunnel_name
        {
            return InterfaceKind::Tunnel;
        }
        if arp == ARPHRD_RAWIP || name.starts_with("wwan") || name.starts_with("rmnet") {
            return InterfaceKind::Cellular;
        }
        if arp == ARPHRD_ETHER {
            if wireless(name) {
                return InterfaceKind::Wifi;
            }
            if name.starts_with("docker")
                || name.starts_with("br-")
                || name.starts_with("veth")
                || name.starts_with("virbr")
            {
                return InterfaceKind::Other;
            }
            return InterfaceKind::Ethernet;
        }
        InterfaceKind::Other
    }

    pub(super) fn local_addresses() -> io::Result<Vec<LocalAddress>> {
        let socket = open()?;
        request(&socket, RTM_GETLINK, libc::AF_UNSPEC as u8, 1)?;
        let mut links: Vec<Link> = Vec::new();
        dump(&socket, 1, |kind, body| {
            if kind != RTM_NEWLINK || body.len() < 16 || links.len() >= ADDRESSES_SCAN_MAX {
                return;
            }
            let arp = u16::from_ne_bytes([body[2], body[3]]);
            let index = i32::from_ne_bytes(body[4..8].try_into().expect("4 bytes"));
            let flags = u32::from_ne_bytes(body[8..12].try_into().expect("4 bytes"));
            let mut name = String::new();
            attributes(&body[16..], |attribute, value| {
                if attribute == IFLA_IFNAME {
                    let end = value
                        .iter()
                        .position(|byte| *byte == 0)
                        .unwrap_or(value.len());
                    name = String::from_utf8_lossy(&value[..end]).into_owned();
                }
            });
            let Ok(index) = u32::try_from(index) else {
                return;
            };
            links.push(Link {
                index,
                kind: classify(arp, flags, &name),
                up: flags & IFF_UP != 0,
            });
        })?;
        request(&socket, RTM_GETADDR, libc::AF_UNSPEC as u8, 2)?;
        let mut addresses = Vec::new();
        dump(&socket, 2, |kind, body| {
            if kind != RTM_NEWADDR || body.len() < 8 || addresses.len() >= ADDRESSES_SCAN_MAX {
                return;
            }
            let family = i32::from(body[0]);
            let mut flags = u32::from(body[2]);
            let index = u32::from_ne_bytes(body[4..8].try_into().expect("4 bytes"));
            let mut address = None;
            let mut local = None;
            attributes(&body[8..], |attribute, value| match attribute {
                IFA_ADDRESS => address = parse_ip(family, value),
                IFA_LOCAL => local = parse_ip(family, value),
                IFA_FLAGS if value.len() == 4 => {
                    flags = u32::from_ne_bytes(value.try_into().expect("4 bytes"));
                }
                _ => {}
            });
            let Some(ip) = local.or(address) else {
                return;
            };
            let Some(link) = links.iter().find(|link| link.index == index) else {
                return;
            };
            if !link.up {
                return;
            }
            addresses.push(LocalAddress {
                ip,
                ifindex: index,
                kind: link.kind,
                temporary: flags & IFA_F_TEMPORARY != 0,
                deprecated: flags & (IFA_F_DEPRECATED | IFA_F_TENTATIVE | IFA_F_DADFAILED) != 0,
            });
        })?;
        Ok(addresses)
    }

    fn parse_ip(family: i32, value: &[u8]) -> Option<IpAddr> {
        match (family, value.len()) {
            (libc::AF_INET, 4) => Some(IpAddr::V4(Ipv4Addr::new(
                value[0], value[1], value[2], value[3],
            ))),
            (libc::AF_INET6, 16) => {
                let octets: [u8; 16] = value.try_into().ok()?;
                Some(IpAddr::V6(Ipv6Addr::from(octets)))
            }
            _ => None,
        }
    }
}

#[cfg(target_vendor = "apple")]
mod platform {
    use std::ffi::CStr;
    use std::io;
    use std::net::{IpAddr, Ipv4Addr, Ipv6Addr};

    use super::{ADDRESSES_SCAN_MAX, InterfaceKind, LocalAddress};

    const IFNAMSIZ: usize = 16;
    const SIOCGIFFUNCTIONALTYPE: libc::c_ulong = 0xC020_69AD;
    const SIOCGIFAFLAG_IN6: libc::c_ulong = 0xC120_6949;
    const IFRTYPE_FUNCTIONAL_LOOPBACK: u32 = 1;
    const IFRTYPE_FUNCTIONAL_WIRED: u32 = 2;
    const IFRTYPE_FUNCTIONAL_WIFI_INFRA: u32 = 3;
    const IFRTYPE_FUNCTIONAL_WIFI_AWDL: u32 = 4;
    const IFRTYPE_FUNCTIONAL_CELLULAR: u32 = 5;
    const IFRTYPE_FUNCTIONAL_INTCOPROC: u32 = 6;
    const IFRTYPE_FUNCTIONAL_COMPANIONLINK: u32 = 7;
    const IN6_IFF_TENTATIVE: i32 = 0x0002;
    const IN6_IFF_DUPLICATED: i32 = 0x0004;
    const IN6_IFF_DETACHED: i32 = 0x0008;
    const IN6_IFF_DEPRECATED: i32 = 0x0010;
    const IN6_IFF_TEMPORARY: i32 = 0x0080;
    const IFT_PPP: u8 = 0x17;
    const IFT_LOOP: u8 = 0x18;
    const IFT_CELLULAR: u8 = 0xff;

    #[repr(C)]
    struct IfreqFunctional {
        name: [libc::c_char; IFNAMSIZ],
        functional_type: u32,
        pad: [u8; 12],
    }

    #[repr(C)]
    struct In6Ifreq {
        name: [libc::c_char; IFNAMSIZ],
        address: libc::sockaddr_in6,
        pad: [u8; 244],
    }

    const _: () = assert!(size_of::<IfreqFunctional>() == 32);
    const _: () = assert!(size_of::<In6Ifreq>() == 288);

    struct Ifaddrs(*mut libc::ifaddrs);

    impl Drop for Ifaddrs {
        fn drop(&mut self) {
            unsafe { libc::freeifaddrs(self.0) };
        }
    }

    struct Fd(libc::c_int);

    impl Drop for Fd {
        fn drop(&mut self) {
            unsafe { libc::close(self.0) };
        }
    }

    fn name_bytes(name: &CStr) -> Option<[libc::c_char; IFNAMSIZ]> {
        let bytes = name.to_bytes();
        if bytes.len() >= IFNAMSIZ {
            return None;
        }
        let mut out = [0 as libc::c_char; IFNAMSIZ];
        for (slot, byte) in out.iter_mut().zip(bytes) {
            *slot = *byte as libc::c_char;
        }
        Some(out)
    }

    fn functional_type(socket: &Fd, name: &CStr) -> Option<u32> {
        let mut request = IfreqFunctional {
            name: name_bytes(name)?,
            functional_type: 0,
            pad: [0; 12],
        };
        let result = unsafe { libc::ioctl(socket.0, SIOCGIFFUNCTIONALTYPE, &raw mut request) };
        (result == 0).then_some(request.functional_type)
    }

    fn address_flags(socket: &Fd, name: &CStr, address: &libc::sockaddr_in6) -> Option<i32> {
        let mut request = In6Ifreq {
            name: name_bytes(name)?,
            address: *address,
            pad: [0; 244],
        };
        let result = unsafe { libc::ioctl(socket.0, SIOCGIFAFLAG_IN6, &raw mut request) };
        if result != 0 {
            return None;
        }
        let flags = unsafe { std::ptr::read_unaligned((&raw const request.address).cast::<i32>()) };
        Some(flags)
    }

    fn classify(
        functional: Option<u32>,
        link_type: Option<u8>,
        flags: u32,
        name: &str,
    ) -> InterfaceKind {
        if flags & libc::IFF_LOOPBACK as u32 != 0 {
            return InterfaceKind::Loopback;
        }
        let tunnel_name = ["utun", "ipsec", "ppp", "tun", "tap", "wg", "gif", "stf"]
            .iter()
            .any(|prefix| name.starts_with(prefix));
        match functional {
            Some(IFRTYPE_FUNCTIONAL_LOOPBACK) => return InterfaceKind::Loopback,
            Some(IFRTYPE_FUNCTIONAL_WIRED) if !tunnel_name => return InterfaceKind::Ethernet,
            Some(IFRTYPE_FUNCTIONAL_WIFI_INFRA) => return InterfaceKind::Wifi,
            Some(IFRTYPE_FUNCTIONAL_CELLULAR) => return InterfaceKind::Cellular,
            Some(
                IFRTYPE_FUNCTIONAL_WIFI_AWDL
                | IFRTYPE_FUNCTIONAL_INTCOPROC
                | IFRTYPE_FUNCTIONAL_COMPANIONLINK,
            ) => {
                return InterfaceKind::Other;
            }
            _ => {}
        }
        if tunnel_name || flags & libc::IFF_POINTOPOINT as u32 != 0 || link_type == Some(IFT_PPP) {
            return InterfaceKind::Tunnel;
        }
        match link_type {
            Some(IFT_LOOP) => InterfaceKind::Loopback,
            Some(IFT_CELLULAR) => InterfaceKind::Cellular,
            _ => InterfaceKind::Other,
        }
    }

    pub(super) fn local_addresses() -> io::Result<Vec<LocalAddress>> {
        let mut head: *mut libc::ifaddrs = std::ptr::null_mut();
        if unsafe { libc::getifaddrs(&raw mut head) } != 0 {
            return Err(io::Error::last_os_error());
        }
        let list = Ifaddrs(head);
        let socket4 = Fd(unsafe { libc::socket(libc::AF_INET, libc::SOCK_DGRAM, 0) });
        let socket6 = Fd(unsafe { libc::socket(libc::AF_INET6, libc::SOCK_DGRAM, 0) });
        if socket4.0 < 0 || socket6.0 < 0 {
            return Err(io::Error::last_os_error());
        }
        let mut link_types: Vec<(Vec<u8>, u8)> = Vec::new();
        let mut cursor = list.0;
        let mut scanned = 0usize;
        while !cursor.is_null() && scanned < ADDRESSES_SCAN_MAX * 4 {
            scanned += 1;
            let entry = unsafe { &*cursor };
            cursor = entry.ifa_next;
            if entry.ifa_addr.is_null() || entry.ifa_name.is_null() {
                continue;
            }
            let family = i32::from(unsafe { (*entry.ifa_addr).sa_family });
            if family == libc::AF_LINK && !entry.ifa_data.is_null() {
                let data = unsafe { &*entry.ifa_data.cast::<libc::if_data>() };
                let name = unsafe { CStr::from_ptr(entry.ifa_name) };
                link_types.push((name.to_bytes().to_vec(), data.ifi_type));
            }
        }
        let mut addresses = Vec::new();
        let mut cursor = list.0;
        let mut scanned = 0usize;
        while !cursor.is_null()
            && scanned < ADDRESSES_SCAN_MAX * 4
            && addresses.len() < ADDRESSES_SCAN_MAX
        {
            scanned += 1;
            let entry = unsafe { &*cursor };
            cursor = entry.ifa_next;
            if entry.ifa_addr.is_null() || entry.ifa_name.is_null() {
                continue;
            }
            if entry.ifa_flags & libc::IFF_UP as u32 == 0 {
                continue;
            }
            let name = unsafe { CStr::from_ptr(entry.ifa_name) };
            let family = i32::from(unsafe { (*entry.ifa_addr).sa_family });
            let (ip, temporary, deprecated) = match family {
                libc::AF_INET => {
                    let address = unsafe { &*entry.ifa_addr.cast::<libc::sockaddr_in>() };
                    let ip = Ipv4Addr::from(u32::from_be(address.sin_addr.s_addr));
                    (IpAddr::V4(ip), false, false)
                }
                libc::AF_INET6 => {
                    let address = unsafe { &*entry.ifa_addr.cast::<libc::sockaddr_in6>() };
                    let ip = Ipv6Addr::from(address.sin6_addr.s6_addr);
                    let flags =
                        address_flags(&socket6, name, address).unwrap_or(IN6_IFF_DEPRECATED);
                    let unusable = IN6_IFF_DEPRECATED
                        | IN6_IFF_TENTATIVE
                        | IN6_IFF_DUPLICATED
                        | IN6_IFF_DETACHED;
                    (
                        IpAddr::V6(ip),
                        flags & IN6_IFF_TEMPORARY != 0,
                        flags & unusable != 0,
                    )
                }
                _ => continue,
            };
            let ifindex = unsafe { libc::if_nametoindex(entry.ifa_name) };
            let link_type = link_types
                .iter()
                .find(|(link, _)| link.as_slice() == name.to_bytes())
                .map(|(_, kind)| *kind);
            let kind = classify(
                functional_type(&socket4, name),
                link_type,
                entry.ifa_flags,
                &name.to_string_lossy(),
            );
            addresses.push(LocalAddress {
                ip,
                ifindex,
                kind,
                temporary,
                deprecated,
            });
        }
        Ok(addresses)
    }
}

#[cfg(windows)]
mod platform {
    use std::io;
    use std::net::{IpAddr, Ipv4Addr, Ipv6Addr};

    use windows_sys::Win32::Foundation::{ERROR_BUFFER_OVERFLOW, ERROR_SUCCESS};
    use windows_sys::Win32::NetworkManagement::IpHelper::{
        GAA_FLAG_SKIP_ANYCAST, GAA_FLAG_SKIP_DNS_SERVER, GAA_FLAG_SKIP_FRIENDLY_NAME,
        GAA_FLAG_SKIP_MULTICAST, GetAdaptersAddresses, IP_ADAPTER_ADDRESSES_LH,
    };
    use windows_sys::Win32::NetworkManagement::Ndis::IfOperStatusUp;
    use windows_sys::Win32::Networking::WinSock::{
        AF_INET, AF_INET6, AF_UNSPEC, IpDadStateDeprecated, IpDadStatePreferred,
        IpPrefixOriginRouterAdvertisement, IpSuffixOriginRandom, SOCKADDR_IN, SOCKADDR_IN6,
    };

    use super::{ADDRESSES_SCAN_MAX, InterfaceKind, LocalAddress};

    const IF_TYPE_ETHERNET_CSMACD: u32 = 6;
    const IF_TYPE_PPP: u32 = 23;
    const IF_TYPE_SOFTWARE_LOOPBACK: u32 = 24;
    const IF_TYPE_PROP_VIRTUAL: u32 = 53;
    const IF_TYPE_IEEE80211: u32 = 71;
    const IF_TYPE_TUNNEL: u32 = 131;
    const IF_TYPE_WWANPP: u32 = 243;
    const IF_TYPE_WWANPP2: u32 = 244;
    const BUFFER_BYTES_INITIAL: u32 = 16 * 1024;
    const BUFFER_BYTES_MAX: u32 = 1024 * 1024;
    const ATTEMPTS_MAX: usize = 4;

    fn classify(if_type: u32) -> InterfaceKind {
        match if_type {
            IF_TYPE_ETHERNET_CSMACD => InterfaceKind::Ethernet,
            IF_TYPE_IEEE80211 => InterfaceKind::Wifi,
            IF_TYPE_WWANPP | IF_TYPE_WWANPP2 => InterfaceKind::Cellular,
            IF_TYPE_PPP | IF_TYPE_TUNNEL | IF_TYPE_PROP_VIRTUAL => InterfaceKind::Tunnel,
            IF_TYPE_SOFTWARE_LOOPBACK => InterfaceKind::Loopback,
            _ => InterfaceKind::Other,
        }
    }

    pub(super) fn local_addresses() -> io::Result<Vec<LocalAddress>> {
        let flags = GAA_FLAG_SKIP_ANYCAST
            | GAA_FLAG_SKIP_MULTICAST
            | GAA_FLAG_SKIP_DNS_SERVER
            | GAA_FLAG_SKIP_FRIENDLY_NAME;
        let mut size = BUFFER_BYTES_INITIAL;
        let mut buffer: Vec<u64> = Vec::new();
        let mut attempts = 0;
        loop {
            attempts += 1;
            buffer.resize((size as usize).div_ceil(8), 0);
            let result = unsafe {
                GetAdaptersAddresses(
                    u32::from(AF_UNSPEC),
                    flags,
                    std::ptr::null(),
                    buffer.as_mut_ptr().cast::<IP_ADAPTER_ADDRESSES_LH>(),
                    &raw mut size,
                )
            };
            if result == ERROR_SUCCESS {
                break;
            }
            if result != ERROR_BUFFER_OVERFLOW
                || attempts >= ATTEMPTS_MAX
                || size > BUFFER_BYTES_MAX
            {
                return Err(io::Error::from_raw_os_error(result as i32));
            }
        }
        let mut addresses = Vec::new();
        let mut origins: Vec<Origin> = Vec::new();
        let mut adapter = buffer.as_ptr().cast::<IP_ADAPTER_ADDRESSES_LH>();
        let mut scanned = 0usize;
        while !adapter.is_null() && scanned < ADDRESSES_SCAN_MAX {
            scanned += 1;
            let entry = unsafe { &*adapter };
            adapter = entry.Next;
            if entry.OperStatus != IfOperStatusUp {
                continue;
            }
            let kind = classify(entry.IfType);
            let index_v4 = unsafe { entry.Anonymous1.Anonymous.IfIndex };
            let index_v6 = entry.Ipv6IfIndex;
            let mut unicast = entry.FirstUnicastAddress;
            while !unicast.is_null() && addresses.len() < ADDRESSES_SCAN_MAX {
                let address = unsafe { &*unicast };
                unicast = address.Next;
                let sockaddr = address.Address.lpSockaddr;
                if sockaddr.is_null() {
                    continue;
                }
                let family = unsafe { (*sockaddr).sa_family };
                let (ip, ifindex) = if family == AF_INET {
                    let v4 = unsafe { &*sockaddr.cast::<SOCKADDR_IN>() };
                    let raw = unsafe { v4.sin_addr.S_un.S_addr };
                    (IpAddr::V4(Ipv4Addr::from(u32::from_be(raw))), index_v4)
                } else if family == AF_INET6 {
                    let v6 = unsafe { &*sockaddr.cast::<SOCKADDR_IN6>() };
                    let octets = unsafe { v6.sin6_addr.u.Byte };
                    (IpAddr::V6(Ipv6Addr::from(octets)), index_v6)
                } else {
                    continue;
                };
                let deprecated = address.DadState == IpDadStateDeprecated
                    || address.DadState != IpDadStatePreferred;
                origins.push(Origin {
                    advertised: address.PrefixOrigin == IpPrefixOriginRouterAdvertisement,
                    random: address.SuffixOrigin == IpSuffixOriginRandom,
                    valid_lifetime: address.ValidLifetime,
                });
                addresses.push(LocalAddress {
                    ip,
                    ifindex,
                    kind,
                    temporary: false,
                    deprecated,
                });
            }
        }
        let flags: Vec<bool> = (0..addresses.len())
            .map(|index| temporary(&addresses, &origins, index))
            .collect();
        for (address, flag) in addresses.iter_mut().zip(flags) {
            address.temporary = flag;
        }
        Ok(addresses)
    }

    #[derive(Clone, Copy)]
    struct Origin {
        advertised: bool,
        random: bool,
        valid_lifetime: u32,
    }

    fn prefix64(ip: IpAddr) -> Option<[u8; 8]> {
        match ip {
            IpAddr::V6(v6) => v6.octets()[..8].try_into().ok(),
            IpAddr::V4(_) => None,
        }
    }

    fn temporary(addresses: &[LocalAddress], origins: &[Origin], index: usize) -> bool {
        let address = addresses[index];
        let origin = origins[index];
        let Some(prefix) = prefix64(address.ip) else {
            return false;
        };
        origin.advertised
            && origin.random
            && addresses
                .iter()
                .zip(origins)
                .enumerate()
                .any(|(other, (peer, peer_origin))| {
                    other != index
                        && peer.ifindex == address.ifindex
                        && !peer.deprecated
                        && peer_origin.advertised
                        && prefix64(peer.ip) == Some(prefix)
                        && peer_origin.valid_lifetime > origin.valid_lifetime
                })
    }
}

#[cfg(not(any(target_os = "linux", target_vendor = "apple", windows)))]
mod platform {
    use std::io;

    use super::LocalAddress;

    pub(super) fn local_addresses() -> io::Result<Vec<LocalAddress>> {
        Err(io::Error::from(io::ErrorKind::Unsupported))
    }
}
