// SPDX-License-Identifier: AGPL-3.0-or-later

package runtime

import (
	"errors"
	"net"
	"strings"
)

const HostGateway = "host-gateway"

var ErrHostEntry = errors.New("runtime: a host entry is name:address, with an IP address or host-gateway")

func HostEntry(s string) (string, error) {
	s = strings.TrimSpace(s)
	host, addr, ok := strings.Cut(s, "=")
	if !ok {
		host, addr, ok = strings.Cut(s, ":")
	}
	host, addr = strings.TrimSpace(host), strings.TrimSpace(addr)
	if !ok || host == "" || strings.ContainsAny(host, " \t#") {
		return "", ErrHostEntry
	}
	if addr == HostGateway {
		return host + ":" + addr, nil
	}
	if len(addr) > 2 && addr[0] == '[' && addr[len(addr)-1] == ']' {
		addr = addr[1 : len(addr)-1]
	}
	if net.ParseIP(addr) == nil {
		return "", ErrHostEntry
	}
	return host + ":" + addr, nil
}

func HostOf(entry string) string {
	host, _, _ := strings.Cut(entry, ":")
	return host
}
