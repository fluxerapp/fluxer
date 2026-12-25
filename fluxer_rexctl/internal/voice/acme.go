// SPDX-License-Identifier: AGPL-3.0-or-later

package voice

import (
	"encoding/json"
	"net"
	"net/mail"
	"strings"

	"golang.org/x/net/publicsuffix"
)

const acmeProblemMark = "urn:ietf:params:acme:error:"

var forbiddenEmailDomains = []string{"example.com", "example.net", "example.org"}

func PublicEmail(address string) bool {
	parsed, err := mail.ParseAddress(address)
	if err != nil || parsed.Name != "" || parsed.Address != strings.TrimSpace(address) {
		return false
	}
	at := strings.LastIndexByte(parsed.Address, '@')
	domain := strings.ToLower(strings.TrimSuffix(parsed.Address[at+1:], "."))
	if net.ParseIP(strings.Trim(domain, "[]")) != nil || !strings.Contains(domain, ".") {
		return false
	}
	suffix, icann := publicsuffix.PublicSuffix(domain)
	if !icann || suffix == domain || strings.HasSuffix(domain, ".arpa") {
		return false
	}
	registered, err := publicsuffix.EffectiveTLDPlusOne(domain)
	if err != nil {
		return false
	}
	for _, f := range forbiddenEmailDomains {
		if registered == f {
			return false
		}
	}
	return true
}

func ACMEProblem(logs string) string {
	problem := ""
	for line := range strings.SplitSeq(logs, "\n") {
		start := strings.IndexByte(line, '{')
		if start < 0 || !strings.Contains(line, acmeProblemMark) {
			continue
		}
		var entry struct {
			Error string `json:"error"`
		}
		if json.Unmarshal([]byte(line[start:]), &entry) != nil {
			continue
		}
		if i := strings.LastIndex(entry.Error, acmeProblemMark); i >= 0 {
			problem = strings.TrimSpace(entry.Error[i+len(acmeProblemMark):])
		}
	}
	return problem
}
