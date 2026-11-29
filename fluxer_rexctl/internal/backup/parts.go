// SPDX-License-Identifier: AGPL-3.0-or-later

package backup

import (
	"slices"
	"strings"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
)

const (
	PartDatabase     = "database"
	PartUploads      = "uploads"
	PartSearch       = "search"
	PartValkey       = "valkey"
	PartNATS         = "nats"
	PartCertificates = "certificates"
)

var AllParts = []string{PartDatabase, PartUploads, PartSearch, PartValkey, PartNATS, PartCertificates}

var ComposeParts = []string{PartDatabase, PartUploads, PartSearch, PartValkey, PartNATS}

var FluxerdParts = AllParts

var composePartVolumes = map[string][]string{
	PartDatabase: {"postgres-data"},
	PartUploads:  {stack.SeaweedFSVolume, stack.ObjectsVolume},
	PartSearch:   {"meilisearch-data"},
	PartValkey:   {stack.ValkeyVolume},
	PartNATS:     {"nats-data"},
}

func PartOfVolume(short string) string {
	switch short {
	case stack.SeaweedFSVolume, stack.ObjectsVolume:
		return PartUploads
	case "meilisearch-data":
		return PartSearch
	case stack.ValkeyVolume:
		return PartValkey
	case "nats-data":
		return PartNATS
	case "edge-ca":
		return PartCertificates
	}
	return ""
}

func ParseParts(values []string, allowed []string) (parts, unknown []string) {
	for _, v := range values {
		for _, p := range strings.Split(v, ",") {
			p = strings.ToLower(strings.TrimSpace(p))
			switch {
			case p == "":
			case !slices.Contains(allowed, p):
				if !slices.Contains(unknown, p) {
					unknown = append(unknown, p)
				}
			case !slices.Contains(parts, p):
				parts = append(parts, p)
			}
		}
	}
	return SortParts(parts), unknown
}

func SortParts(parts []string) []string {
	out := slices.Clone(parts)
	slices.SortStableFunc(out, func(a, b string) int {
		return partRank(a) - partRank(b)
	})
	return slices.Compact(out)
}

func partRank(p string) int {
	if i := slices.Index(AllParts, p); i >= 0 {
		return i
	}
	return len(AllParts)
}

func addOmitted(m *Manifest, part string) {
	if part != "" && !slices.Contains(m.Omitted, part) {
		m.Omitted = SortParts(append(m.Omitted, part))
	}
}

func leftOut(scope string, omitted []string) []string {
	out := slices.Clone(omitted)
	if scope == ScopeWithoutUploads {
		out = append(out, PartUploads)
	}
	return SortParts(out)
}

func (m *Manifest) LeftOut() []string {
	return leftOut(m.Scope, m.Omitted)
}

func (m *Manifest) Lacks(part string) bool {
	return slices.Contains(m.LeftOut(), part)
}

func (b Info) LeftOut() []string {
	return leftOut(b.Scope, b.Omitted)
}

func (b Info) Lacks(part string) bool {
	return slices.Contains(b.LeftOut(), part)
}

func (b Info) Partial() bool {
	return len(b.Omitted) > 0
}

func PartLabel(part string) string {
	switch part {
	case PartDatabase:
		return "the database"
	case PartUploads:
		return "uploads"
	case PartSearch:
		return "search data"
	case PartValkey:
		return "Valkey data"
	case PartNATS:
		return "NATS data"
	case PartCertificates:
		return "the edge's own certificates"
	}
	return part
}

func PartLabels(parts []string) []string {
	out := make([]string, len(parts))
	for i, p := range parts {
		out[i] = PartLabel(p)
	}
	return out
}
