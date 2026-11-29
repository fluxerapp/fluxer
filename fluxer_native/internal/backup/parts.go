// SPDX-License-Identifier: AGPL-3.0-or-later

package backup

import (
	"fmt"
	"slices"
	"strings"

	"github.com/fluxerapp/fluxer/fluxer_native/internal/spec"
)

const (
	PartDatabase     = "database"
	PartUploads      = "uploads"
	PartSearch       = "search"
	PartValkey       = "valkey"
	PartNATS         = "nats"
	PartCertificates = "certificates"
)

var Parts = []string{PartDatabase, PartUploads, PartSearch, PartValkey, PartNATS, PartCertificates}

func partOfVolume(name string) string {
	switch name {
	case spec.SeaweedFSVolume, spec.ObjectsVolume:
		return PartUploads
	case meilisearchVolume:
		return PartSearch
	case spec.ValkeyVolume:
		return PartValkey
	case natsVolume:
		return PartNATS
	case edgeCAVolume:
		return PartCertificates
	}
	return ""
}

func ParseParts(list string) ([]string, error) {
	var out []string
	for _, p := range strings.Split(list, ",") {
		p = strings.ToLower(strings.TrimSpace(p))
		switch {
		case p == "":
		case !slices.Contains(Parts, p):
			return nil, fmt.Errorf("backup: %q isn't a part a backup can leave out. Pass %s", p, strings.Join(Parts, ", "))
		case !slices.Contains(out, p):
			out = append(out, p)
		}
	}
	return out, nil
}

func (m *Manifest) omit(part string) {
	if part == "" || slices.Contains(m.Omitted, part) {
		return
	}
	m.Omitted = append(m.Omitted, part)
	slices.SortStableFunc(m.Omitted, func(a, b string) int { return slices.Index(Parts, a) - slices.Index(Parts, b) })
}

func (m *Manifest) Lacks(part string) bool {
	return slices.Contains(m.Omitted, part)
}
