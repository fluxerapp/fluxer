// SPDX-License-Identifier: AGPL-3.0-or-later

package settings

import (
	"fmt"
	"slices"
	"strings"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

const OverridePrefix = "FLUXER_NATIVE_"

func partName(service string) string {
	return strings.ToUpper(strings.ReplaceAll(service, "-", "_"))
}

func partNames() []string {
	out := make([]string, 0, len(stack.Services))
	for _, s := range stack.Services {
		out = append(out, partName(s))
	}
	return out
}

func Override(name string) (service, key string, ok bool) {
	rest, found := strings.CutPrefix(name, OverridePrefix)
	if !found {
		return "", "", false
	}
	part, key, found := strings.Cut(rest, "__")
	if !found || !isRawName(key) {
		return "", "", false
	}
	for _, s := range stack.Services {
		if partName(s) == part {
			return s, key, true
		}
	}
	return "", "", false
}

func overrideName(set *stack.Set, name string) (service, key string, ok bool) {
	if set == nil || set.Catalog == nil {
		return "", "", false
	}
	return Override(name)
}

func unknownOverride(set *stack.Set, name string) error {
	rest, ok := strings.CutPrefix(name, OverridePrefix)
	if !ok || set == nil || set.Catalog == nil {
		return unknown(name)
	}
	part, key, _ := strings.Cut(rest, "__")
	if key == "" || !isRawName(key) {
		return &Error{Key: name, Err: errUnknownKey,
			Problem: fmt.Sprintf("%s doesn't name a setting after the part.", name),
			Fix:     "Write it as " + OverridePrefix + "PART__SETTING, such as " + OverridePrefix + "MESSAGES__FLUXER_MEDIA_PROXY_ATTACHMENT_URL_SECRETS_BASE64."}
	}
	return &Error{Key: name, Err: errUnknownKey,
		Problem: fmt.Sprintf("Fluxer has no part called %s.", part),
		Fix:     "The parts are " + ui.JoinAnd(partNames()) + "."}
}

func Nearest(set *stack.Set, name string) string {
	if service, key, ok := overrideName(set, name); ok {
		if slices.Contains(set.Vars, key) {
			return ""
		}
		if near := nearestOf(set.Vars, key); near != "" {
			return OverridePrefix + partName(service) + "__" + near
		}
		return ""
	}
	if rest, ok := strings.CutPrefix(name, OverridePrefix); ok && set != nil && set.Catalog != nil {
		part, key, _ := strings.Cut(rest, "__")
		if near := nearestOf(partNames(), part); near != "" {
			return OverridePrefix + near + "__" + key
		}
		return ""
	}
	if set == nil || slices.Contains(set.Vars, name) {
		return ""
	}
	return nearestOf(set.Vars, name)
}

func nearestOf(names []string, typed string) string {
	best, bestDist := "", 3
	for _, n := range names {
		if d := ui.EditDistance(typed, n); d > 0 && d < bestDist {
			best, bestDist = n, d
		}
	}
	return best
}
