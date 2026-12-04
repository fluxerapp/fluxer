// SPDX-License-Identifier: AGPL-3.0-or-later

package spec

import (
	"fmt"
	"net/url"
	"strings"
)

const (
	SearchEngineEnv       = "FLUXER_SEARCH_ENGINE"
	SearchURLEnv          = "FLUXER_SEARCH_URL"
	MeilisearchBundledEnv = "FLUXER_MEILISEARCH_BUNDLED"
)

func MeilisearchEngine(env map[string]string) bool {
	engine := strings.TrimSpace(env[SearchEngineEnv])
	return engine == "" || engine == Meilisearch
}

func BundledMeilisearch(env map[string]string) bool {
	return MeilisearchEngine(env) && strings.TrimSpace(env[MeilisearchBundledEnv]) != "false"
}

func CheckExternalSearch(env map[string]string) error {
	if !MeilisearchEngine(env) || BundledMeilisearch(env) {
		return nil
	}
	raw := strings.TrimSpace(env[SearchURLEnv])
	if raw == "" {
		return fmt.Errorf("%s is false, so set %s to the address of your own Meilisearch, such as https://search.example.com, or set %s to none to turn search off", MeilisearchBundledEnv, SearchURLEnv, SearchEngineEnv)
	}
	u, err := url.Parse(raw)
	if err != nil || u.Host == "" || u.Scheme != "http" && u.Scheme != "https" {
		return fmt.Errorf("%s is %q, and it needs to be an http or https address, such as https://search.example.com", SearchURLEnv, raw)
	}
	return nil
}
