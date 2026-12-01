// SPDX-License-Identifier: AGPL-3.0-or-later

package settings

import (
	"os"
	"strings"
)

const (
	StockRepository    = "ghcr.io/fluxerapp/fluxer"
	RepositoryAliasVar = "REXCTL_IMAGE_REPO"
)

func RepositoryAlias() string { return strings.TrimSpace(os.Getenv(RepositoryAliasVar)) }

func Repository(chosen map[string]string) string {
	if v := strings.TrimSpace(chosen[ImageRepository]); v != "" {
		return v
	}
	if v := RepositoryAlias(); v != "" {
		return v
	}
	return StockRepository
}
