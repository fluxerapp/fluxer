// SPDX-License-Identifier: AGPL-3.0-or-later

package release

import (
	"context"
	"encoding/json"
	"fmt"
	"io"
	"net/http"
	"os"
	"slices"
	"strings"
	"time"
)

const (
	TagsAPI     = "https://api.github.com/repos/fluxerapp/fluxer/git/matching-refs/tags/fluxer-release@"
	TagsAPIEnv  = "REXCTL_TAGS_API"
	DownloadURL = "https://github.com/fluxerapp/fluxer/releases/download/fluxer-release@"
	maxShipped  = 6
)

type manifest struct {
	Components []struct {
		Component    string `json:"component"`
		Digest       string `json:"digest"`
		BuildVersion string `json:"build_version"`
	} `json:"components"`
}

func tagsAPI() string {
	if u := os.Getenv(TagsAPIEnv); u != "" {
		return u
	}
	return TagsAPI
}

func ShippedWith(ctx context.Context, component, digest, build string) (string, error) {
	parts, ok := parse(build)
	if !ok {
		return "", nil
	}
	start, err := time.Parse("2006.0102", fmt.Sprintf("%d.%04d", parts[0], parts[1]))
	if err != nil {
		return "", nil
	}
	var versions []string
	for _, d := range []time.Time{start, start.AddDate(0, 0, 1)} {
		var refs []struct {
			Ref string `json:"ref"`
		}
		if err := getJSON(ctx, tagsAPI()+d.Format("2006.0102"), &refs); err != nil {
			return "", err
		}
		for _, r := range refs {
			v := strings.TrimPrefix(r.Ref, "refs/tags/fluxer-release@")
			if Valid(v) && Compare(v, build) >= 0 {
				versions = append(versions, v)
			}
		}
	}
	slices.SortFunc(versions, Compare)
	if len(versions) > maxShipped {
		versions = versions[:maxShipped]
	}
	for _, v := range versions {
		m, err := getManifest(ctx, DownloadURL+v+"/fluxer-release-"+v+".json")
		if err != nil {
			continue
		}
		for _, c := range m.Components {
			if c.Component == component && (digest != "" && c.Digest == digest || digest == "" && c.BuildVersion == build) {
				return v, nil
			}
		}
	}
	return "", nil
}

func getManifest(ctx context.Context, url string) (*manifest, error) {
	req, err := http.NewRequestWithContext(ctx, http.MethodGet, url, nil)
	if err != nil {
		return nil, err
	}
	req.Header.Set("User-Agent", "rexctl")
	resp, err := httpClient.Do(req)
	if err != nil {
		return nil, err
	}
	defer resp.Body.Close()
	if resp.StatusCode != http.StatusOK {
		return nil, fmt.Errorf("%w: status %d", ErrBadResponse, resp.StatusCode)
	}
	var m manifest
	return &m, json.NewDecoder(io.LimitReader(resp.Body, 1<<20)).Decode(&m)
}
