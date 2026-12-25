// SPDX-License-Identifier: AGPL-3.0-or-later

package deploy

import (
	"context"
	"strings"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/adminapi"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
)

func configValue(cfg map[string]any, key string) any {
	var cur any = cfg
	for part := range strings.SplitSeq(key, ".") {
		m, ok := cur.(map[string]any)
		if !ok {
			return nil
		}
		cur = m[part]
	}
	return cur
}

func voiceBackends(regions []adminapi.VoiceRegion) (liveKit, fluxerVoice bool) {
	for _, r := range regions {
		for _, s := range r.Servers {
			if s.Backend == adminapi.VoiceServerAdminResponseBackendFluxerVoice {
				fluxerVoice = true
			} else {
				liveKit = true
			}
		}
	}
	return liveKit, fluxerVoice
}

func FluxerVoiceOnlyPatch(regions []adminapi.VoiceRegion, bundled, adding bool, cfg map[string]any) ([]string, map[string]any) {
	liveKit, fluxerVoice := voiceBackends(regions)
	if bundled || liveKit || (!fluxerVoice && !adding) {
		return nil, nil
	}
	var keys []string
	patch := map[string]any{}
	set := func(key string) {
		if configValue(cfg, key) == true {
			return
		}
		keys = append(keys, key)
		adminapi.MergePatch(patch, adminapi.ConfigPatch(key, true))
	}
	set("fluxer_voice.enabled")
	if configValue(cfg, "stage_channels.everyone") == true {
		set("stage_channels.enabled")
	}
	if len(keys) == 0 {
		return nil, nil
	}
	return keys, patch
}

func ReadFluxerVoiceOnlyPatch(ctx context.Context, api *adminapi.Client, inst *instance.Instance, adding bool) ([]string, map[string]any, error) {
	regions, err := api.VoiceRegions(ctx)
	if err != nil {
		return nil, nil, err
	}
	cfg, err := api.RawConfig(ctx)
	if err != nil {
		return nil, nil, err
	}
	keys, patch := FluxerVoiceOnlyPatch(regions, BundledVoiceServerID(inst) != "", adding, cfg)
	return keys, patch, nil
}
