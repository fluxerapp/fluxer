// SPDX-License-Identifier: AGPL-3.0-or-later

package main

import (
	"crypto/rand"
	"encoding/hex"
	"log/slog"
	"regexp"
	"sync"
	"sync/atomic"
	"time"
)

type roomGrant struct {
	Room  string `json:"room"`
	URL   string `json:"url"`
	Token string `json:"token"`
}

type speakerGrant struct {
	UserID string      `json:"user_id"`
	Rooms  []roomGrant `json:"rooms"`
}

type stageState struct {
	Version  uint64         `json:"version"`
	Origin   roomGrant      `json:"origin"`
	Speakers []speakerGrant `json:"speakers"`
}

type applyResult string

const (
	resultApplied  applyResult = "applied"
	resultStale    applyResult = "stale"
	resultDraining applyResult = "draining"
)

type Relay struct {
	log      *slog.Logger
	metrics  *metrics
	bootID   string
	draining atomic.Bool
	mu       sync.Mutex
	stages   map[string]*Stage
}

var speakerIdentity = regexp.MustCompile(`^user_(\d+)_.+$`)

const reconcileInterval = time.Second

const idleStageTimeout = 10 * time.Minute

func newRelay(log *slog.Logger) *Relay {
	relay := &Relay{log: log, bootID: newBootID(), stages: map[string]*Stage{}}
	relay.metrics = newMetrics(relay)
	return relay
}

func newBootID() string {
	buf := make([]byte, 8)
	_, _ = rand.Read(buf)
	return hex.EncodeToString(buf)
}

func (r *Relay) apply(id string, state stageState) (applyResult, uint64) {
	for {
		r.mu.Lock()
		stage, ok := r.stages[id]
		if !ok {
			if r.draining.Load() {
				r.mu.Unlock()
				r.metrics.updates.WithLabelValues(string(resultDraining)).Inc()
				return resultDraining, 0
			}
			stage = newStage(r, id)
			r.stages[id] = stage
		}
		r.mu.Unlock()
		result, version, closed := stage.apply(state)
		if !closed {
			r.metrics.updates.WithLabelValues(string(result)).Inc()
			return result, version
		}
		r.forget(stage)
	}
}

func (r *Relay) close(id string) bool {
	r.mu.Lock()
	stage, ok := r.stages[id]
	r.mu.Unlock()
	if !ok {
		return false
	}
	if stage.markClosed(false) {
		r.forget(stage)
		stage.teardown()
	}
	return true
}

func (r *Relay) drop(stage *Stage) {
	if stage.markClosed(false) {
		r.forget(stage)
		stage.teardown()
	}
}

func (r *Relay) forget(stage *Stage) {
	r.mu.Lock()
	if r.stages[stage.id] == stage {
		delete(r.stages, stage.id)
	}
	r.mu.Unlock()
}

func (r *Relay) closeAll() {
	for _, stage := range r.snapshot() {
		r.drop(stage)
	}
}

func (r *Relay) count() int {
	r.mu.Lock()
	defer r.mu.Unlock()
	return len(r.stages)
}

func (r *Relay) snapshot() []*Stage {
	r.mu.Lock()
	defer r.mu.Unlock()
	stages := make([]*Stage, 0, len(r.stages))
	for _, stage := range r.stages {
		stages = append(stages, stage)
	}
	return stages
}

func (r *Relay) reconcileLoop(stop <-chan struct{}) {
	ticker := time.NewTicker(reconcileInterval)
	defer ticker.Stop()
	for {
		select {
		case <-stop:
			return
		case <-ticker.C:
		}
		for _, stage := range r.snapshot() {
			if stage.markClosed(true) {
				r.log.Info("closing idle stage", "stage", stage.id)
				r.metrics.idleClosed.Inc()
				r.forget(stage)
				stage.teardown()
				continue
			}
			stage.reconcile()
		}
	}
}

type relayCounts struct {
	stages           int
	origins          int
	sources          int
	mirrorsDesired   int
	mirrorsConnected int
	outputs          int
	shards           int
	draining         bool
}

func (r *Relay) counts() relayCounts {
	counts := relayCounts{draining: r.draining.Load()}
	for _, stage := range r.snapshot() {
		health := stage.health()
		counts.stages++
		if health.Origin {
			counts.origins++
		}
		counts.sources += health.Sources
		counts.mirrorsDesired += health.MirrorsDesired
		counts.mirrorsConnected += health.MirrorsConnected
		counts.outputs += health.Outputs
		counts.shards += health.Shards
	}
	return counts
}

type stageHealth struct {
	ID               string `json:"id"`
	Version          uint64 `json:"version"`
	Origin           bool   `json:"origin"`
	Sources          int    `json:"sources"`
	MirrorsDesired   int    `json:"mirrors_desired"`
	MirrorsConnected int    `json:"mirrors_connected"`
	Outputs          int    `json:"outputs"`
	Shards           int    `json:"shards"`
}

type relayHealth struct {
	OK       bool          `json:"ok"`
	BootID   string        `json:"boot_id"`
	Draining bool          `json:"draining"`
	Stages   []stageHealth `json:"stages"`
}

func (r *Relay) health() relayHealth {
	stages := r.snapshot()
	details := make([]stageHealth, 0, len(stages))
	for _, stage := range stages {
		details = append(details, stage.health())
	}
	return relayHealth{OK: true, BootID: r.bootID, Draining: r.draining.Load(), Stages: details}
}
