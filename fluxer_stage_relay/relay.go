// SPDX-License-Identifier: AGPL-3.0-or-later

package main

import (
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

type ensureRequest struct {
	OriginURL   string      `json:"origin_url"`
	OriginRoom  string      `json:"origin_room"`
	OriginToken string      `json:"origin_token"`
	Shards      []roomGrant `json:"shards"`
}

type speakerGrant struct {
	UserID string      `json:"user_id"`
	Rooms  []roomGrant `json:"rooms"`
}

type speakersRequest struct {
	Speakers []speakerGrant `json:"speakers"`
}

type Relay struct {
	log       *slog.Logger
	mu        sync.Mutex
	stages    map[string]*Stage
	forwarded atomic.Uint64
	dropped   atomic.Uint64
}

var speakerIdentity = regexp.MustCompile(`^user_(\d+)_.+$`)

const reconcileInterval = 5 * time.Second

const idleStageTimeout = 5 * time.Minute

func newRelay(log *slog.Logger) *Relay {
	return &Relay{log: log, stages: map[string]*Stage{}}
}

func (r *Relay) ensure(id string, req ensureRequest) {
	r.mu.Lock()
	stage, ok := r.stages[id]
	if !ok {
		stage = newStage(r, id)
		r.stages[id] = stage
	}
	r.mu.Unlock()
	stage.setOrigin(req.OriginURL, req.OriginRoom, req.OriginToken)
	stage.setShards(req.Shards)
}

func (r *Relay) setSpeakers(id string, speakers []speakerGrant) bool {
	r.mu.Lock()
	stage, ok := r.stages[id]
	r.mu.Unlock()
	if !ok {
		return false
	}
	stage.setSpeakers(speakers)
	return true
}

func (r *Relay) close(id string) bool {
	r.mu.Lock()
	stage, ok := r.stages[id]
	delete(r.stages, id)
	r.mu.Unlock()
	if !ok {
		return false
	}
	stage.close()
	return true
}

func (r *Relay) closeIf(stage *Stage) {
	r.mu.Lock()
	if r.stages[stage.id] == stage {
		delete(r.stages, stage.id)
	}
	r.mu.Unlock()
	stage.close()
}

func (r *Relay) closeAll() {
	r.mu.Lock()
	stages := r.stages
	r.stages = map[string]*Stage{}
	r.mu.Unlock()
	for _, stage := range stages {
		stage.close()
	}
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

func (r *Relay) reconcileLoop() {
	ticker := time.NewTicker(reconcileInterval)
	defer ticker.Stop()
	for range ticker.C {
		for _, stage := range r.snapshot() {
			if stage.idleFor() >= idleStageTimeout {
				r.log.Info("closing idle stage", "stage", stage.id)
				r.closeIf(stage)
				continue
			}
			stage.reconcile()
		}
	}
}

type stageHealth struct {
	ID      string `json:"id"`
	Origin  bool   `json:"origin"`
	Sources int    `json:"sources"`
	Mirrors int    `json:"mirrors"`
	Shards  int    `json:"shards"`
}

func (r *Relay) health() map[string]any {
	stages := r.snapshot()
	details := make([]stageHealth, 0, len(stages))
	for _, stage := range stages {
		details = append(details, stage.health())
	}
	return map[string]any{
		"ok":                true,
		"stages":            details,
		"forwarded_packets": r.forwarded.Load(),
		"dropped_packets":   r.dropped.Load(),
	}
}
