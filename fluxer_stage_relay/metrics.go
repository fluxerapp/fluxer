// SPDX-License-Identifier: AGPL-3.0-or-later

package main

import (
	"net/http"

	"github.com/prometheus/client_golang/prometheus"
	"github.com/prometheus/client_golang/prometheus/collectors"
	"github.com/prometheus/client_golang/prometheus/promhttp"
)

const (
	targetOrigin = "origin"
	targetMirror = "mirror"
	kindAudio    = "audio"
	kindVideo    = "video"
)

type kindCounters struct {
	packets prometheus.Counter
	bytes   prometheus.Counter
	dropped prometheus.Counter
}

type metrics struct {
	registry         *prometheus.Registry
	audio            kindCounters
	video            kindCounters
	connectAttempts  *prometheus.CounterVec
	connectFailures  *prometheus.CounterVec
	connectSeconds   *prometheus.HistogramVec
	disconnects      *prometheus.CounterVec
	publishSeconds   prometheus.Histogram
	publishFailures  prometheus.Counter
	republished      prometheus.Counter
	keyframeRequests *prometheus.CounterVec
	updates          *prometheus.CounterVec
	takeovers        prometheus.Counter
	idleClosed       prometheus.Counter
}

func newMetrics(relay *Relay) *metrics {
	registry := prometheus.NewRegistry()
	registry.MustRegister(collectors.NewGoCollector(), collectors.NewProcessCollector(collectors.ProcessCollectorOpts{}))
	packets := prometheus.NewCounterVec(prometheus.CounterOpts{
		Name: "fluxer_stage_relay_packets_forwarded_total",
		Help: "RTP packets written to audience rooms, by media kind",
	}, []string{"kind"})
	bytes := prometheus.NewCounterVec(prometheus.CounterOpts{
		Name: "fluxer_stage_relay_payload_bytes_forwarded_total",
		Help: "RTP payload bytes written to audience rooms, by media kind",
	}, []string{"kind"})
	dropped := prometheus.NewCounterVec(prometheus.CounterOpts{
		Name: "fluxer_stage_relay_packets_dropped_total",
		Help: "RTP packets that could not be written to an audience room, by media kind",
	}, []string{"kind"})
	m := &metrics{
		registry: registry,
		audio:    kindCounters{packets.WithLabelValues(kindAudio), bytes.WithLabelValues(kindAudio), dropped.WithLabelValues(kindAudio)},
		video:    kindCounters{packets.WithLabelValues(kindVideo), bytes.WithLabelValues(kindVideo), dropped.WithLabelValues(kindVideo)},
		connectAttempts: prometheus.NewCounterVec(prometheus.CounterOpts{
			Name: "fluxer_stage_relay_connect_attempts_total",
			Help: "Room connect attempts, by target",
		}, []string{"target"}),
		connectFailures: prometheus.NewCounterVec(prometheus.CounterOpts{
			Name: "fluxer_stage_relay_connect_failures_total",
			Help: "Room connect attempts that failed, by target",
		}, []string{"target"}),
		connectSeconds: prometheus.NewHistogramVec(prometheus.HistogramOpts{
			Name:    "fluxer_stage_relay_connect_seconds",
			Help:    "Time to join a room, by target",
			Buckets: []float64{0.1, 0.25, 0.5, 1, 2, 4, 8, 15},
		}, []string{"target"}),
		disconnects: prometheus.NewCounterVec(prometheus.CounterOpts{
			Name: "fluxer_stage_relay_disconnects_total",
			Help: "Room connections the relay lost, by target and reason",
		}, []string{"target", "reason"}),
		publishSeconds: prometheus.NewHistogram(prometheus.HistogramOpts{
			Name:    "fluxer_stage_relay_publish_seconds",
			Help:    "Time to publish a speaker track into an audience room",
			Buckets: []float64{0.05, 0.1, 0.25, 0.5, 1, 2, 5, 10},
		}),
		publishFailures: prometheus.NewCounter(prometheus.CounterOpts{
			Name: "fluxer_stage_relay_publish_failures_total",
			Help: "Speaker tracks that could not be published into an audience room",
		}),
		republished: prometheus.NewCounter(prometheus.CounterOpts{
			Name: "fluxer_stage_relay_republished_tracks_total",
			Help: "Speaker tracks published again after an audience room connection restarted",
		}),
		keyframeRequests: prometheus.NewCounterVec(prometheus.CounterOpts{
			Name: "fluxer_stage_relay_keyframe_requests_total",
			Help: "Keyframe requests sent to the main room, by cause",
		}, []string{"cause"}),
		updates: prometheus.NewCounterVec(prometheus.CounterOpts{
			Name: "fluxer_stage_relay_state_updates_total",
			Help: "Stage updates from the API, by result",
		}, []string{"result"}),
		takeovers: prometheus.NewCounter(prometheus.CounterOpts{
			Name: "fluxer_stage_relay_takeovers_total",
			Help: "Stages dropped because another relay joined with the same identity",
		}),
		idleClosed: prometheus.NewCounter(prometheus.CounterOpts{
			Name: "fluxer_stage_relay_idle_closed_total",
			Help: "Stages dropped because the API stopped sending updates",
		}),
	}
	gauge := func(name, help string, value func(relayCounts) float64) prometheus.Collector {
		return prometheus.NewGaugeFunc(prometheus.GaugeOpts{Name: name, Help: help}, func() float64 {
			return value(relay.counts())
		})
	}
	registry.MustRegister(
		packets, bytes, dropped,
		m.connectAttempts, m.connectFailures, m.connectSeconds, m.disconnects,
		m.publishSeconds, m.publishFailures, m.republished, m.keyframeRequests,
		m.updates, m.takeovers, m.idleClosed,
		gauge("fluxer_stage_relay_stages", "Stages this relay holds", func(c relayCounts) float64 { return float64(c.stages) }),
		gauge("fluxer_stage_relay_origins_connected", "Stages whose main room the relay has joined", func(c relayCounts) float64 { return float64(c.origins) }),
		gauge("fluxer_stage_relay_sources", "Speaker tracks the relay receives from main rooms", func(c relayCounts) float64 { return float64(c.sources) }),
		gauge("fluxer_stage_relay_mirrors_desired", "Speaker connections the API asked for in audience rooms", func(c relayCounts) float64 { return float64(c.mirrorsDesired) }),
		gauge("fluxer_stage_relay_mirrors_connected", "Speaker connections joined to audience rooms", func(c relayCounts) float64 { return float64(c.mirrorsConnected) }),
		gauge("fluxer_stage_relay_outputs", "Speaker tracks published into audience rooms", func(c relayCounts) float64 { return float64(c.outputs) }),
		gauge("fluxer_stage_relay_audience_rooms", "Audience rooms the relay sends speakers to", func(c relayCounts) float64 { return float64(c.shards) }),
		gauge("fluxer_stage_relay_draining", "1 while the relay hands its stages to other relays before it stops", func(c relayCounts) float64 {
			if c.draining {
				return 1
			}
			return 0
		}),
	)
	return m
}

func (m *metrics) kind(video bool) *kindCounters {
	if video {
		return &m.video
	}
	return &m.audio
}

func (m *metrics) handler() http.Handler {
	return promhttp.HandlerFor(m.registry, promhttp.HandlerOpts{})
}
