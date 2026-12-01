// SPDX-License-Identifier: AGPL-3.0-or-later

package main

import (
	"context"
	"crypto/subtle"
	"encoding/json"
	"errors"
	"log/slog"
	"net/http"
	"os"
	"os/signal"
	"strconv"
	"strings"
	"syscall"
	"time"
)

const defaultDrainSeconds = 30

const shutdownTimeout = 5 * time.Second

func main() {
	logger := slog.New(slog.NewJSONHandler(os.Stdout, &slog.HandlerOptions{Level: logLevel()}))
	slog.SetDefault(logger)
	port := envOr("FLUXER_STAGE_RELAY_PORT", "8080")
	metricsPort := envOr("FLUXER_STAGE_RELAY_METRICS_PORT", "9090")
	if metricsPort == port {
		logger.Error("FLUXER_STAGE_RELAY_METRICS_PORT must differ from FLUXER_STAGE_RELAY_PORT")
		os.Exit(1)
	}
	drain, err := strconv.Atoi(envOr("FLUXER_STAGE_RELAY_DRAIN_SECONDS", strconv.Itoa(defaultDrainSeconds)))
	if err != nil || drain < 0 {
		logger.Error("FLUXER_STAGE_RELAY_DRAIN_SECONDS must be a whole number of seconds")
		os.Exit(1)
	}
	secret := os.Getenv("FLUXER_STAGE_RELAY_SECRET")
	if secret == "" {
		logger.Error("FLUXER_STAGE_RELAY_SECRET is not set, refusing to start")
		os.Exit(1)
	}
	relay := newRelay(logger)
	server := &http.Server{
		Addr:              ":" + port,
		Handler:           newHandler(relay, secret),
		ReadHeaderTimeout: 5 * time.Second,
		ReadTimeout:       10 * time.Second,
		WriteTimeout:      20 * time.Second,
	}
	metricsMux := http.NewServeMux()
	metricsMux.Handle("GET /_metrics", relay.metrics.handler())
	metricsServer := &http.Server{
		Addr:              ":" + metricsPort,
		Handler:           metricsMux,
		ReadHeaderTimeout: 5 * time.Second,
		WriteTimeout:      20 * time.Second,
	}
	stopReconcile := make(chan struct{})
	go relay.reconcileLoop(stopReconcile)
	failed := make(chan error, 2)
	go serve(server, failed)
	go serve(metricsServer, failed)
	logger.Info("stage relay listening", "port", port, "metrics_port", metricsPort, "boot_id", relay.bootID)
	signals := make(chan os.Signal, 2)
	signal.Notify(signals, syscall.SIGINT, syscall.SIGTERM)
	select {
	case err := <-failed:
		logger.Error("stage relay stopped", "error", err)
		os.Exit(1)
	case <-signals:
	}
	relay.draining.Store(true)
	logger.Info("draining stages", "stages", relay.count(), "drain_seconds", drain)
	waitForDrain(relay, time.Duration(drain)*time.Second, signals)
	ctx, cancel := context.WithTimeout(context.Background(), shutdownTimeout)
	defer cancel()
	_ = server.Shutdown(ctx)
	close(stopReconcile)
	remaining := relay.count()
	relay.closeAll()
	_ = metricsServer.Shutdown(ctx)
	logger.Info("stage relay stopped", "stages_closed", remaining)
}

func serve(server *http.Server, failed chan<- error) {
	if err := server.ListenAndServe(); err != nil && !errors.Is(err, http.ErrServerClosed) {
		failed <- err
	}
}

func waitForDrain(relay *Relay, limit time.Duration, signals <-chan os.Signal) {
	deadline := time.NewTimer(limit)
	defer deadline.Stop()
	ticker := time.NewTicker(250 * time.Millisecond)
	defer ticker.Stop()
	for relay.count() > 0 {
		select {
		case <-deadline.C:
			return
		case <-signals:
			return
		case <-ticker.C:
		}
	}
}

func envOr(name, fallback string) string {
	if value := os.Getenv(name); value != "" {
		return value
	}
	return fallback
}

func logLevel() slog.Level {
	switch strings.ToLower(os.Getenv("FLUXER_STAGE_RELAY_LOG_LEVEL")) {
	case "debug":
		return slog.LevelDebug
	case "warn":
		return slog.LevelWarn
	case "error":
		return slog.LevelError
	default:
		return slog.LevelInfo
	}
}

const maxBodyBytes = 4 << 20

func newHandler(relay *Relay, secret string) http.Handler {
	mux := http.NewServeMux()
	mux.HandleFunc("GET /livez", func(w http.ResponseWriter, r *http.Request) {
		writeJSON(w, http.StatusOK, map[string]bool{"ok": true})
	})
	mux.HandleFunc("GET /readyz", func(w http.ResponseWriter, r *http.Request) {
		if relay.draining.Load() {
			writeJSON(w, http.StatusServiceUnavailable, map[string]bool{"ok": false})
			return
		}
		writeJSON(w, http.StatusOK, map[string]bool{"ok": true})
	})
	mux.HandleFunc("GET /health", authorized(secret, func(w http.ResponseWriter, r *http.Request) {
		writeJSON(w, http.StatusOK, relay.health())
	}))
	mux.HandleFunc("PUT /stages/{id}", authorized(secret, func(w http.ResponseWriter, r *http.Request) {
		var body stageState
		if !readJSON(w, r, &body) {
			return
		}
		if body.Version == 0 || body.Origin.URL == "" || body.Origin.Room == "" || body.Origin.Token == "" {
			writeJSON(w, http.StatusBadRequest, map[string]string{"error": "origin_and_version_required"})
			return
		}
		result, version := relay.apply(r.PathValue("id"), body)
		if result == resultDraining {
			writeJSON(w, http.StatusServiceUnavailable, map[string]string{"error": "draining"})
			return
		}
		writeJSON(w, http.StatusOK, map[string]any{"ok": true, "result": result, "version": version, "boot_id": relay.bootID})
	}))
	mux.HandleFunc("DELETE /stages/{id}", authorized(secret, func(w http.ResponseWriter, r *http.Request) {
		found := relay.close(r.PathValue("id"))
		writeJSON(w, http.StatusOK, map[string]bool{"ok": true, "found": found})
	}))
	return mux
}

func authorized(secret string, next http.HandlerFunc) http.HandlerFunc {
	return func(w http.ResponseWriter, r *http.Request) {
		given := strings.TrimPrefix(r.Header.Get("Authorization"), "Bearer ")
		if secret == "" || subtle.ConstantTimeCompare([]byte(given), []byte(secret)) != 1 {
			writeJSON(w, http.StatusUnauthorized, map[string]string{"error": "unauthorized"})
			return
		}
		next(w, r)
	}
}

func readJSON(w http.ResponseWriter, r *http.Request, into any) bool {
	decoder := json.NewDecoder(http.MaxBytesReader(w, r.Body, maxBodyBytes))
	if err := decoder.Decode(into); err != nil {
		writeJSON(w, http.StatusBadRequest, map[string]string{"error": "invalid_body"})
		return false
	}
	return true
}

func writeJSON(w http.ResponseWriter, status int, body any) {
	w.Header().Set("Content-Type", "application/json")
	w.WriteHeader(status)
	_ = json.NewEncoder(w).Encode(body)
}
