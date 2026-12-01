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
	"strings"
	"syscall"
	"time"
)

func main() {
	logger := slog.New(slog.NewJSONHandler(os.Stdout, &slog.HandlerOptions{Level: logLevel()}))
	slog.SetDefault(logger)
	port := os.Getenv("FLUXER_STAGE_RELAY_PORT")
	if port == "" {
		port = "8080"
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
	stop := make(chan os.Signal, 1)
	signal.Notify(stop, syscall.SIGINT, syscall.SIGTERM)
	go func() {
		<-stop
		ctx, cancel := context.WithTimeout(context.Background(), 10*time.Second)
		defer cancel()
		_ = server.Shutdown(ctx)
		relay.closeAll()
	}()
	go relay.reconcileLoop()
	logger.Info("stage relay listening", "port", port)
	if err := server.ListenAndServe(); err != nil && !errors.Is(err, http.ErrServerClosed) {
		logger.Error("stage relay stopped", "error", err)
		os.Exit(1)
	}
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
	mux.HandleFunc("GET /health", func(w http.ResponseWriter, r *http.Request) {
		writeJSON(w, http.StatusOK, relay.health())
	})
	mux.HandleFunc("POST /stages/{id}", authorized(secret, func(w http.ResponseWriter, r *http.Request) {
		var body ensureRequest
		if !readJSON(w, r, &body) {
			return
		}
		if body.OriginURL == "" || body.OriginRoom == "" || body.OriginToken == "" {
			writeJSON(w, http.StatusBadRequest, map[string]string{"error": "origin_required"})
			return
		}
		relay.ensure(r.PathValue("id"), body)
		writeJSON(w, http.StatusOK, map[string]bool{"ok": true})
	}))
	mux.HandleFunc("PUT /stages/{id}/speakers", authorized(secret, func(w http.ResponseWriter, r *http.Request) {
		var body speakersRequest
		if !readJSON(w, r, &body) {
			return
		}
		if !relay.setSpeakers(r.PathValue("id"), body.Speakers) {
			writeJSON(w, http.StatusNotFound, map[string]string{"error": "unknown_stage"})
			return
		}
		writeJSON(w, http.StatusOK, map[string]bool{"ok": true})
	}))
	mux.HandleFunc("DELETE /stages/{id}", authorized(secret, func(w http.ResponseWriter, r *http.Request) {
		if !relay.close(r.PathValue("id")) {
			writeJSON(w, http.StatusNotFound, map[string]string{"error": "unknown_stage"})
			return
		}
		writeJSON(w, http.StatusOK, map[string]bool{"ok": true})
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
