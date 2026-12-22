// SPDX-License-Identifier: AGPL-3.0-or-later

package natsembed

import (
	"errors"
	"os"
	"path/filepath"
	"strings"
	"sync"

	"github.com/nats-io/nats-server/v2/server"
)

type consumerWatch struct {
	logger  server.Logger
	store   string
	mu      sync.Mutex
	corrupt []string
}

func (w *consumerWatch) Noticef(format string, v ...any) {
	if w.logger != nil {
		w.logger.Noticef(format, v...)
	}
}

func (w *consumerWatch) Warnf(format string, v ...any) {
	if dir, ok := w.corruptConsumerDir(format, v); ok {
		w.mu.Lock()
		w.corrupt = append(w.corrupt, dir)
		w.mu.Unlock()
	}
	if w.logger != nil {
		w.logger.Warnf(format, v...)
	}
}

func (w *consumerWatch) Fatalf(format string, v ...any) {
	if w.logger != nil {
		w.logger.Fatalf(format, v...)
	}
}

func (w *consumerWatch) Errorf(format string, v ...any) {
	if w.logger != nil {
		w.logger.Errorf(format, v...)
	}
}

func (w *consumerWatch) Debugf(format string, v ...any) {
	if w.logger != nil {
		w.logger.Debugf(format, v...)
	}
}

func (w *consumerWatch) Tracef(format string, v ...any) {
	if w.logger != nil {
		w.logger.Tracef(format, v...)
	}
}

func (w *consumerWatch) corruptConsumerDir(format string, v []any) (string, bool) {
	if !strings.Contains(format, "Error adding consumer '") || len(v) != 4 {
		return "", false
	}
	err, ok := v[3].(error)
	if !ok || !server.IsNatsErr(err, server.JSConsumerStoreFailedErrF) || !strings.Contains(err.Error(), "corrupt state file") {
		return "", false
	}
	parts := make([]string, 3)
	for i := range parts {
		name, ok := v[i].(string)
		if !ok || name == "" || name != filepath.Base(name) || !filepath.IsLocal(name) {
			return "", false
		}
		parts[i] = name
	}
	return filepath.Join(w.store, server.JetStreamStoreDir, parts[0], "streams", parts[1], "obs", parts[2]), true
}

func (w *consumerWatch) take() []string {
	w.mu.Lock()
	defer w.mu.Unlock()
	dirs := w.corrupt
	w.corrupt = nil
	return dirs
}

func (s *Server) dropCorruptConsumers() error {
	dirs := s.consumers.take()
	if len(dirs) == 0 {
		return nil
	}
	if err := s.DisableJetStream(); err != nil {
		return err
	}
	var errs []error
	for _, dir := range dirs {
		if err := os.RemoveAll(dir); err != nil {
			errs = append(errs, err)
			continue
		}
		s.Warnf("Removed consumer %s with a corrupt state file, its stream keeps every message and the consumer is created again", dir)
	}
	cfg := s.jetstream
	return errors.Join(append(errs, s.EnableJetStream(&cfg))...)
}
