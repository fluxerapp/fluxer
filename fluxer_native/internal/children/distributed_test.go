// SPDX-License-Identifier: AGPL-3.0-or-later

package children

import (
	"maps"
	"strconv"
	"strings"
	"testing"
	"time"

	"github.com/fluxerapp/fluxer/fluxer_native/internal/sizing"
	"github.com/fluxerapp/fluxer/fluxer_native/internal/spec"
)

func distributedConfig(t *testing.T, services string, extra map[string]string) Config {
	t.Helper()
	vars := map[string]string{
		spec.DistributedEnv:          "true",
		spec.ServicesEnv:             services,
		"FLUXER_DOMAIN":              "chat.example.com",
		"FLUXER_POSTGRES_URL":        "postgres://fluxer:pw@postgres.default.svc.cluster.local:5432/fluxer",
		"FLUXER_KV_URL":              "redis://:pw@valkey.default.svc.cluster.local:6379/0",
		"FLUXER_NATS_URL":            "nats://nats.default.svc.cluster.local:4222",
		"FLUXER_NATS_AUTH_TOKEN":     "token",
		"FLUXER_S3_ENDPOINT":         "http://seaweedfs.default.svc.cluster.local:8333",
		"FLUXER_MEILISEARCH_BUNDLED": "false",
		"FLUXER_SEARCH_URL":          "http://meilisearch.default.svc.cluster.local:7700",
		"FLUXER_LIVEKIT_BUNDLED":     "false",
	}
	maps.Copy(vars, extra)
	selected, err := spec.SelectedServices(vars)
	if err != nil {
		t.Fatal(err)
	}
	return Config{
		Layout:      spec.Layout{Data: t.TempDir(), Runtime: t.TempDir()},
		Root:        "/opt/fluxer/current",
		Vars:        vars,
		Host:        sizing.Host{CPUs: 4},
		Distributed: true,
		Services:    selected,
	}
}

func TestDistributedSpecsSelectServices(t *testing.T) {
	c := distributedConfig(t, "api", nil)
	specs, err := Specs(c)
	if err != nil {
		t.Fatal(err)
	}
	if len(specs) != 1 || specs[0].Name != spec.API {
		t.Fatalf("specs are %v, want exactly the api child", specs)
	}
	api := specs[0]
	if !api.Core {
		t.Error("the selected child is not core, so the pod would report ready while it is down")
	}
	if len(api.Deps) != 0 {
		t.Errorf("api keeps cross-pod dependencies %v", api.Deps)
	}
	if !strings.Contains(strings.Join(api.Argv, " "), "AppEntrypoint.js") {
		t.Errorf("api argv is %v", api.Argv)
	}
	for _, p := range api.Probes {
		if p.Kind == spec.ProbeFileFresh {
			t.Error("the api child keeps the worker heartbeat probe, but the worker runs in its own pod")
		}
	}
}

func TestDistributedWorkerChild(t *testing.T) {
	c := distributedConfig(t, "worker", nil)
	specs, err := Specs(c)
	if err != nil {
		t.Fatal(err)
	}
	if len(specs) != 1 || specs[0].Name != spec.Worker {
		t.Fatalf("specs are %v, want exactly the worker child", specs)
	}
	w := specs[0]
	if !strings.Contains(strings.Join(w.Argv, " "), "WorkerEntrypoint.js") {
		t.Errorf("worker argv is %v", w.Argv)
	}
	if w.StopTimeout != 120*time.Second {
		t.Errorf("worker stop timeout is %s, want 120s for the job drain", w.StopTimeout)
	}
	var heartbeat bool
	for _, p := range w.Probes {
		if p.Kind == spec.ProbeFileFresh && p.File == c.Layout.WorkerHeartbeatOf(spec.Worker) {
			heartbeat = true
		}
	}
	if !heartbeat {
		t.Errorf("worker probes are %v, want a freshness probe on its heartbeat file", w.Probes)
	}
	env, err := c.env(spec.Worker)
	if err != nil {
		t.Fatal(err)
	}
	if env["FLUXER_API_EMBEDDED_WORKER"] != "false" {
		t.Errorf("worker FLUXER_API_EMBEDDED_WORKER = %q", env["FLUXER_API_EMBEDDED_WORKER"])
	}
	if env[spec.WorkerHeartbeatEnv] != c.Layout.WorkerHeartbeatOf(spec.Worker) {
		t.Errorf("worker heartbeat env = %q", env[spec.WorkerHeartbeatEnv])
	}
}

func TestDistributedSpecsRequireServices(t *testing.T) {
	c := distributedConfig(t, "", nil)
	c.Services = map[string]bool{}
	if _, err := Specs(c); err == nil || !strings.Contains(err.Error(), spec.ServicesEnv) {
		t.Fatalf("expected an empty %s error, got %v", spec.ServicesEnv, err)
	}
}

func TestDistributedSpecsRequireNatsURL(t *testing.T) {
	c := distributedConfig(t, "api", map[string]string{"FLUXER_NATS_URL": ""})
	if _, err := Specs(c); err == nil || !strings.Contains(err.Error(), "FLUXER_NATS_URL") {
		t.Fatalf("expected a FLUXER_NATS_URL error, got %v", err)
	}
}

func TestDistributedSpecsMissingService(t *testing.T) {
	c := distributedConfig(t, "unfurl", map[string]string{"FLUXER_UNFURL_ENABLED": "false"})
	if _, err := Specs(c); err == nil || !strings.Contains(err.Error(), "unfurl") {
		t.Fatalf("expected an error naming the missing unfurl service, got %v", err)
	}
}

func TestDistributedEnvBindsAnyAddress(t *testing.T) {
	c := distributedConfig(t, "api", nil)
	env, err := c.env(spec.API)
	if err != nil {
		t.Fatal(err)
	}
	if env["FLUXER_API_HOST"] != spec.AnyAddress {
		t.Errorf("distributed FLUXER_API_HOST = %q, want %s", env["FLUXER_API_HOST"], spec.AnyAddress)
	}
	if env["FLUXER_API_PORT"] != strconv.Itoa(spec.PortAPI) {
		t.Errorf("distributed FLUXER_API_PORT = %q", env["FLUXER_API_PORT"])
	}
	if env["FLUXER_NATS_URL"] != c.Vars["FLUXER_NATS_URL"] {
		t.Errorf("distributed FLUXER_NATS_URL = %q, want the configured %q", env["FLUXER_NATS_URL"], c.Vars["FLUXER_NATS_URL"])
	}
	if env["FLUXER_API_EMBEDDED_WORKER"] == "true" {
		t.Error("distributed api embeds the worker, which runs in its own pod")
	}

	monolith := c
	monolith.Distributed = false
	monolith.Services = nil
	monolith.Vars = maps.Clone(c.Vars)
	delete(monolith.Vars, spec.DistributedEnv)
	delete(monolith.Vars, spec.ServicesEnv)
	env, err = monolith.env(spec.API)
	if err != nil {
		t.Fatal(err)
	}
	if env["FLUXER_API_HOST"] != spec.Loopback {
		t.Errorf("monolith FLUXER_API_HOST = %q, want %s", env["FLUXER_API_HOST"], spec.Loopback)
	}
	if env["FLUXER_NATS_URL"] != "nats://"+spec.Addr(spec.PortNATS) {
		t.Errorf("monolith FLUXER_NATS_URL = %q, want the embedded server", env["FLUXER_NATS_URL"])
	}
	if env["FLUXER_API_EMBEDDED_WORKER"] != "true" {
		t.Errorf("monolith FLUXER_API_EMBEDDED_WORKER = %q, want true", env["FLUXER_API_EMBEDDED_WORKER"])
	}
}

func TestDistributedEnvKeepsInternalEndpoints(t *testing.T) {
	endpoint := "http://fluxer-api.default.svc.cluster.local:18080"
	c := distributedConfig(t, "api", map[string]string{"FLUXER_INTERNAL_API_ENDPOINT": endpoint})
	env, err := c.env(spec.API)
	if err != nil {
		t.Fatal(err)
	}
	if env["FLUXER_INTERNAL_API_ENDPOINT"] != endpoint {
		t.Errorf("distributed FLUXER_INTERNAL_API_ENDPOINT = %q, want %q", env["FLUXER_INTERNAL_API_ENDPOINT"], endpoint)
	}

	monolith := c
	monolith.Distributed = false
	monolith.Services = nil
	monolith.Vars = maps.Clone(c.Vars)
	delete(monolith.Vars, spec.DistributedEnv)
	delete(monolith.Vars, spec.ServicesEnv)
	env, err = monolith.env(spec.API)
	if err != nil {
		t.Fatal(err)
	}
	if env["FLUXER_INTERNAL_API_ENDPOINT"] != spec.URL(spec.PortAPI) {
		t.Errorf("monolith FLUXER_INTERNAL_API_ENDPOINT = %q, want the loopback URL", env["FLUXER_INTERNAL_API_ENDPOINT"])
	}
}

func TestEdgeUpstreamValidation(t *testing.T) {
	if _, err := edgeUpstream(map[string]string{"FLUXER_EDGE_API_UPSTREAM": "api.default.svc.cluster.local:18080"}, "FLUXER_EDGE_API_UPSTREAM"); err != nil {
		t.Errorf("valid upstream refused: %v", err)
	}
	for _, bad := range []string{"http://api:18080", "api", "api:0", "api:70000", "api :18080"} {
		if _, err := edgeUpstream(map[string]string{"FLUXER_EDGE_API_UPSTREAM": bad}, "FLUXER_EDGE_API_UPSTREAM"); err == nil {
			t.Errorf("upstream %q accepted", bad)
		}
	}
}
