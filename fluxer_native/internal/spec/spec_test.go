// SPDX-License-Identifier: AGPL-3.0-or-later

package spec

import (
	"strings"
	"testing"
)

func TestSelectedServices(t *testing.T) {
	set, err := SelectedServices(map[string]string{ServicesEnv: "api, worker ,gateway"})
	if err != nil {
		t.Fatal(err)
	}
	for _, name := range []string{API, Worker, Gateway} {
		if !set[name] {
			t.Errorf("%s is not selected", name)
		}
	}
	if len(set) != 3 {
		t.Errorf("selected %v, want exactly api, worker, gateway", set)
	}
}

func TestSelectedServicesRejectsUnknown(t *testing.T) {
	_, err := SelectedServices(map[string]string{ServicesEnv: "api,postgres"})
	if err == nil || !strings.Contains(err.Error(), "postgres") {
		t.Fatalf("expected an error naming postgres, got %v", err)
	}
}

func TestDistributedModes(t *testing.T) {
	base := map[string]string{DistributedEnv: "true"}
	if _, err := ResolveModes(base, t.TempDir()); err != nil {
		t.Fatalf("default modes in distributed mode: %v", err)
	}
	single := map[string]string{DistributedEnv: "true", RustProcessEnv: string(RustSingle)}
	if _, err := ResolveModes(single, t.TempDir()); err == nil {
		t.Error("distributed mode accepts a single Rust process")
	}
	filesystem := map[string]string{DistributedEnv: "true", StorageBackendEnv: string(StorageFilesystem)}
	if _, err := ResolveModes(filesystem, t.TempDir()); err == nil {
		t.Error("distributed mode accepts filesystem object storage")
	}
	monolith := map[string]string{RustProcessEnv: string(RustSingle), StorageBackendEnv: string(StorageFilesystem)}
	if _, err := ResolveModes(monolith, t.TempDir()); err != nil {
		t.Errorf("monolith mode refuses single process and filesystem storage: %v", err)
	}
}
