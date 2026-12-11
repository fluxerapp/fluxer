// SPDX-License-Identifier: AGPL-3.0-or-later

package stack

import (
	"bytes"
	"encoding/json"
	"errors"
	"fmt"
	"maps"
	"slices"
	"strconv"
	"strings"

	"go.yaml.in/yaml/v4"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/envdiff"
)

const (
	RustService      = "rust"
	rustServicesVar  = "FLUXER_SERVER_SERVICES"
	rustAdminPort    = 18083
	rustSvcPortVar   = "FLUXER_SVC_PORT"
	rustAdminPortVar = "FLUXER_ADMIN_PORT"
)

var RustServices = []string{"snowflakes", "users", "messages", "gifs", "unfurl", "push", "app-proxy", "admin"}

var rustSvcPorts = map[string]int{"snowflakes": 18090, "users": 18091, "messages": 18092, "gifs": 18093, "unfurl": 18094}

var rustImageEnv = map[string]map[string]string{
	"app-proxy": {
		"FLUXER_SELF_HOSTED":         "true",
		"FLUXER_STATIC_CDN_ENDPOINT": "",
		"FLUXER_APP_PROXY_HOST":      "0.0.0.0",
		"FLUXER_APP_PROXY_PORT":      "8080",
	},
	"admin": {
		"FLUXER_ADMIN_HOST": "0.0.0.0",
		"FLUXER_ADMIN_PORT": "8080",
	},
}

var rustInherited = []string{
	"HTTP_PROXY", "HTTPS_PROXY", "NO_PROXY", "http_proxy", "https_proxy", "no_proxy",
	"SSL_CERT_FILE", "NODE_EXTRA_CA_CERTS", "RUST_LOG",
}

var rustProcessKeys = append([]string{"PATH", "HOME", "TMPDIR", "TOKIO_WORKER_THREADS", "MALLOC_ARENA_MAX", "LD_PRELOAD", "MALLOC_CONF"}, rustInherited...)

func RustSingle(settings map[string]string) bool {
	return strings.TrimSpace(settings["rust.process"]) == "single"
}

func RunsIn(name string, single bool) string {
	if single && slices.Contains(RustServices, name) {
		return RustService
	}
	return name
}

func rustServiceEnvs(files [][]byte) (map[string]map[string]string, error) {
	out := map[string]map[string]string{}
	for _, svc := range RustServices {
		out[svc] = maps.Clone(rustImageEnv[svc])
		if out[svc] == nil {
			out[svc] = map[string]string{}
		}
	}
	for i, data := range files {
		envs, err := serviceEnvs(data)
		if err != nil {
			return nil, err
		}
		for _, svc := range RustServices {
			env, ok := envs[svc]
			if i == 0 && !ok {
				return nil, fmt.Errorf("stack: %s has no %s service", ComposeFile, svc)
			}
			maps.Copy(out[svc], env)
		}
	}
	return out, nil
}

func singleProcessEnv(envs map[string]map[string]string) map[string]map[string]string {
	out := make(map[string]map[string]string, len(envs))
	for svc, env := range envs {
		env = maps.Clone(env)
		if port, ok := rustSvcPorts[svc]; ok {
			env[rustSvcPortVar] = strconv.Itoa(port)
		}
		if svc == "admin" {
			env[rustAdminPortVar] = strconv.Itoa(rustAdminPort)
		}
		out[svc] = env
	}
	return out
}

func rustEnv(files [][]byte) (map[string]string, error) {
	envs, err := rustServiceEnvs(files)
	if err != nil {
		return nil, err
	}
	merged, err := envdiff.Encode(singleProcessEnv(envs), rustProcessKeys)
	if err != nil {
		return nil, err
	}
	for _, k := range rustInherited {
		for _, svc := range RustServices {
			if v, ok := envs[svc][k]; ok {
				merged[k] = v
				break
			}
		}
	}
	return merged, nil
}

func serviceEnvs(data []byte) (map[string]map[string]string, error) {
	var doc struct {
		Services map[string]struct {
			Environment yaml.Node `yaml:"environment"`
		} `yaml:"services"`
	}
	if err := yaml.Unmarshal(data, &doc); err != nil {
		return nil, fmt.Errorf("stack: reading a compose file: %w", err)
	}
	out := map[string]map[string]string{}
	for name, svc := range doc.Services {
		env, err := envOf(&svc.Environment)
		if err != nil {
			return nil, fmt.Errorf("stack: %s: %w", name, err)
		}
		if env != nil {
			out[name] = env
		}
	}
	return out, nil
}

func envOf(n *yaml.Node) (map[string]string, error) {
	return envReader{}.read(n)
}

type envReader map[*yaml.Node]map[string]string

func (r envReader) read(n *yaml.Node) (map[string]string, error) {
	n = resolved(n)
	if out, ok := r[n]; ok {
		return out, nil
	}
	var out map[string]string
	var err error
	switch n.Kind {
	case 0:
		return nil, nil
	case yaml.MappingNode:
		out, err = r.mapping(n)
	case yaml.SequenceNode:
		out, err = r.list(n)
	default:
		return nil, errors.New("environment is neither a mapping nor a list")
	}
	if err != nil {
		return nil, err
	}
	r[n] = out
	return out, nil
}

func (r envReader) mapping(n *yaml.Node) (map[string]string, error) {
	var merged []*yaml.Node
	own := map[string]*string{}
	for i := 0; i+1 < len(n.Content); i += 2 {
		k, v := n.Content[i], resolved(n.Content[i+1])
		if k.ShortTag() == "!!merge" {
			if v.Kind == yaml.SequenceNode {
				merged = append(merged, v.Content...)
			} else {
				merged = append(merged, v)
			}
			continue
		}
		switch {
		case v.ShortTag() == "!!null":
			own[k.Value] = nil
		case v.Kind == yaml.ScalarNode:
			own[k.Value] = &v.Value
		default:
			return nil, fmt.Errorf("the value of %s isn't text", k.Value)
		}
	}
	out := map[string]string{}
	for _, m := range slices.Backward(merged) {
		if resolved(m).Kind != yaml.MappingNode {
			return nil, errors.New("a merge key in environment doesn't point to a mapping")
		}
		env, err := r.read(m)
		if err != nil {
			return nil, err
		}
		maps.Copy(out, env)
	}
	for k, v := range own {
		if v == nil {
			delete(out, k)
		} else {
			out[k] = *v
		}
	}
	return out, nil
}

func (r envReader) list(n *yaml.Node) (map[string]string, error) {
	out := make(map[string]string, len(n.Content))
	for _, item := range n.Content {
		item = resolved(item)
		if item.Kind != yaml.ScalarNode {
			return nil, errors.New("an item of environment isn't text")
		}
		if k, v, ok := strings.Cut(item.Value, "="); ok {
			out[k] = v
		}
	}
	return out, nil
}

func resolved(n *yaml.Node) *yaml.Node {
	for n.Kind == yaml.AliasNode && n.Alias != nil {
		n = n.Alias
	}
	return n
}

func renderRustOverlay(overlay []byte, files [][]byte) ([]byte, error) {
	env, err := rustEnv(files)
	if err != nil {
		return nil, err
	}
	var doc yaml.Node
	if err := yaml.Unmarshal(overlay, &doc); err != nil {
		return nil, fmt.Errorf("stack: %s isn't valid YAML: %w", OverlayFiles[OverlayRustServer], err)
	}
	if doc.Kind != yaml.DocumentNode || len(doc.Content) == 0 {
		return nil, fmt.Errorf("stack: %s is empty", OverlayFiles[OverlayRustServer])
	}
	target := mappingValue(mappingValue(mappingValue(doc.Content[0], "services"), RustService), "environment")
	if target == nil || target.Kind != yaml.MappingNode {
		return nil, fmt.Errorf("stack: %s has no environment for %s", OverlayFiles[OverlayRustServer], RustService)
	}
	static := map[string]bool{}
	for i := 0; i+1 < len(target.Content); i += 2 {
		static[target.Content[i].Value] = true
	}
	if slices.ContainsFunc(slices.Collect(maps.Keys(env)), func(k string) bool { return static[k] }) {
		return overlay, nil
	}
	for _, k := range slices.Sorted(maps.Keys(env)) {
		if static[k] {
			return nil, fmt.Errorf("stack: %s sets %s, which rexctl generates", OverlayFiles[OverlayRustServer], k)
		}
		target.Content = append(target.Content,
			&yaml.Node{Kind: yaml.ScalarNode, Tag: "!!str", Value: k},
			&yaml.Node{Kind: yaml.ScalarNode, Tag: "!!str", Value: env[k], Style: yaml.DoubleQuotedStyle})
	}
	var buf bytes.Buffer
	enc := yaml.NewEncoder(&buf)
	enc.SetIndent(2)
	if err := enc.Encode(&doc); err != nil {
		return nil, err
	}
	if err := enc.Close(); err != nil {
		return nil, err
	}
	return buf.Bytes(), nil
}

func ModeServices(settings map[string]string, services []string) (containers, inRust []string) {
	single := RustSingle(settings)
	for _, svc := range services {
		switch {
		case (svc == "seaweedfs" || svc == "seaweedfs-init") && FilesystemStorage(settings):
			continue
		case svc == ObjectsInitService && !FilesystemStorage(settings):
			continue
		case svc == "valkey" && KVPostgres(settings):
			continue
		}
		c := RunsIn(svc, single)
		if c != svc && !slices.Contains(inRust, svc) {
			inRust = append(inRust, svc)
		}
		if !slices.Contains(containers, c) {
			containers = append(containers, c)
		}
	}
	return containers, inRust
}

func RustLogService(line string) string {
	var entry struct {
		Spans []struct {
			Svc string `json:"svc"`
		} `json:"spans"`
		Target string `json:"target"`
	}
	if json.Unmarshal([]byte(line), &entry) != nil {
		return ""
	}
	if len(entry.Spans) > 0 && slices.Contains(RustServices, entry.Spans[0].Svc) {
		return entry.Spans[0].Svc
	}
	crate, _, _ := strings.Cut(entry.Target, "::")
	name, ok := strings.CutPrefix(crate, "fluxer_")
	if name = strings.ReplaceAll(name, "_", "-"); ok && slices.Contains(RustServices, name) {
		return name
	}
	return ""
}
