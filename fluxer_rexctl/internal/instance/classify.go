// SPDX-License-Identifier: AGPL-3.0-or-later

package instance

import (
	"encoding/json"
	"fmt"
	"os"
	"path/filepath"
	"slices"
	"strings"

	"go.yaml.in/yaml/v4"
)

type Kind string

const (
	KindNone       Kind = ""
	KindManaged    Kind = "managed"
	KindHandRunOld Kind = "hand-run-old"
	KindHandRunNew Kind = "hand-run-new"
	KindEjectedOld Kind = "ejected-old"
	KindUnclear    Kind = "unclear"
)

const (
	ComposeEnvFile = "fluxer.env"
	ReleaseImage   = "ghcr.io/fluxerapp/fluxer"
	ReleaseData    = "/var/lib/fluxer"
)

type FolderError struct {
	Dir    string
	Kind   Kind
	Failed []string
}

func (e *FolderError) Error() string {
	return fmt.Sprintf("instance: %s in %s", e.Kind, e.Dir)
}

func (e *FolderError) Is(target error) bool { return target == ErrLegacy }

func Classify(dir string) Kind {
	kind, _ := classify(dir)
	return kind
}

func classify(dir string) (Kind, []string) {
	if data, err := os.ReadFile(filepath.Join(dir, StateDirName, StateFileName)); err == nil {
		if ejectedOld(data) {
			return KindEjectedOld, nil
		}
		return KindManaged, nil
	}
	envPath := filepath.Join(dir, EnvFileName)
	env, _, envErr := loadLegacyEnv(envPath)
	var envMap map[string]string
	if env != nil {
		envMap = env.Map()
	}
	files, err := resolveComposeFiles(dir, envMap, os.Environ())
	if err != nil || len(files) == 0 {
		return KindNone, nil
	}
	services, readErr := composeServices(files, envMap)
	if exists(filepath.Join(dir, ComposeEnvFile)) && readErr == nil && releaseService(services) {
		return KindHandRunNew, nil
	}
	if !exists(envPath) {
		return KindNone, nil
	}
	var failed []string
	switch {
	case envErr != nil:
		failed = append(failed, fmt.Sprintf("rexctl can't read %s: %v", EnvFileName, envErr))
	case !hasFluxerKey(env):
		failed = append(failed, EnvFileName+" has no FLUXER_ setting.")
	}
	switch {
	case readErr != nil:
		failed = append(failed, readErr.Error())
	case len(services) <= 1:
		failed = append(failed, fmt.Sprintf("The compose files run %d %s, and the older layout runs one per service.", len(services), plural(len(services), "service", "services")))
	}
	if len(failed) == 0 {
		return KindHandRunOld, nil
	}
	if main := filepath.Base(files[0]); main != "docker-compose.yml" && !composeFileSet(envMap) && isFile(filepath.Join(dir, "docker-compose.yml")) {
		failed = append(failed, fmt.Sprintf("%s and docker-compose.yml are both in the folder, and docker compose uses %s. If Fluxer runs from docker-compose.yml, move %s out of the folder.", main, main, main))
	}
	return KindUnclear, failed
}

func HandRunProblems(dir string) []string {
	if !exists(filepath.Join(dir, ComposeEnvFile)) {
		return nil
	}
	env, _, _ := loadLegacyEnv(filepath.Join(dir, EnvFileName))
	var envMap map[string]string
	if env != nil {
		envMap = env.Map()
	}
	files, err := resolveComposeFiles(dir, envMap, os.Environ())
	if err != nil || len(files) == 0 {
		return nil
	}
	main := filepath.Base(files[0])
	services, err := composeServices(files, envMap)
	if err != nil {
		return []string{err.Error()}
	}
	if len(services) != 1 {
		names := make([]string, 0, len(services))
		for name := range services {
			names = append(names, name)
		}
		slices.Sort(names)
		return []string{fmt.Sprintf("%s runs %d %s (%s), and rexctl adopt only takes over a compose file that runs Fluxer alone. Move the other services into their own compose file.", main, len(services), plural(len(services), "service", "services"), strings.Join(names, ", "))}
	}
	var problems []string
	for name, svc := range services {
		if !strings.HasPrefix(svc.Image, ReleaseImage+":") && !taggedImage(svc.Image) {
			problems = append(problems, fmt.Sprintf("The %s service runs %q, and rexctl adopt needs %s with a release tag.", name, svc.Image, ReleaseImage))
		}
		if !slices.ContainsFunc(svc.Volumes, func(v any) bool { return volumeTarget(v) == ReleaseData }) {
			problems = append(problems, fmt.Sprintf("The %s service has no volume at %s.", name, ReleaseData))
		}
	}
	return problems
}

func plural(n int, one, many string) string {
	if n == 1 {
		return one
	}
	return many
}

func ejectedOld(data []byte) bool {
	var head struct {
		Runtime string   `json:"runtime"`
		Ejected *Ejected `json:"ejected"`
	}
	if json.Unmarshal(data, &head) != nil || head.Ejected == nil {
		return false
	}
	return head.Runtime == "" || head.Runtime == RuntimeCompose
}

type composeService struct {
	Image   string `yaml:"image"`
	Volumes []any  `yaml:"volumes"`
}

func composeServices(files []string, env map[string]string) (map[string]composeService, error) {
	out := map[string]composeService{}
	seen := map[string]bool{}
	queue := slices.Clone(files)
	for len(queue) > 0 {
		f := queue[0]
		queue = queue[1:]
		if seen[f] {
			continue
		}
		seen[f] = true
		data, err := os.ReadFile(f)
		if err != nil {
			return nil, fmt.Errorf("rexctl can't read %s.", filepath.Base(f))
		}
		var doc struct {
			Services map[string]composeService `yaml:"services"`
		}
		if err := yaml.Unmarshal(data, &doc); err != nil {
			return nil, fmt.Errorf("%s isn't a compose file rexctl can read.", filepath.Base(f))
		}
		refs, err := readComposeRefs(f, env)
		if err != nil {
			return nil, fmt.Errorf("%s isn't a compose file rexctl can read.", filepath.Base(f))
		}
		queue = append(queue, refs.includes...)
		for name, svc := range doc.Services {
			cur := out[name]
			if svc.Image != "" {
				cur.Image = svc.Image
			}
			cur.Volumes = append(cur.Volumes, svc.Volumes...)
			out[name] = cur
		}
	}
	return out, nil
}

func releaseService(services map[string]composeService) bool {
	if len(services) != 1 {
		return false
	}
	for _, svc := range services {
		if !strings.HasPrefix(svc.Image, ReleaseImage+":") && !taggedImage(svc.Image) {
			return false
		}
		return slices.ContainsFunc(svc.Volumes, func(v any) bool { return volumeTarget(v) == ReleaseData })
	}
	return false
}

func taggedImage(image string) bool {
	i := strings.LastIndex(image, ":")
	return i > strings.LastIndex(image, "/") && i < len(image)-1 && !strings.Contains(image, "${")
}

func volumeTarget(v any) string {
	switch v := v.(type) {
	case string:
		parts := strings.Split(v, ":")
		if len(parts) < 2 {
			return ""
		}
		return filepath.Clean(parts[1])
	case map[string]any:
		t, _ := v["target"].(string)
		if t == "" {
			return ""
		}
		return filepath.Clean(t)
	}
	return ""
}

func folderError(dir string, withNew bool) error {
	kind, failed := classify(dir)
	switch {
	case kind == KindHandRunOld, kind == KindUnclear, withNew && kind == KindHandRunNew:
		return &FolderError{Dir: dir, Kind: kind, Failed: failed}
	}
	return nil
}
