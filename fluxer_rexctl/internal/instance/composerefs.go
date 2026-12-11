// SPDX-License-Identifier: AGPL-3.0-or-later

package instance

import (
	"fmt"
	"maps"
	"os"
	"path/filepath"
	"slices"

	"github.com/compose-spec/compose-go/v2/template"
	"go.yaml.in/yaml/v4"
)

type composeRefs struct {
	includes []string
	extends  []string
	envFiles []string
	local    bool
}

func (r composeRefs) composed() bool {
	return r.local || len(r.includes)+len(r.extends)+len(r.envFiles) > 0
}

func readComposeRefs(file string, env map[string]string) (composeRefs, error) {
	data, err := os.ReadFile(file)
	if err != nil {
		return composeRefs{}, err
	}
	var doc struct {
		Include  any                       `yaml:"include"`
		Services map[string]map[string]any `yaml:"services"`
	}
	if err := yaml.Unmarshal(data, &doc); err != nil {
		return composeRefs{}, fmt.Errorf("%s: %w", filepath.Base(file), err)
	}
	dir := filepath.Dir(file)
	at := func(p string) string {
		p = substituteRef(p, env)
		if p == "" {
			return ""
		}
		if !filepath.IsAbs(p) {
			p = filepath.Join(dir, p)
		}
		return filepath.Clean(p)
	}
	var r composeRefs
	add := func(list *[]string, p string) {
		if p = at(p); p != "" && !slices.Contains(*list, p) {
			*list = append(*list, p)
		}
	}
	for _, entry := range listOf(doc.Include) {
		switch e := entry.(type) {
		case string:
			add(&r.includes, e)
			add(&r.envFiles, includeDotEnv(at(e), nil, at))
		case map[string]any:
			paths := stringsOf(e["path"])
			for _, p := range paths {
				add(&r.includes, p)
			}
			files := stringsOf(e["env_file"])
			for _, p := range files {
				add(&r.envFiles, p)
			}
			if len(files) == 0 && len(paths) > 0 {
				add(&r.envFiles, includeDotEnv(at(paths[0]), e["project_directory"], at))
			}
		}
	}
	for _, name := range slices.Sorted(maps.Keys(doc.Services)) {
		svc := doc.Services[name]
		if _, ok := svc["extends"]; ok {
			r.local = true
		}
		if ext, ok := svc["extends"].(map[string]any); ok {
			if f, ok := ext["file"].(string); ok && f != "" {
				add(&r.extends, f)
			}
		}
		for _, entry := range listOf(svc["env_file"]) {
			switch e := entry.(type) {
			case string:
				add(&r.envFiles, e)
			case map[string]any:
				if p, ok := e["path"].(string); ok {
					add(&r.envFiles, p)
				}
			}
		}
	}
	return r, nil
}

func includeDotEnv(main string, project any, at func(string) string) string {
	dir := filepath.Dir(main)
	if p, ok := project.(string); ok && p != "" {
		dir = at(p)
	}
	if main == "" || dir == "" {
		return ""
	}
	return filepath.Join(dir, ".env")
}

func listOf(v any) []any {
	switch v := v.(type) {
	case nil:
		return nil
	case []any:
		return v
	}
	return []any{v}
}

func stringsOf(v any) []string {
	var out []string
	for _, e := range listOf(v) {
		if s, ok := e.(string); ok {
			out = append(out, s)
		}
	}
	return out
}

func substituteRef(s string, env map[string]string) string {
	out, err := template.Substitute(s, func(k string) (string, bool) {
		if v, ok := os.LookupEnv(k); ok {
			return v, true
		}
		v, ok := env[k]
		return v, ok
	})
	if err != nil {
		return s
	}
	return out
}

type composeLayout struct {
	composed   bool
	compose    []string
	envFiles   []string
	referenced []string
}

func walkComposeRefs(files []string, env map[string]string) (composeLayout, error) {
	var l composeLayout
	seen := map[string]bool{}
	queue := slices.Clone(files)
	for len(queue) > 0 {
		f := queue[0]
		queue = queue[1:]
		if seen[f] {
			continue
		}
		seen[f] = true
		if !slices.Contains(files, f) {
			l.compose = append(l.compose, f)
		}
		if !isFile(f) {
			continue
		}
		r, err := readComposeRefs(f, env)
		if err != nil {
			return l, err
		}
		l.composed = l.composed || r.composed()
		queue = append(queue, r.includes...)
		queue = append(queue, r.extends...)
		for _, ref := range slices.Concat(r.includes, r.extends) {
			if !slices.Contains(l.referenced, ref) {
				l.referenced = append(l.referenced, ref)
			}
		}
		for _, e := range r.envFiles {
			if !slices.Contains(l.envFiles, e) {
				l.envFiles = append(l.envFiles, e)
			}
		}
	}
	return l, nil
}
