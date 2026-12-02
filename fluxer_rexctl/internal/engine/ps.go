// SPDX-License-Identifier: AGPL-3.0-or-later

package engine

import (
	"context"
	"errors"
	"net"
	"net/http"
	"path/filepath"
	"slices"
	"strconv"
	"strings"
	"time"

	cerrdefs "github.com/containerd/errdefs"
	"github.com/distribution/reference"
	"github.com/docker/compose/v5/pkg/api"
	"github.com/moby/moby/api/types/container"
	"github.com/moby/moby/api/types/mount"
	"github.com/moby/moby/api/types/volume"
	"github.com/moby/moby/client"
)

var errNoContainers = errors.New("engine: the project has no containers")

func projectFilter(project string) client.Filters {
	return make(client.Filters).Add("label", api.ProjectLabel+"="+project)
}

func (p *Project) PS(ctx context.Context) ([]Container, error) {
	c, err := p.Engine.api()
	if err != nil {
		return nil, err
	}
	res, err := c.ContainerList(ctx, client.ContainerListOptions{All: true, Filters: projectFilter(p.Name)})
	if err != nil {
		return nil, &Error{Op: "ps", Class: ClassOf(err), Err: err}
	}
	out := make([]Container, 0, len(res.Items))
	for _, s := range res.Items {
		if s.Labels[api.OneoffLabel] == "True" {
			continue
		}
		ct := Container{
			ID:      s.ID,
			Service: s.Labels[api.ServiceLabel],
			State:   strings.ToLower(string(s.State)),
			Image:   s.Image,
			ImageID: s.ImageID,
			Labels:  s.Labels,
			Created: time.Unix(s.Created, 0),
		}
		if len(s.Names) > 0 {
			ct.Name = strings.TrimPrefix(s.Names[0], "/")
		}
		ct.Mounts = mountsOf(s.Mounts)
		ct.Number, _ = strconv.Atoi(s.Labels[api.ContainerNumberLabel])
		if s.Health != nil && s.Health.Status != container.NoHealthcheck {
			ct.Health = strings.ToLower(string(s.Health.Status))
		} else {
			ct.Health = healthFromStatus(s.Status)
		}
		podmanHealth := p.Engine.Kind == Podman && ct.State == "running" && ct.Health == ""
		podmanMounts := p.Engine.Kind == Podman && len(ct.Mounts) == 0
		if needsInspect(ct) || podmanHealth || podmanMounts {
			in, err := c.ContainerInspect(ctx, s.ID, client.ContainerInspectOptions{})
			if err == nil {
				ct.RestartCount = in.Container.RestartCount
				if len(ct.Mounts) == 0 {
					ct.Mounts = mountsOf(in.Container.Mounts)
				}
				if st := in.Container.State; st != nil {
					ct.ExitCode = st.ExitCode
					if podmanHealth && st.Health != nil && st.Health.Status != "" && st.Health.Status != container.NoHealthcheck {
						ct.Health = strings.ToLower(string(st.Health.Status))
					}
				}
			} else if !cerrdefs.IsNotFound(err) {
				return nil, &Error{Op: "ps", Class: ClassOf(err), Err: err}
			}
		}
		out = append(out, ct)
	}
	slices.SortFunc(out, func(a, b Container) int {
		if c := strings.Compare(a.Service, b.Service); c != 0 {
			return c
		}
		return a.Number - b.Number
	})
	return out, nil
}

func mountsOf(points []container.MountPoint) []Mount {
	var out []Mount
	for _, m := range points {
		switch m.Type {
		case mount.TypeBind:
			out = append(out, Mount{Bind: m.Source, Target: m.Destination, ReadOnly: !m.RW})
		case mount.TypeVolume:
			out = append(out, Mount{Volume: m.Name, Target: m.Destination, ReadOnly: !m.RW})
		}
	}
	return out
}

func needsInspect(c Container) bool {
	switch c.State {
	case "running":
		return c.Health != "" && c.Health != "healthy"
	case "created", "paused", "removing":
		return false
	}
	return true
}

func healthFromStatus(status string) string {
	s := strings.ToLower(status)
	switch {
	case strings.Contains(s, "(healthy)"):
		return "healthy"
	case strings.Contains(s, "(unhealthy)"):
		return "unhealthy"
	case strings.Contains(s, "(health: starting)"), strings.Contains(s, "(starting)"):
		return "starting"
	}
	return ""
}

func (e *Engine) Volumes(ctx context.Context, project string) ([]Volume, error) {
	c, err := e.api()
	if err != nil {
		return nil, err
	}
	items, err := projectVolumes(ctx, c, project)
	if err != nil {
		return nil, &Error{Op: "volumes", Class: ClassOf(err), Err: err}
	}
	out := make([]Volume, 0, len(items))
	for _, v := range items {
		labels := v.Labels
		if labels == nil {
			labels = map[string]string{}
		}
		out = append(out, Volume{Name: v.Name, Project: labels[api.ProjectLabel], Labels: labels, Mountpoint: v.Mountpoint, Device: v.Options["device"], Bind: BoundFolder(v.Driver, v.Options), CreatedAt: v.CreatedAt})
	}
	slices.SortFunc(out, func(a, b Volume) int { return strings.Compare(a.Name, b.Name) })
	return out, nil
}

func BoundFolder(driver string, opts map[string]string) string {
	if driver != "" && driver != "local" || opts["type"] != "none" || !filepath.IsAbs(opts["device"]) {
		return ""
	}
	for o := range strings.SplitSeq(opts["o"], ",") {
		if o = strings.TrimSpace(o); o == "bind" || o == "rbind" {
			return filepath.Clean(opts["device"])
		}
	}
	return ""
}

func (e *Engine) Networks(ctx context.Context, project string) ([]string, error) {
	c, err := e.api()
	if err != nil {
		return nil, err
	}
	res, err := c.NetworkList(ctx, client.NetworkListOptions{Filters: projectFilter(project)})
	if err != nil {
		return nil, &Error{Op: "networks", Class: ClassOf(err), Err: err}
	}
	out := make([]string, 0, len(res.Items))
	for _, n := range res.Items {
		out = append(out, n.Name)
	}
	slices.Sort(out)
	return out, nil
}

func projectVolumes(ctx context.Context, c client.APIClient, project string) ([]volume.Volume, error) {
	if project == "" {
		res, err := c.VolumeList(ctx, client.VolumeListOptions{})
		return res.Items, err
	}
	res, err := c.VolumeList(ctx, client.VolumeListOptions{Filters: projectFilter(project)})
	if err != nil {
		return nil, err
	}
	named, err := c.VolumeList(ctx, client.VolumeListOptions{Filters: make(client.Filters).Add("name", project+"_")})
	if err != nil {
		return nil, err
	}
	items := res.Items
	for _, v := range named.Items {
		if v.Labels[api.ProjectLabel] == "" && strings.HasPrefix(v.Name, project+"_") {
			items = append(items, v)
		}
	}
	return items, nil
}

type PortOwner struct {
	Number  int
	Proto   string
	Project string
}

func (e *Engine) PublishedHostPorts(ctx context.Context) ([]PortOwner, error) {
	c, err := e.api()
	if err != nil {
		return nil, err
	}
	res, err := c.ContainerList(ctx, client.ContainerListOptions{})
	if err != nil {
		return nil, &Error{Op: "ports", Class: ClassOf(err), Err: err}
	}
	seen := map[PortOwner]bool{}
	out := make([]PortOwner, 0, len(res.Items))
	for _, s := range res.Items {
		project := s.Labels[api.ProjectLabel]
		for _, p := range s.Ports {
			if p.PublicPort == 0 {
				continue
			}
			proto := strings.ToLower(p.Type)
			if proto != "tcp" && proto != "udp" {
				continue
			}
			po := PortOwner{Number: int(p.PublicPort), Proto: proto, Project: project}
			if seen[po] {
				continue
			}
			seen[po] = true
			out = append(out, po)
		}
	}
	slices.SortFunc(out, func(a, b PortOwner) int {
		if a.Number != b.Number {
			return a.Number - b.Number
		}
		if c := strings.Compare(a.Proto, b.Proto); c != 0 {
			return c
		}
		return strings.Compare(a.Project, b.Project)
	})
	return out, nil
}

func (e *Engine) Projects(ctx context.Context) ([]ProjectInfo, error) {
	c, err := e.api()
	if err != nil {
		return nil, err
	}
	dial := c.Dialer()
	hc := &http.Client{Transport: &http.Transport{
		DialContext: func(ctx context.Context, _, _ string) (net.Conn, error) { return dial(ctx) },
	}}
	var list []listedContainer
	if err := libpod(ctx, hc, http.MethodGet, "/containers/json?all=1", &list); err != nil {
		return nil, &Error{Op: "projects", Class: ClassOf(err), Err: err}
	}
	return groupProjects(list), nil
}

type listedContainer struct {
	State  string            `json:"State"`
	Labels map[string]string `json:"Labels"`
}

func groupProjects(list []listedContainer) []ProjectInfo {
	states := map[string]map[string]int{}
	info := map[string]*ProjectInfo{}
	for _, ct := range list {
		name := ct.Labels[api.ProjectLabel]
		if name == "" {
			continue
		}
		if states[name] == nil {
			states[name] = map[string]int{}
			info[name] = &ProjectInfo{Name: name}
		}
		states[name][ct.State]++
		p := info[name]
		if f := ct.Labels[api.ConfigFilesLabel]; f != "" && p.ConfigFiles == "" {
			p.ConfigFiles = f
		}
		if d := ct.Labels[api.WorkingDirLabel]; d != "" && !slices.Contains(p.WorkingDirs, d) {
			p.WorkingDirs = append(p.WorkingDirs, d)
		}
		if svc := ct.Labels[api.ServiceLabel]; svc != "" && ct.Labels[api.OneoffLabel] != "True" && !slices.Contains(p.Services, svc) {
			p.Services = append(p.Services, svc)
		}
	}
	out := make([]ProjectInfo, 0, len(states))
	for name, counts := range states {
		parts := make([]string, 0, len(counts))
		for state, n := range counts {
			parts = append(parts, state+"("+strconv.Itoa(n)+")")
		}
		slices.Sort(parts)
		p := info[name]
		p.Status = strings.Join(parts, ", ")
		slices.Sort(p.Services)
		slices.Sort(p.WorkingDirs)
		out = append(out, *p)
	}
	slices.SortFunc(out, func(a, b ProjectInfo) int { return strings.Compare(a.Name, b.Name) })
	return out
}

func (e *Engine) LocalImage(ctx context.Context, ref string) (string, bool, error) {
	c, err := e.api()
	if err != nil {
		return "", false, err
	}
	res, err := c.ImageInspect(ctx, ref)
	if err != nil {
		if cerrdefs.IsNotFound(err) {
			return "", false, nil
		}
		return "", false, &Error{Op: "image", Class: ClassOf(err), Err: err}
	}
	return res.ID, true, nil
}

func Stores(dir string, e *Engine, prefer Kind) Roots {
	if e == nil {
		r := plannedRoots(prefer)
		if r.Data == "" {
			return Roots{Data: dir, Images: dir}
		}
		return r
	}
	if e.DataRoot == "" || !exists(e.DataRoot) {
		return Roots{Data: dir, Images: dir}
	}
	r := Roots{Data: e.DataRoot, Images: e.ImageRoot}
	if r.Images == "" || !exists(r.Images) {
		r.Images = r.Data
	}
	return r
}

func (e *Engine) LocalDiffIDs(ctx context.Context) (map[string]bool, error) {
	c, err := e.api()
	if err != nil {
		return nil, err
	}
	list, err := c.ImageList(ctx, client.ImageListOptions{})
	if err != nil {
		return nil, &Error{Op: "images", Class: ClassOf(err), Err: err}
	}
	out := map[string]bool{}
	for _, img := range list.Items {
		res, err := c.ImageInspect(ctx, img.ID)
		if err != nil {
			if cerrdefs.IsNotFound(err) {
				continue
			}
			return nil, &Error{Op: "image", Class: ClassOf(err), Err: err}
		}
		for _, l := range res.RootFS.Layers {
			out[l] = true
		}
	}
	return out, nil
}

func (e *Engine) PullNeed(ctx context.Context, refs []string, sizes map[string]uint64) uint64 {
	var need uint64
	for _, ref := range refs {
		if _, found, err := e.LocalImage(ctx, ref); err == nil && found {
			continue
		}
		if sizes[ref] > 0 {
			need += 2 * sizes[ref]
			continue
		}
		need += ImageGuess
	}
	return need
}

const ImageGuess = 1 << 30

func (e *Engine) UniqueSize(ctx context.Context, refs []string) (uint64, error) {
	c, err := e.api()
	if err != nil {
		return 0, err
	}
	ids := map[string]bool{}
	for _, ref := range refs {
		id, found, err := e.LocalImage(ctx, ref)
		if err != nil {
			return 0, err
		}
		if found {
			ids[id] = true
		}
	}
	if len(ids) == 0 {
		return 0, nil
	}
	list, err := c.ImageList(ctx, client.ImageListOptions{SharedSize: true})
	if err != nil {
		return 0, &Error{Op: "images", Class: ClassOf(err), Err: err}
	}
	var n uint64
	for _, img := range list.Items {
		if ids[img.ID] && img.SharedSize >= 0 && img.Size > img.SharedSize {
			n += uint64(img.Size - img.SharedSize)
		}
	}
	return n, nil
}

func (e *Engine) ImageSize(ctx context.Context, ref string) (uint64, bool, error) {
	c, err := e.api()
	if err != nil {
		return 0, false, err
	}
	res, err := c.ImageInspect(ctx, ref)
	if err != nil {
		if cerrdefs.IsNotFound(err) {
			return 0, false, nil
		}
		return 0, false, &Error{Op: "image", Class: ClassOf(err), Err: err}
	}
	return uint64(max(res.Size, 0)), true, nil
}

func (e *Engine) RepoDigest(ctx context.Context, image, ref string) (string, error) {
	named, err := reference.ParseNormalizedNamed(ref)
	if err != nil {
		return "", nil
	}
	c, err := e.api()
	if err != nil {
		return "", err
	}
	res, err := c.ImageInspect(ctx, image)
	if err != nil {
		if cerrdefs.IsNotFound(err) {
			return "", nil
		}
		return "", &Error{Op: "image", Class: ClassOf(err), Err: err}
	}
	for _, d := range res.RepoDigests {
		dn, err := reference.ParseNormalizedNamed(d)
		if err != nil || dn.Name() != named.Name() {
			continue
		}
		digested, ok := dn.(reference.Digested)
		if !ok {
			continue
		}
		if tagged, ok := named.(reference.NamedTagged); ok {
			if full, err := reference.WithDigest(tagged, digested.Digest()); err == nil {
				return reference.FamiliarString(full), nil
			}
		}
		return reference.FamiliarString(dn), nil
	}
	return "", nil
}

func (e *Engine) RemoveImages(ctx context.Context, refs []string) error {
	c, err := e.api()
	if err != nil {
		return err
	}
	var errs []error
	var failed []string
	for _, ref := range refs {
		_, err := c.ImageRemove(ctx, ref, client.ImageRemoveOptions{})
		if err == nil || cerrdefs.IsNotFound(err) {
			continue
		}
		if ctx.Err() != nil {
			return ctx.Err()
		}
		errs = append(errs, err)
		failed = append(failed, ref)
	}
	if err := errors.Join(errs...); err != nil {
		return &Error{Op: "remove images", Class: ClassOf(err), Images: failed, Err: err}
	}
	return nil
}

func (e *Engine) VolumeContainers(ctx context.Context, volume string) ([]Container, error) {
	c, err := e.api()
	if err != nil {
		return nil, err
	}
	res, err := c.ContainerList(ctx, client.ContainerListOptions{All: true, Filters: make(client.Filters).Add("volume", volume)})
	if err != nil {
		return nil, &Error{Op: "ps", Class: ClassOf(err), Err: err}
	}
	out := make([]Container, 0, len(res.Items))
	for _, s := range res.Items {
		ct := Container{ID: s.ID, Image: s.Image, Labels: s.Labels, State: strings.ToLower(string(s.State))}
		if len(s.Names) > 0 {
			ct.Name = strings.TrimPrefix(s.Names[0], "/")
		}
		out = append(out, ct)
	}
	return out, nil
}
