// SPDX-License-Identifier: AGPL-3.0-or-later

package migrate

import (
	"context"
	"encoding/json"
	"fmt"
	"io"
	"regexp"
	"strconv"
	"strings"
	"time"
)

const (
	seaweedFSProbe        = `ls -1 /data; echo ---; wget -q -T 2 -O - http://127.0.0.1:9333/cluster/status; echo; echo ---; wget -q -T 2 -O - http://127.0.0.1:9333/dir/status`
	seaweedFSReadyTimeout = 3 * time.Minute
	seaweedFSReadyPoll    = time.Second
)

var unreadableObject = regexp.MustCompile(`The object store didn't (return|list) ([^/\s]+)(?:/(.+?))? after (\d+) tr(?:y|ies)\. It failed with (\S+)`)

type SeaweedFSError struct {
	Msg    string
	Volume bool
	Err    error
}

func (e *SeaweedFSError) Error() string { return e.Msg }
func (e *SeaweedFSError) Unwrap() error { return e.Err }

func seaweedFSFailure(err error) error {
	m := unreadableObject.FindStringSubmatch(err.Error())
	if m == nil {
		return err
	}
	verb, bucket, key, tries, code := m[1], m[2], m[3], m[4], m[5]
	what := fmt.Sprintf("SeaweedFS couldn't return the file %s in the %s bucket.", key, bucket)
	if verb == "list" || key == "" {
		what = fmt.Sprintf("SeaweedFS couldn't list the files in the %s bucket.", bucket)
	}
	answer := fmt.Sprintf(" It failed with %s.", code)
	if n, _ := strconv.Atoi(tries); n > 1 {
		answer = fmt.Sprintf(" It failed with %s on all %d tries.", code, n)
	}
	return &SeaweedFSError{Msg: what + answer, Volume: true, Err: err}
}

type seaweedFSState struct {
	answered bool
	leader   bool
	servers  int
	volumes  int
	onDisk   int
}

func parseSeaweedFSProbe(out string) seaweedFSState {
	var st seaweedFSState
	parts := strings.SplitN(out, "---\n", 3)
	if len(parts) < 3 {
		return st
	}
	for _, name := range strings.Split(parts[0], "\n") {
		if strings.HasSuffix(strings.TrimSpace(name), ".dat") {
			st.onDisk++
		}
	}
	var cluster struct {
		IsLeader bool   `json:"IsLeader"`
		Leader   string `json:"Leader"`
	}
	if json.Unmarshal([]byte(strings.TrimSpace(parts[1])), &cluster) == nil {
		st.answered = true
		st.leader = cluster.IsLeader || cluster.Leader != ""
	}
	var dir struct {
		Topology struct {
			DataCenters []struct {
				Racks []struct {
					DataNodes []struct {
						Volumes int `json:"Volumes"`
					} `json:"DataNodes"`
				} `json:"Racks"`
			} `json:"DataCenters"`
		} `json:"Topology"`
	}
	if json.Unmarshal([]byte(strings.TrimSpace(parts[2])), &dir) == nil {
		for _, dc := range dir.Topology.DataCenters {
			for _, rack := range dc.Racks {
				for _, node := range rack.DataNodes {
					st.servers++
					st.volumes += node.Volumes
				}
			}
		}
	}
	return st
}

func (s seaweedFSState) waiting() string {
	switch {
	case !s.answered:
		return "its master wasn't up yet"
	case !s.leader:
		return "its master had no leader"
	case s.servers == 0:
		return "no volume server had registered with its master"
	case s.volumes < s.onDisk:
		return fmt.Sprintf("its master knew %d of the %d volumes in its data folder", s.volumes, s.onDisk)
	}
	return ""
}

type serviceExec func(ctx context.Context, service string, command ...string) (string, error)

func AwaitSeaweedFS(ctx context.Context, exec serviceExec, log io.Writer) error {
	deadline := time.Now().Add(seaweedFSReadyTimeout)
	told := false
	for {
		out, _ := exec(ctx, seaweedFSService, "sh", "-c", seaweedFSProbe)
		why := parseSeaweedFSProbe(out).waiting()
		if why == "" {
			return nil
		}
		if err := ctx.Err(); err != nil {
			return err
		}
		if time.Now().After(deadline) {
			return &SeaweedFSError{Msg: fmt.Sprintf("SeaweedFS still wasn't ready after %d minutes, as %s.", int(seaweedFSReadyTimeout/time.Minute), why)}
		}
		if !told && log != nil {
			fmt.Fprintf(log, "Waiting for SeaweedFS, as %s.\n", why)
			told = true
		}
		select {
		case <-ctx.Done():
			return ctx.Err()
		case <-time.After(seaweedFSReadyPoll):
		}
	}
}
