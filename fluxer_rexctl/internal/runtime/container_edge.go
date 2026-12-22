// SPDX-License-Identifier: AGPL-3.0-or-later

package runtime

import (
	"bytes"
	"context"
	"errors"
	"io"
	"strconv"
	"strings"
)

const EdgeCaddyDir = "caddy"

var EdgeKept = []string{"pki", "certificates", "acme"}

var errNotContainer = errors.New("runtime: this instance doesn't run in one container")

func edgeRT(r Runtime) (*containerRT, error) {
	c, ok := r.(*containerRT)
	if !ok {
		return nil, errNotContainer
	}
	return c, nil
}

func ReadEdgeFile(ctx context.Context, r Runtime, rel string) ([]byte, error) {
	c, err := edgeRT(r)
	if err != nil {
		return nil, err
	}
	e, err := c.engine(ctx)
	if err != nil {
		return nil, err
	}
	var out bytes.Buffer
	path := dataFrom + "/edge/" + strings.TrimPrefix(rel, "/")
	script := `if [ -f '` + path + `' ]; then cat '` + path + `'; fi`
	folder := DataFolder(c.inst)
	if err := e.RunOnce(ctx, c.dataHelper(folder, folder, script), nil, &out, nil); err != nil {
		return nil, err
	}
	return out.Bytes(), nil
}

func PutEdgeData(ctx context.Context, r Runtime, content io.Reader) error {
	c, err := edgeRT(r)
	if err != nil {
		return err
	}
	e, err := c.engine(ctx)
	if err != nil {
		return err
	}
	id := strconv.Itoa(ContainerUID)
	edge := dataFrom + "/edge"
	caddy := edge + "/" + EdgeCaddyDir
	var remove []string
	for _, k := range EdgeKept {
		remove = append(remove, caddy+"/"+k)
	}
	script := "set -e; rm -rf " + strings.Join(remove, " ") + "; mkdir -p " + caddy + "; " +
		"tar -C " + edge + " --no-same-owner -xf -; chown -R " + id + ":" + id + " " + edge + "; chmod 0700 " + edge + " " + caddy
	folder := DataFolder(c.inst)
	var stderr bytes.Buffer
	if err := e.RunOnce(ctx, c.dataHelper(folder, folder, script), content, nil, &stderr); err != nil {
		if msg := strings.TrimSpace(stderr.String()); msg != "" {
			return errors.Join(err, errors.New(msg))
		}
		return err
	}
	return nil
}
