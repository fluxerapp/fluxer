// SPDX-License-Identifier: AGPL-3.0-or-later

package migrate

import (
	"context"
	"errors"
	"fmt"
	"io"
	"slices"
	"strings"
)

func RestoreWriters() []string {
	out := slices.Clone(kvWriters)
	for _, w := range storageWriters {
		if !slices.Contains(out, w) {
			out = append(out, w)
		}
	}
	return out
}

func CopyKV(ctx context.Context, imp Importer, from string, log io.Writer) (string, error) {
	rep, err := copyKV(ctx, imp, Job{Args: []string{importKV, "--from-url", from, "--replace"}, Stderr: log})
	if err != nil {
		return "", err
	}
	if _, err := copyKV(ctx, imp, Job{Args: []string{importKV, "--from-url", from, "--verify-only"}, Stderr: log}); err != nil {
		return "", err
	}
	return rep.note(), nil
}

func CopyStorage(ctx context.Context, imp Importer, dir, root string, from, to map[string]string, log io.Writer) (string, error) {
	args := []string{importStorage, "--root", root}
	if folderArg(from) != folderArg(to) {
		args = append(args, "--folders", folderArg(to))
	}
	rep, err := copyStorage(ctx, imp, args, log)
	list, lerr := writeMissingList(dir, rep)
	if err != nil {
		return "", errors.Join(err, lerr)
	}
	if lerr != nil {
		return "", fmt.Errorf("writing the list of files missing in SeaweedFS: %w", lerr)
	}
	return rep.note(list), nil
}

func BucketEnv(values map[string]string) map[string]string {
	out := map[string]string{}
	for _, b := range bucketVars {
		out[b[0]] = b[1]
		if v := strings.TrimSpace(values[b[0]]); v != "" {
			out[b[0]] = v
		}
	}
	return out
}
