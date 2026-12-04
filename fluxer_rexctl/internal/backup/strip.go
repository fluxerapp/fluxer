// SPDX-License-Identifier: AGPL-3.0-or-later

package backup

import (
	"archive/tar"
	"crypto/sha256"
	"encoding/hex"
	"fmt"
	"hash"
	"io"
	"slices"
	"strings"
)

type VolumeEntry func(short string, hdr *tar.Header, r io.Reader) error

type checkedReader struct {
	r io.Reader
	h hash.Hash
	n int64
}

func (c *checkedReader) Read(p []byte) (int, error) {
	n, err := c.r.Read(p)
	c.h.Write(p[:n])
	c.n += int64(n)
	return n, err
}

func Strip(src, dst string, drop []string, onVolume VolumeEntry) (*Manifest, error) {
	m, err := ReadManifest(src)
	if err != nil {
		return m, err
	}
	want := map[string]Entry{}
	for _, e := range m.Entries {
		want[e.Path] = e
	}
	w, err := createArchive(dst)
	if err != nil {
		return nil, err
	}
	seen := 0
	check := func(got Entry) error {
		seen++
		if want[got.Path] != got {
			return fmt.Errorf("%w: %s doesn't match its checksum", ErrDamaged, got.Path)
		}
		return nil
	}
	done := false
	defer func() {
		if !done {
			w.abort()
		}
	}()
	err = walkArchive(src, func(hdr *tar.Header, r io.Reader) error {
		if hdr.Name == manifestName || hdr.Name == sumsName {
			return nil
		}
		short, inner, isVolume := volumeOf(hdr.Name)
		if !isVolume || !slices.Contains(drop, short) {
			out := *hdr
			if err := w.add(&out, r); err != nil || hdr.Typeflag != tar.TypeReg {
				return err
			}
			return check(w.entries[len(w.entries)-1])
		}
		out, err := volumeHeader(hdr, inner)
		if err != nil {
			return err
		}
		if hdr.Typeflag != tar.TypeReg {
			return onVolume(short, out, r)
		}
		c := &checkedReader{r: r, h: sha256.New()}
		if err := onVolume(short, out, c); err != nil {
			return err
		}
		if _, err := io.Copy(io.Discard, c); err != nil {
			return fmt.Errorf("%w: %v", ErrDamaged, err)
		}
		return check(Entry{Path: hdr.Name, Size: c.n, SHA256: hex.EncodeToString(c.h.Sum(nil))})
	})
	if err != nil {
		return nil, err
	}
	if seen != len(want) {
		return nil, fmt.Errorf("%w: the manifest lists %d files and the archive has %d", ErrDamaged, len(want), seen)
	}
	out := *m
	out.Volumes = slices.DeleteFunc(slices.Clone(m.Volumes), func(v string) bool { return slices.Contains(drop, v) })
	if out.Uploads != nil && slices.Contains(drop, out.Uploads.VolumeShort()) {
		out.Uploads = nil
	}
	if err := w.finish(&out); err != nil {
		return nil, err
	}
	done = true
	return &out, nil
}

func volumeHeader(hdr *tar.Header, inner string) (*tar.Header, error) {
	out := *hdr
	out.Name = "./" + inner
	if inner == "." {
		out.Name = "./"
	}
	if hdr.Typeflag == tar.TypeDir && !strings.HasSuffix(out.Name, "/") {
		out.Name += "/"
	}
	if hdr.Typeflag == tar.TypeLink {
		_, target, ok := volumeOf(hdr.Linkname)
		if !ok {
			return nil, fmt.Errorf("%w: unsafe link %q", ErrDamaged, hdr.Linkname)
		}
		out.Linkname = "./" + target
	}
	out.PAXRecords = nil
	out.Format = tar.FormatPAX
	return &out, nil
}
