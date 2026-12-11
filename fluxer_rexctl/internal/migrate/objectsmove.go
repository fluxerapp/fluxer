// SPDX-License-Identifier: AGPL-3.0-or-later

package migrate

import (
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"maps"
	"slices"
	"strconv"
	"strings"
	"time"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/engine"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/settings"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

const (
	ToS3    = "s3"
	ToFiles = "files"

	importToS3    = "storage-to-s3"
	importEmptyS3 = "storage-empty-s3"
	usageExit     = 2
)

var (
	ErrObjectsRelease = errors.New("migrate: this Fluxer release can't move uploads between plain files and S3")
	ErrNoObjectsMove  = errors.New("migrate: rexctl migrate didn't move the uploads on this instance")
	errObjectsUnknown = errors.New("migrate: unknown target for the uploads")
)

var S3Keys = []string{
	settings.StorageEndpoint, settings.StoragePublic, settings.StorageRegion,
	settings.StoragePath, settings.StorageAccess, settings.StorageSecret,
}

type ObjectsMove struct {
	At          time.Time         `json:"at"`
	To          string            `json:"to"`
	Previous    map[string]string `json:"previous,omitempty"`
	Moved       map[string]string `json:"moved,omitempty"`
	CleanedUpAt *time.Time        `json:"cleaned_up_at,omitempty"`
}

func (m *ObjectsMove) Pending() bool { return m != nil && m.CleanedUpAt == nil }

type ObjectsHost interface {
	Settings() map[string]string
	Env(settings map[string]string) (map[string]string, error)
	ObjectsRoot() string
	CheckTarget(ctx context.Context, changes map[string]string) error
	Backup(ctx context.Context) (string, error)
	Stop(ctx context.Context, services []string) error
	Apply(ctx context.Context, changes map[string]string) error
	Start(ctx context.Context) error
	Run(ctx context.Context, settings map[string]string, j Job) error
}

type ObjectsRun struct {
	Host    ObjectsHost
	To      string
	Changes map[string]string
	Journal func(*ObjectsMove) error
	Log     io.Writer
	OnPhase func(Phase)
	Now     func() time.Time
	Notes   []string
	Backup  string
	Planned ObjectsTotals
}

type ObjectsTotals struct {
	Objects int
	Bytes   int64
}

type objectsReport struct {
	Verified bool `json:"verified"`
	Buckets  []struct {
		Bucket     string   `json:"bucket"`
		Target     string   `json:"target"`
		Folder     string   `json:"folder"`
		Objects    int      `json:"objects"`
		Bytes      int64    `json:"bytes"`
		Copied     int      `json:"copied"`
		Sampled    int      `json:"sampled"`
		Mismatches []string `json:"mismatches"`
	} `json:"buckets"`
	Skipped     []json.RawMessage `json:"skipped"`
	Attachments []string          `json:"attachments"`
}

func (r objectsReport) totals() ObjectsTotals {
	var t ObjectsTotals
	for _, b := range r.Buckets {
		t.Objects += b.Objects
		t.Bytes += b.Bytes
	}
	return t
}

func (r objectsReport) missing() int {
	n := 0
	for _, raw := range r.Skipped {
		var s struct {
			Reason string `json:"reason"`
		}
		if json.Unmarshal(raw, &s) == nil && s.Reason == missingAtSource {
			n++
		}
	}
	return n
}

func (r objectsReport) copied() int {
	n := 0
	for _, b := range r.Buckets {
		n += b.Copied
	}
	return n
}

func (r objectsReport) problems() string {
	var out []string
	for _, b := range r.Buckets {
		for _, m := range b.Mismatches {
			out = append(out, b.Bucket+": "+m)
		}
	}
	if len(out) > 5 {
		out = append(out[:5], fmt.Sprintf("and %d more", len(out)-5))
	}
	return strings.Join(out, ", ")
}

func (o *ObjectsRun) phase(p Phase) {
	if o.OnPhase != nil {
		o.OnPhase(p)
	}
}

func (o *ObjectsRun) now() time.Time {
	if o.Now != nil {
		return o.Now().UTC()
	}
	return time.Now().UTC()
}

func (o *ObjectsRun) note(format string, args ...any) {
	o.Notes = append(o.Notes, fmt.Sprintf(format, args...))
}

func mergedSettings(current, changes map[string]string) map[string]string {
	out := maps.Clone(current)
	if out == nil {
		out = map[string]string{}
	}
	for k, v := range changes {
		if v == "" {
			delete(out, k)
		} else {
			out[k] = v
		}
	}
	return out
}

func FilesChanges(current map[string]string) map[string]string {
	out := map[string]string{settings.StorageBackend: settings.StorageFilesystem}
	for _, k := range S3Keys {
		if strings.TrimSpace(current[k]) != "" {
			out[k] = ""
		}
	}
	return out
}

func folderArg(env map[string]string) string {
	parts := make([]string, 0, len(bucketVars))
	for _, b := range bucketVars {
		v := strings.TrimSpace(env[b[0]])
		if v == "" {
			v = b[1]
		}
		parts = append(parts, strings.ToLower(strings.TrimPrefix(b[0], "FLUXER_S3_BUCKET_"))+"="+v)
	}
	return strings.Join(parts, ",")
}

func folderArgs(h ObjectsHost, settings map[string]string) ([]string, error) {
	env, err := h.Env(settings)
	if err != nil {
		return nil, err
	}
	return []string{"--folders", folderArg(env)}, nil
}

func copyJob(h ObjectsHost, to string, current, target map[string]string, extra ...string) (map[string]string, []string, error) {
	root := []string{"--root", h.ObjectsRoot()}
	switch to {
	case ToS3:
		folders, err := folderArgs(h, current)
		if err != nil {
			return nil, nil, err
		}
		return target, append(append(append([]string{importToS3}, root...), folders...), extra...), nil
	case ToFiles:
		folders, err := folderArgs(h, target)
		if err != nil {
			return nil, nil, err
		}
		return current, append(append(append([]string{importStorage}, root...), folders...), extra...), nil
	}
	return nil, nil, errObjectsUnknown
}

func runObjects(ctx context.Context, h ObjectsHost, settings map[string]string, args []string, log io.Writer) (objectsReport, error) {
	var rep objectsReport
	err := runJSON(ctx, hostImporter{h, settings}, Job{Args: args, Stderr: log}, &rep)
	var ee *engine.ExitError
	if err == nil || !errors.As(err, &ee) {
		return rep, err
	}
	if ee.Code == usageExit {
		return rep, ErrObjectsRelease
	}
	if ee.Code != 1 {
		return rep, fmt.Errorf("the copy stopped with exit status %d", ee.Code)
	}
	lines := strings.Split(strings.TrimSpace(ee.Stderr), "\n")
	if last := strings.TrimSpace(lines[len(lines)-1]); last != "" {
		return rep, errors.New(last)
	}
	return rep, err
}

type hostImporter struct {
	h        ObjectsHost
	settings map[string]string
}

func (i hostImporter) Run(ctx context.Context, j Job) error { return i.h.Run(ctx, i.settings, j) }

func (j Job) Command(node, script string) []string { return j.argv(node, script) }

const removeScript = `require('node:fs').rmSync(process.argv[1],{recursive:true,force:true});console.log('{}')`

func removeObjects(ctx context.Context, h ObjectsHost, log io.Writer) error {
	var out struct{}
	return runJSON(ctx, hostImporter{h, nil}, Job{Script: removeScript, Args: []string{h.ObjectsRoot()}, Stderr: log}, &out)
}

func emptyS3(ctx context.Context, h ObjectsHost, settings map[string]string, log io.Writer) error {
	var out struct{}
	return runJSON(ctx, hostImporter{h, settings}, Job{Args: []string{importEmptyS3}, Stderr: log}, &out)
}

func emptyTarget(ctx context.Context, h ObjectsHost, to string, target map[string]string, log io.Writer) error {
	if to == ToS3 {
		return emptyS3(ctx, h, target, log)
	}
	return removeObjects(ctx, h, log)
}

func checkAttachments(ctx context.Context, h ObjectsHost, keys []string, log io.Writer) (attachmentReport, error) {
	var rep attachmentReport
	if len(keys) == 0 {
		return rep, nil
	}
	list, err := json.Marshal(keys)
	if err != nil {
		return rep, err
	}
	j := Job{Script: attachmentScript, Args: []string{strconv.Itoa(len(keys)), string(list)}, Stderr: log}
	if err := runJSON(ctx, hostImporter{h, nil}, j, &rep); err != nil {
		return rep, fmt.Errorf("checking attachments through media-proxy: %w", err)
	}
	if len(rep.Missing) > 0 {
		return rep, fmt.Errorf("media-proxy can't find %d of %d attachments, such as %s", len(rep.Missing), rep.Checked, rep.Missing[0])
	}
	if rep.Refused > 0 {
		return rep, fmt.Errorf("media-proxy refused %d of %d attachments", rep.Refused, rep.Checked)
	}
	return rep, nil
}

func (o *ObjectsRun) attachmentNote(rep attachmentReport) {
	if rep.Checked == 0 {
		o.note("There are no attachments yet for rexctl to check through media-proxy.")
		return
	}
	env, err := o.Host.Env(o.Host.Settings())
	if err == nil && rep.Signed && strings.EqualFold(strings.TrimSpace(env[settings.SignatureModeVar]), "enforce") {
		o.note("media-proxy served all %d attachments rexctl checked. The checks used signed links, as signed attachments are enforced.", rep.Checked)
		return
	}
	o.note("media-proxy served all %d attachments rexctl checked.", rep.Checked)
}

func (o *ObjectsRun) Preflight(ctx context.Context) error {
	h := o.Host
	o.phase(PhasePreflight)
	if o.To != ToS3 && o.To != ToFiles {
		return errObjectsUnknown
	}
	if err := h.CheckTarget(ctx, o.Changes); err != nil {
		return err
	}
	current := h.Settings()
	target := mergedSettings(current, o.Changes)
	env, args, err := copyJob(h, o.To, current, target, "--check")
	if err != nil {
		return err
	}
	rep, err := runObjects(ctx, h, env, args, nil)
	if err != nil {
		return err
	}
	o.Planned = rep.totals()
	return nil
}

func (o *ObjectsRun) Execute(ctx context.Context) error {
	h := o.Host
	if err := o.Preflight(ctx); err != nil {
		return &Failure{Phase: PhasePreflight, Option: OptStorage, Err: err}
	}
	o.phase(PhaseBackup)
	path, err := h.Backup(ctx)
	if err != nil {
		return &Failure{Phase: PhaseBackup, Err: err}
	}
	o.Backup = path
	current := h.Settings()
	target := mergedSettings(current, o.Changes)
	previous := previous(current, o.Changes)
	r := objectsRollback{o: o, current: current, target: target, previous: previous}

	o.phase(PhaseStop)
	if err := h.Stop(ctx, storageWriters); err != nil {
		return r.fail(ctx, &Failure{Phase: PhaseStop, Err: err})
	}
	o.phase(PhaseMigrate)
	env, args, err := copyJob(h, o.To, current, target)
	if err != nil {
		return r.fail(ctx, &Failure{Phase: PhaseMigrate, Err: err})
	}
	r.copying = true
	rep, err := runObjects(ctx, h, env, args, o.Log)
	if err != nil {
		return r.fail(ctx, &Failure{Phase: PhaseMigrate, Err: err})
	}
	o.phase(PhaseVerify)
	if !rep.Verified {
		return r.fail(ctx, &Failure{Phase: PhaseVerify, Err: fmt.Errorf("the copy doesn't match the files it came from: %s", rep.problems())})
	}
	o.phase(PhaseSwitch)
	moved := &ObjectsMove{At: o.now(), To: o.To, Previous: previous, Moved: o.Changes}
	if o.Journal != nil {
		if err := o.Journal(moved); err != nil {
			return r.fail(ctx, &Failure{Phase: PhaseSwitch, Err: err})
		}
	}
	r.recorded = true
	if err := h.Apply(ctx, o.Changes); err != nil {
		return r.fail(ctx, &Failure{Phase: PhaseSwitch, Err: err})
	}
	r.switched = true
	o.phase(PhaseStart)
	r.started = true
	if err := h.Start(ctx); err != nil {
		return r.fail(ctx, &Failure{Phase: PhaseStart, Err: err})
	}
	o.phase(PhaseCheck)
	att, err := checkAttachments(ctx, h, rep.Attachments, o.Log)
	if err != nil {
		return r.fail(ctx, &Failure{Phase: PhaseCheck, Err: err})
	}
	t := rep.totals()
	o.note("Copied %d files (%s) with their keys and content types.", t.Objects, ui.Bytes(t.Bytes))
	missing := rep.missing()
	if n := len(rep.Skipped) - missing; n > 0 {
		o.note("Left out %d expired uploads that Fluxer no longer needs.", n)
	}
	if missing > 0 {
		o.note("Left out %d files that the object store listed but couldn't return.", missing)
	}
	o.attachmentNote(att)
	return nil
}

type objectsRollback struct {
	o                                    *ObjectsRun
	current, target, previous            map[string]string
	copying, recorded, switched, started bool
}

func (r objectsRollback) fail(ctx context.Context, f *Failure) error {
	ctx = context.WithoutCancel(ctx)
	o, h := r.o, r.o.Host
	o.phase(PhaseRollback)
	var errs []error
	if r.started {
		if err := h.Stop(ctx, storageWriters); err != nil {
			errs = append(errs, err)
		}
		back := ToFiles
		if r.o.To == ToFiles {
			back = ToS3
		}
		env, args, err := copyJob(h, back, r.target, r.current, "--add-missing")
		if err == nil {
			var rep objectsReport
			if rep, err = runObjects(ctx, h, env, args, o.Log); err == nil && !rep.Verified {
				err = fmt.Errorf("copying new uploads back: %s", rep.problems())
			}
		}
		if err != nil {
			f.Rollback = fmt.Errorf("copying new uploads back failed, and rexctl kept Fluxer on the new storage: %w", err)
			if serr := h.Start(ctx); serr != nil {
				f.Rollback = errors.Join(f.Rollback, serr)
			}
			return f
		}
	}
	if r.switched {
		if err := h.Apply(ctx, r.previous); err != nil {
			errs = append(errs, fmt.Errorf("switching back: %w", err))
		}
	}
	if len(errs) == 0 && r.copying {
		if err := emptyTarget(ctx, h, o.To, r.target, o.Log); err != nil {
			errs = append(errs, fmt.Errorf("removing the partial copy: %w", err))
		}
	}
	if len(errs) == 0 && r.recorded && o.Journal != nil {
		if err := o.Journal(nil); err != nil {
			errs = append(errs, fmt.Errorf("recording the rollback: %w", err))
		}
	}
	o.phase(PhaseStart)
	if err := h.Start(ctx); err != nil {
		errs = append(errs, fmt.Errorf("starting again: %w", err))
	}
	f.Rollback = errors.Join(errs...)
	return f
}

func UndoObjects(ctx context.Context, o *ObjectsRun, m *ObjectsMove) error {
	h := o.Host
	if !m.Pending() {
		return ErrNoObjectsMove
	}
	current := h.Settings()
	back := ToFiles
	if m.To == ToFiles {
		back = ToS3
	}
	source := mergedSettings(current, m.Previous)
	o.phase(PhaseStop)
	if err := h.Stop(ctx, storageWriters); err != nil {
		return err
	}
	o.phase(PhaseMigrate)
	env, args, err := copyJob(h, back, current, source, "--add-missing")
	if err == nil {
		var rep objectsReport
		if rep, err = runObjects(ctx, h, env, args, o.Log); err == nil {
			o.phase(PhaseVerify)
			if !rep.Verified {
				err = fmt.Errorf("the files copied back don't match: %s", rep.problems())
			} else {
				o.note("Copied %d files that came in since the move.", rep.copied())
				err = o.switchBack(ctx, m, current, rep.Attachments)
			}
		}
	}
	if err != nil {
		return errors.Join(err, h.Start(context.WithoutCancel(ctx)))
	}
	return nil
}

func (o *ObjectsRun) switchBack(ctx context.Context, m *ObjectsMove, moved map[string]string, keys []string) error {
	h := o.Host
	o.phase(PhaseSwitch)
	if err := h.Apply(ctx, m.Previous); err != nil {
		return err
	}
	o.phase(PhaseStart)
	att, err := func() (attachmentReport, error) {
		if err := h.Start(ctx); err != nil {
			return attachmentReport{}, err
		}
		o.phase(PhaseCheck)
		return checkAttachments(ctx, h, keys, o.Log)
	}()
	if err != nil {
		ctx = context.WithoutCancel(ctx)
		if aerr := h.Apply(ctx, m.Moved); aerr != nil {
			return errors.Join(err, aerr)
		}
		return err
	}
	o.attachmentNote(att)
	if err := emptyTarget(ctx, h, m.To, moved, o.Log); err != nil {
		o.note("rexctl couldn't remove the copy it made (%v). Remove it yourself once you no longer need it.", err)
	}
	if o.Journal != nil {
		return o.Journal(nil)
	}
	return nil
}

func CleanUpObjects(ctx context.Context, h ObjectsHost, m *ObjectsMove, at time.Time, log io.Writer) error {
	if !m.Pending() {
		return ErrNoObjectsMove
	}
	if m.To == ToS3 {
		if err := removeObjects(ctx, h, log); err != nil {
			return err
		}
	}
	at = at.UTC()
	m.CleanedUpAt = &at
	m.Previous, m.Moved = nil, nil
	return nil
}

func OldBuckets(env map[string]string) []string {
	var out []string
	for _, v := range bucketVars {
		b := strings.TrimSpace(env[v[0]])
		if b == "" {
			b = v[1]
		}
		if !slices.Contains(out, b) {
			out = append(out, b)
		}
	}
	return out
}
