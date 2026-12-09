// SPDX-License-Identifier: AGPL-3.0-or-later

package migrate

import (
	"context"
	"errors"
	"fmt"
	"io"
	"io/fs"
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"time"

	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/instance"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/settings"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/stack"
	"github.com/fluxerapp/fluxer/fluxer_rexctl/internal/ui"
)

const (
	StorageReadOnlyVar = "FLUXER_STORAGE_READ_ONLY"
	geoIPBucket        = "fluxer-geoip"
	attachmentChecks   = 50
	missingAtSource    = "missing-at-source"
	missingListFile    = "storage-missing-in-seaweedfs.txt"
)

var (
	storageWriters = []string{"api", "worker", "media-proxy", "gateway"}
	storageUsers   = []string{"api", "worker", "media-proxy", stack.ObjectsInitService}
	storageOn      = map[string]string{settings.StorageBackend: settings.StorageFilesystem, StorageReadOnlyVar: "true"}
	bucketVars     = [][2]string{
		{"FLUXER_S3_BUCKET_CDN", "fluxer"},
		{"FLUXER_S3_BUCKET_UPLOADS", "fluxer-uploads"},
		{"FLUXER_S3_BUCKET_REPORTS", "fluxer-reports"},
		{"FLUXER_S3_BUCKET_HARVESTS", "fluxer-harvests"},
	}
)

var (
	ErrWritesOpen    = errors.New("migrate: new uploads are stored as files only")
	ErrNotSwitched   = errors.New("migrate: this change wasn't made by rexctl migrate")
	ErrAlreadyOpen   = errors.New("migrate: uploads are already open")
	errNoNewBackup   = errors.New("migrate: no backup since the change")
	errExternalS3    = errors.New("migrate: uploads are in your own object store")
	ErrUndoElsewhere = errors.New("migrate: the move off SeaweedFS was made before the move to the new layout")
	ErrNoSeaweedFS   = errors.New("migrate: SeaweedFS's data is no longer here")
	errSharedBucket  = errors.New("migrate: the uploads bucket shares its name with another bucket")
)

const attachmentScript = `(async()=>{const fs=require('node:fs'),path=require('node:path'),crypto=require('node:crypto');` +
	`const e=process.env,want=Number(process.argv[1]),root=e.FLUXER_STORAGE_ROOT,base=e.FLUXER_INTERNAL_MEDIA_PROXY_ENDPOINT;` +
	`const sk=(e.FLUXER_MEDIA_PROXY_ATTACHMENT_URL_SECRETS_BASE64||'').split(',').map(s=>s.trim()).filter(Boolean)[0],secret=sk?Buffer.from(sk,'base64'):null;` +
	`const sign=k=>{if(!secret)return '';const now=Math.floor(Date.now()/1000),hex=n=>n.toString(16).padStart(8,'0'),ex=hex(now+3600),is=hex(now);` +
	`return '?ex='+ex+'&is='+is+'&hm='+crypto.createHmac('sha256',secret).update('fluxer-attachment-url-v1\n'+ex+'\n'+is+'\n\n'+k).digest('hex')};` +
	`const given=process.argv[2]?JSON.parse(process.argv[2]):null,keys=given||[];const walk=async(dir,rel)=>{let list;try{list=await fs.promises.readdir(dir,{withFileTypes:true})}catch{return}` +
	`for(const d of list){if(keys.length>=5000)return;const r=rel+'/'+d.name;` +
	`if(d.isDirectory())await walk(path.join(dir,d.name),r);else if(d.isFile())keys.push(r)}};` +
	`if(!given)await walk(path.join(root,e.FLUXER_S3_BUCKET_CDN||'fluxer','attachments'),'attachments');` +
	`for(let i=keys.length-1;i>0;i--){const j=Math.floor(Math.random()*(i+1));[keys[i],keys[j]]=[keys[j],keys[i]]}` +
	`const pick=keys.slice(0,want),missing=[];let ok=0,refused=0;` +
	`for(const k of pick){const r=await fetch(base+'/'+k.split('/').map(encodeURIComponent).join('/')+sign(k),{method:'HEAD'});` +
	`if(r.ok)ok++;else if(r.status===404)missing.push(k);else refused++}` +
	`console.log(JSON.stringify({checked:pick.length,ok,missing,refused,signed:secret!==null}))})()` +
	`.catch(e=>{console.error(String(e&&e.message||e));process.exit(1)})`

type attachmentReport struct {
	Checked int      `json:"checked"`
	OK      int      `json:"ok"`
	Missing []string `json:"missing"`
	Refused int      `json:"refused"`
	Signed  bool     `json:"signed"`
}

type storageReport struct {
	Root     string `json:"root"`
	Verified bool   `json:"verified"`
	Buckets  []struct {
		Bucket     string   `json:"bucket"`
		Objects    int      `json:"objects"`
		Bytes      int64    `json:"bytes"`
		Sampled    int      `json:"sampled"`
		Mismatches []string `json:"mismatches"`
	} `json:"buckets"`
	Skipped []struct {
		Bucket string `json:"bucket"`
		Key    string `json:"key"`
		Reason string `json:"reason"`
	} `json:"skipped"`
}

func (r storageReport) problems() string {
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

func (r storageReport) missing() []string {
	var out []string
	for _, s := range r.Skipped {
		if s.Reason == missingAtSource {
			out = append(out, s.Bucket+"/"+s.Key)
		}
	}
	return out
}

func writeMissingList(dir string, rep storageReport) (string, error) {
	path := filepath.Join(dir, instance.StateDirName, missingListFile)
	keys := rep.missing()
	if len(keys) == 0 {
		if err := os.Remove(path); err != nil && !errors.Is(err, fs.ErrNotExist) {
			return "", err
		}
		return "", nil
	}
	if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
		return "", err
	}
	return path, os.WriteFile(path, []byte(strings.Join(keys, "\n")+"\n"), 0o600)
}

func (r storageReport) totals() (objects int, bytes int64) {
	for _, b := range r.Buckets {
		objects += b.Objects
		bytes += b.Bytes
	}
	return objects, bytes
}

func checkBuckets(env map[string]string) error {
	names := map[string]string{}
	for _, v := range bucketVars {
		names[v[0]] = strings.TrimSpace(env[v[0]])
		if names[v[0]] == "" {
			names[v[0]] = v[1]
		}
	}
	uploads := names["FLUXER_S3_BUCKET_UPLOADS"]
	for _, v := range bucketVars {
		if v[0] != "FLUXER_S3_BUCKET_UPLOADS" && names[v[0]] == uploads {
			return fmt.Errorf("%w: FLUXER_S3_BUCKET_UPLOADS and %s are both %q", errSharedBucket, v[0], uploads)
		}
	}
	if uploads == geoIPBucket {
		return fmt.Errorf("%w: FLUXER_S3_BUCKET_UPLOADS is %q", errSharedBucket, geoIPBucket)
	}
	return nil
}

type StorageStep struct {
	host     Host
	prev     map[string]string
	prepared bool
	switched bool
}

func NewStorageStep() *StorageStep { return &StorageStep{} }

func (s *StorageStep) Option() Option    { return OptStorage }
func (s *StorageStep) Writers() []string { return storageWriters }

func (s *StorageStep) Preflight(ctx context.Context, r *Run) error {
	h := r.Host
	if strings.TrimSpace(h.Settings()[settings.StorageEndpoint]) != "" {
		return fmt.Errorf("%w at storage.endpoint, and this change moves files out of the bundled SeaweedFS", errExternalS3)
	}
	env, err := h.Env(nil)
	if err != nil {
		return err
	}
	if err := checkBuckets(env); err != nil {
		return err
	}
	if err := h.CheckTarget(ctx, storageOn); err != nil {
		return err
	}
	return h.CheckObjects(ctx)
}

func (s *StorageStep) Migrate(ctx context.Context, r *Run) error {
	s.host = r.Host
	if err := r.Host.PrepareObjects(ctx); err != nil {
		return err
	}
	s.prepared = true
	if err := r.Host.AwaitObjects(ctx); err != nil {
		return err
	}
	rep, err := copyStorage(ctx, r.Host.Importer(), []string{importStorage, "--root", r.Host.ObjectsRoot()}, r.Log)
	list, lerr := writeMissingList(r.Host.Dir(), rep)
	if err != nil {
		return errors.Join(err, lerr)
	}
	if lerr != nil {
		return fmt.Errorf("writing the list of files missing in SeaweedFS: %w", lerr)
	}
	r.note("%s", rep.note(list))
	return nil
}

func (r storageReport) note(list string) string {
	objects, bytes := r.totals()
	missing := len(r.missing())
	out := fmt.Sprintf("Moved %d files (%s) out of SeaweedFS, and left out %d that Fluxer no longer needs.", objects, ui.Bytes(bytes), len(r.Skipped)-missing)
	if missing == 0 {
		return out
	}
	what := fmt.Sprintf("%d files", missing)
	if missing == 1 {
		what = "1 file"
	}
	return out + fmt.Sprintf(" SeaweedFS listed %s that it couldn't return, so rexctl left them out. You can find the list in %s.", what, list)
}

func (s *StorageStep) Verify(context.Context, *Run) error { return nil }

func copyStorage(ctx context.Context, imp Importer, args []string, log io.Writer) (storageReport, error) {
	var rep storageReport
	if err := runJSON(ctx, imp, Job{Args: args, Objects: true, Stderr: log}, &rep); err != nil {
		return rep, seaweedFSFailure(err)
	}
	if !rep.Verified {
		return rep, fmt.Errorf("the files don't match SeaweedFS: %s", rep.problems())
	}
	return rep, nil
}

func CheckImport(ctx context.Context, imp Importer, root string, log io.Writer) error {
	_, err := copyStorage(ctx, imp, []string{importStorage, "--root", root, "--check"}, log)
	return err
}

func (s *StorageStep) Switch(ctx context.Context, r *Run) error {
	s.prev = previous(r.Host.Settings(), storageOn)
	r.State.Storage = &Switched{At: r.now(), Runtime: r.Host.Runtime(), Previous: s.prev}
	if err := r.record(); err != nil {
		return err
	}
	if err := r.Host.Apply(ctx, storageOn); err != nil {
		return err
	}
	s.switched = true
	return nil
}

func (s *StorageStep) Check(ctx context.Context, r *Run) error {
	note, err := CheckAttachments(ctx, r.Host.Importer(), func() (map[string]string, error) { return r.Host.Env(nil) }, r.Log)
	if note != "" {
		r.note("%s", note)
	}
	return err
}

func CheckAttachments(ctx context.Context, imp Importer, env func() (map[string]string, error), log io.Writer) (string, error) {
	var rep attachmentReport
	j := Job{Script: attachmentScript, Args: []string{strconv.Itoa(attachmentChecks)}, Objects: true, Stderr: log}
	if err := runJSON(ctx, imp, j, &rep); err != nil {
		return "", fmt.Errorf("checking attachments through media-proxy: %w", err)
	}
	if len(rep.Missing) > 0 {
		return "", fmt.Errorf("media-proxy can't find %d of %d attachments, such as %s", len(rep.Missing), rep.Checked, rep.Missing[0])
	}
	if rep.Checked == 0 {
		return "", nil
	}
	values, err := env()
	if err != nil {
		return "", err
	}
	if rep.Signed && strings.EqualFold(strings.TrimSpace(values[settings.SignatureModeVar]), "enforce") {
		return fmt.Sprintf("media-proxy served %d of %d attachments rexctl checked. The checks used signed links, as signed attachments are enforced.", rep.OK, rep.Checked), nil
	}
	return fmt.Sprintf("media-proxy served %d of %d attachments rexctl checked.", rep.OK, rep.Checked), nil
}

func (s *StorageStep) Rollback(ctx context.Context, _ *Run) error {
	if s.host == nil || !s.prepared {
		return nil
	}
	return dropObjects(ctx, s.host, s.prev, s.switched)
}

func dropObjects(ctx context.Context, h Host, prev map[string]string, switched bool) error {
	if err := h.Remove(ctx, storageUsers); err != nil {
		return err
	}
	if err := h.DropData(ctx, stack.ObjectsVolume); err != nil {
		return err
	}
	if !switched {
		return nil
	}
	return h.Apply(ctx, prev)
}

func OpenWrites(ctx context.Context, h Host, st *State, at time.Time) error {
	switch {
	case st.Storage == nil:
		return ErrNotSwitched
	case st.Storage.Open():
		return ErrAlreadyOpen
	}
	if err := h.Apply(ctx, map[string]string{StorageReadOnlyVar: ""}); err != nil {
		return err
	}
	at = at.UTC()
	st.Storage.OpenedAt = &at
	if err := h.Start(ctx); err != nil {
		return err
	}
	return h.Check(ctx)
}

func UndoStorage(ctx context.Context, h Host, st *State) error {
	switch {
	case st.Storage == nil:
		return ErrNotSwitched
	case st.Storage.Open(), strings.TrimSpace(h.Settings()[StorageReadOnlyVar]) != "true":
		return ErrWritesOpen
	case st.Storage.Runtime != "" && st.Storage.Runtime != h.Runtime():
		return ErrUndoElsewhere
	}
	if ok, err := h.HoldsData(ctx, stack.SeaweedFSVolume); err != nil {
		return err
	} else if !ok {
		return ErrNoSeaweedFS
	}
	if err := h.Stop(ctx, storageWriters); err != nil {
		return err
	}
	if err := dropObjects(ctx, h, st.Storage.Previous, true); err != nil {
		return err
	}
	if err := h.Start(ctx); err != nil {
		return err
	}
	if err := h.Check(ctx); err != nil {
		return err
	}
	st.Storage = nil
	return nil
}
