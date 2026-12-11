// SPDX-License-Identifier: AGPL-3.0-or-later

package main

import (
	"log/slog"
	"math"
	"math/rand/v2"
	"sync"
	"sync/atomic"
	"time"

	"github.com/livekit/protocol/livekit"
	lksdk "github.com/livekit/server-sdk-go/v2"
	"github.com/pion/interceptor"
	"github.com/pion/webrtc/v4"
)

const connectTimeout = 15 * time.Second

const firstRetryDelay = 500 * time.Millisecond

const maxRetryDelay = 30 * time.Second

const keyframeMinGap = 500 * time.Millisecond

type link struct {
	room       *lksdk.Room
	connecting bool
	failures   int
	retryAt    time.Time
}

func (l *link) due(now time.Time) bool {
	return l.room == nil && !l.connecting && !now.Before(l.retryAt)
}

func (l *link) failed(now time.Time) time.Duration {
	l.failures++
	delay := retryDelay(l.failures)
	l.retryAt = now.Add(delay)
	return delay
}

func retryDelay(failures int) time.Duration {
	delay := firstRetryDelay << min(max(failures-1, 0), 8)
	delay = min(delay, maxRetryDelay)
	return delay - delay/10 + time.Duration(rand.Int64N(int64(delay)/5+1))
}

type mirrorKey struct {
	user string
	room string
}

type mirror struct {
	link
	key    mirrorKey
	grant  roomGrant
	pubs   map[string]*lksdk.LocalTrackPublication
	tracks map[string]*relayTrack
}

func newMirror(key mirrorKey) *mirror {
	return &mirror{key: key, pubs: map[string]*lksdk.LocalTrackPublication{}, tracks: map[string]*relayTrack{}}
}

type source struct {
	stage        *Stage
	sid          string
	user         string
	video        bool
	quality      livekit.VideoQuality
	track        *webrtc.TrackRemote
	pub          *lksdk.RemoteTrackPublication
	rp           *lksdk.RemoteParticipant
	extIn        map[uint8]string
	outputs      atomic.Pointer[[]*relayTrack]
	lastKeyframe atomic.Int64
	muted        bool
}

func (src *source) requestKeyframe(cause string) {
	if !src.video {
		return
	}
	now := time.Now().UnixNano()
	last := src.lastKeyframe.Load()
	if now-last < int64(keyframeMinGap) || !src.lastKeyframe.CompareAndSwap(last, now) {
		return
	}
	src.rp.WritePLI(src.track.SSRC())
	src.stage.relay.metrics.keyframeRequests.WithLabelValues(cause).Inc()
}

type Stage struct {
	relay      *Relay
	id         string
	log        *slog.Logger
	mu         sync.Mutex
	closed     bool
	version    uint64
	updatedAt  time.Time
	origin     roomGrant
	originLink link
	originGen  int
	levels     sync.Map
	mirrors    map[mirrorKey]*mirror
	sources    map[string]*source
}

type pendingConnects struct {
	origin      bool
	originGen   int
	originGrant roomGrant
	mirrors     []*mirror
	grants      []roomGrant
}

type unpublish struct {
	room *lksdk.Room
	pub  *lksdk.LocalTrackPublication
}

func newStage(relay *Relay, id string) *Stage {
	return &Stage{
		relay:     relay,
		id:        id,
		log:       relay.log.With("stage", id),
		updatedAt: time.Now(),
		mirrors:   map[mirrorKey]*mirror{},
		sources:   map[string]*source{},
	}
}

func (s *Stage) apply(state stageState) (applyResult, uint64, bool) {
	desired := map[mirrorKey]roomGrant{}
	for _, speaker := range state.Speakers {
		for _, grant := range speaker.Rooms {
			desired[mirrorKey{user: speaker.UserID, room: grant.Room}] = grant
		}
	}
	now := time.Now()
	s.mu.Lock()
	if s.closed {
		s.mu.Unlock()
		return "", 0, true
	}
	s.updatedAt = now
	if state.Version <= s.version {
		current := s.version
		s.mu.Unlock()
		return resultStale, current, false
	}
	s.version = state.Version
	var disconnect []*lksdk.Room
	var removals []unpublish
	if s.origin.URL != state.Origin.URL || s.origin.Room != state.Origin.Room {
		s.originGen++
		if s.originLink.room != nil {
			disconnect = append(disconnect, s.originLink.room)
		}
		s.originLink = link{}
		for sid := range s.sources {
			removals = append(removals, s.removeSourceLocked(sid)...)
		}
	}
	s.origin = state.Origin
	for key, found := range s.mirrors {
		grant, keep := desired[key]
		if keep && grant.URL == found.grant.URL {
			continue
		}
		delete(s.mirrors, key)
		s.dropOutputs(found)
		if found.room != nil {
			disconnect = append(disconnect, found.room)
			found.room = nil
		}
	}
	for key, grant := range desired {
		found, ok := s.mirrors[key]
		if !ok {
			found = newMirror(key)
			s.mirrors[key] = found
		}
		found.grant = grant
	}
	pending := s.dueLocked(now)
	s.mu.Unlock()
	for _, room := range disconnect {
		go room.Disconnect()
	}
	s.unpublish(removals)
	s.start(pending)
	return resultApplied, state.Version, false
}

func (s *Stage) dueLocked(now time.Time) pendingConnects {
	var pending pendingConnects
	if s.origin.URL != "" && s.originLink.due(now) {
		s.originLink.connecting = true
		pending.origin = true
		pending.originGen = s.originGen
		pending.originGrant = s.origin
	}
	for _, found := range s.mirrors {
		if found.due(now) {
			found.connecting = true
			pending.mirrors = append(pending.mirrors, found)
			pending.grants = append(pending.grants, found.grant)
		}
	}
	return pending
}

func (s *Stage) start(pending pendingConnects) {
	if pending.origin {
		go s.connectOrigin(pending.originGen, pending.originGrant)
	}
	for i, found := range pending.mirrors {
		go s.connectMirror(found, pending.grants[i])
	}
}

func (s *Stage) reconcile() {
	s.mu.Lock()
	if s.closed {
		s.mu.Unlock()
		return
	}
	pending := s.dueLocked(time.Now())
	s.mu.Unlock()
	s.start(pending)
}

func (s *Stage) markClosed(onlyIfIdle bool) bool {
	s.mu.Lock()
	defer s.mu.Unlock()
	if s.closed {
		return false
	}
	if onlyIfIdle && time.Since(s.updatedAt) < idleStageTimeout {
		return false
	}
	s.closed = true
	return true
}

func (s *Stage) teardown() {
	s.mu.Lock()
	var rooms []*lksdk.Room
	if s.originLink.room != nil {
		rooms = append(rooms, s.originLink.room)
	}
	s.originLink = link{}
	for _, found := range s.mirrors {
		if found.room != nil {
			rooms = append(rooms, found.room)
			found.room = nil
		}
	}
	s.mirrors = map[mirrorKey]*mirror{}
	for _, src := range s.sources {
		empty := []*relayTrack{}
		src.outputs.Store(&empty)
	}
	s.sources = map[string]*source{}
	s.mu.Unlock()
	var wg sync.WaitGroup
	for _, room := range rooms {
		wg.Go(room.Disconnect)
	}
	wg.Wait()
}

func (s *Stage) health() stageHealth {
	s.mu.Lock()
	defer s.mu.Unlock()
	health := stageHealth{
		ID:             s.id,
		Version:        s.version,
		Origin:         s.originLink.room != nil,
		Sources:        len(s.sources),
		MirrorsDesired: len(s.mirrors),
	}
	shards := map[string]bool{}
	for _, found := range s.mirrors {
		shards[found.key.room] = true
		if found.room != nil {
			health.MirrorsConnected++
		}
		health.Outputs += len(found.pubs)
	}
	health.Shards = len(shards)
	return health
}

func (s *Stage) connectOrigin(gen int, grant roomGrant) {
	metrics := s.relay.metrics
	metrics.connectAttempts.WithLabelValues(targetOrigin).Inc()
	var ref atomic.Pointer[lksdk.Room]
	callback := lksdk.NewRoomCallback()
	callback.OnTrackSubscribed = func(track *webrtc.TrackRemote, pub *lksdk.RemoteTrackPublication, rp *lksdk.RemoteParticipant) {
		s.onTrack(gen, track, pub, rp)
	}
	callback.OnTrackUnsubscribed = func(track *webrtc.TrackRemote, pub *lksdk.RemoteTrackPublication, rp *lksdk.RemoteParticipant) {
		s.onTrackGone(pub.SID())
	}
	callback.OnTrackMuted = func(pub lksdk.TrackPublication, p lksdk.Participant) {
		s.onMuted(pub.SID(), true)
	}
	callback.OnTrackUnmuted = func(pub lksdk.TrackPublication, p lksdk.Participant) {
		s.onMuted(pub.SID(), false)
	}
	callback.OnActiveSpeakersChanged = s.onSpeakers
	callback.OnParticipantDisconnected = func(rp *lksdk.RemoteParticipant) {
		for _, pub := range rp.TrackPublications() {
			s.onTrackGone(pub.SID())
		}
	}
	callback.OnDisconnectedWithReason = func(reason lksdk.DisconnectionReason) {
		s.onOriginLost(ref.Load(), reason)
	}
	started := time.Now()
	room, err := lksdk.ConnectToRoomWithToken(grant.URL, grant.Token, callback,
		lksdk.WithAutoSubscribe(true),
		lksdk.WithConnectTimeout(connectTimeout),
	)
	s.mu.Lock()
	current := !s.closed && s.originGen == gen
	if current {
		s.originLink.connecting = false
	}
	if err != nil {
		var delay time.Duration
		if current {
			delay = s.originLink.failed(time.Now())
		}
		s.mu.Unlock()
		metrics.connectFailures.WithLabelValues(targetOrigin).Inc()
		if current {
			s.log.Warn("origin connect failed", "room", grant.Room, "error", err, "retry_in", delay.String())
		}
		return
	}
	if !current {
		s.mu.Unlock()
		room.Disconnect()
		return
	}
	ref.Store(room)
	s.originLink.room = room
	s.originLink.failures = 0
	s.mu.Unlock()
	metrics.connectSeconds.WithLabelValues(targetOrigin).Observe(time.Since(started).Seconds())
	s.log.Info("origin connected", "room", grant.Room)
	if room.ConnectionState() == lksdk.ConnectionStateDisconnected {
		s.onOriginLost(room, lksdk.GetDisconnectionReason(room.DisconnectReason()))
	}
}

func (s *Stage) onOriginLost(room *lksdk.Room, reason lksdk.DisconnectionReason) {
	if room == nil {
		return
	}
	s.mu.Lock()
	if s.originLink.room != room {
		s.mu.Unlock()
		return
	}
	if reason == lksdk.DuplicateIdentity {
		s.mu.Unlock()
		s.takenOver(targetOrigin)
		return
	}
	s.originLink.room = nil
	s.originLink.retryAt = time.Now()
	var removals []unpublish
	for sid := range s.sources {
		removals = append(removals, s.removeSourceLocked(sid)...)
	}
	s.mu.Unlock()
	s.unpublish(removals)
	s.relay.metrics.disconnects.WithLabelValues(targetOrigin, string(reason)).Inc()
	s.log.Warn("origin disconnected", "reason", string(reason))
}

func (s *Stage) takenOver(target string) {
	s.relay.metrics.takeovers.Inc()
	s.relay.metrics.disconnects.WithLabelValues(target, string(lksdk.DuplicateIdentity)).Inc()
	s.log.Warn("another relay joined with this stage's identity, dropping the stage", "target", target)
	go s.relay.drop(s)
}

func (s *Stage) onTrack(gen int, track *webrtc.TrackRemote, pub *lksdk.RemoteTrackPublication, rp *lksdk.RemoteParticipant) {
	match := speakerIdentity.FindStringSubmatch(rp.Identity())
	if match == nil {
		_ = pub.SetSubscribed(false)
		return
	}
	video := track.Kind() == webrtc.RTPCodecTypeVideo
	quality := livekit.VideoQuality_MEDIUM
	if pub.Source() == livekit.TrackSource_SCREEN_SHARE {
		quality = livekit.VideoQuality_HIGH
	}
	if video {
		_ = pub.SetVideoQuality(quality)
	}
	extIn := map[uint8]string{}
	if receiver := pub.Receiver(); receiver != nil {
		for _, ext := range receiver.GetParameters().HeaderExtensions {
			extIn[uint8(ext.ID)] = ext.URI
		}
	}
	s.log.Debug("source subscribed", "user", match[1], "kind", track.Kind().String(), "codec", track.Codec().MimeType, "extensions", extIn)
	src := &source{
		stage:   s,
		sid:     pub.SID(),
		user:    match[1],
		video:   video,
		quality: quality,
		track:   track,
		pub:     pub,
		rp:      rp,
		extIn:   extIn,
		muted:   pub.IsMuted(),
	}
	empty := []*relayTrack{}
	src.outputs.Store(&empty)
	s.mu.Lock()
	if s.closed || s.originGen != gen {
		s.mu.Unlock()
		_ = pub.SetSubscribed(false)
		return
	}
	removals := s.removeSourceLocked(src.sid)
	s.sources[src.sid] = src
	type ready struct {
		found *mirror
		room  *lksdk.Room
	}
	var targets []ready
	for _, found := range s.mirrors {
		if found.key.user == src.user && found.room != nil {
			targets = append(targets, ready{found: found, room: found.room})
		}
	}
	s.mu.Unlock()
	s.unpublish(removals)
	for _, target := range targets {
		s.attach(target.found, target.room, src)
	}
	go s.forward(src)
}

func (s *Stage) onSpeakers(speakers []lksdk.Participant) {
	active := map[string]uint8{}
	for _, speaker := range speakers {
		match := speakerIdentity.FindStringSubmatch(speaker.Identity())
		if match == nil {
			continue
		}
		active[match[1]] = levelToDBov(speaker.AudioLevel())
	}
	s.levels.Range(func(key, _ any) bool {
		if _, ok := active[key.(string)]; !ok {
			s.levels.Delete(key)
		}
		return true
	})
	for user, level := range active {
		s.levels.Store(user, level)
	}
}

func levelToDBov(level float32) uint8 {
	if level <= 0 {
		return silentDBov
	}
	dbov := -20 * math.Log10(float64(level))
	if dbov < 0 {
		return 0
	}
	if dbov > silentDBov {
		return silentDBov
	}
	return uint8(dbov)
}

func (s *Stage) audioLevel(user string) uint8 {
	if level, ok := s.levels.Load(user); ok {
		return level.(uint8)
	}
	return silentDBov
}

func (s *Stage) forward(src *source) {
	counters := s.relay.metrics.kind(src.video)
	for {
		packet, _, err := src.track.ReadRTP()
		if err != nil {
			return
		}
		outputs := *src.outputs.Load()
		if len(outputs) == 0 {
			continue
		}
		level := noLevel
		if !src.video {
			level = int(s.audioLevel(src.user))
		}
		size := float64(len(packet.Payload))
		for _, out := range outputs {
			if err := out.forward(packet, src.extIn, level); err != nil {
				counters.dropped.Inc()
				continue
			}
			counters.packets.Inc()
			counters.bytes.Add(size)
		}
	}
}

func (s *Stage) removeSourceLocked(sid string) []unpublish {
	src, ok := s.sources[sid]
	if !ok {
		return nil
	}
	delete(s.sources, sid)
	empty := []*relayTrack{}
	src.outputs.Store(&empty)
	var removals []unpublish
	for _, found := range s.mirrors {
		pub, published := found.pubs[sid]
		delete(found.pubs, sid)
		delete(found.tracks, sid)
		if published && found.room != nil {
			removals = append(removals, unpublish{room: found.room, pub: pub})
		}
	}
	return removals
}

func (s *Stage) unpublish(removals []unpublish) {
	for _, item := range removals {
		_ = item.room.LocalParticipant.UnpublishTrack(item.pub.SID())
	}
}

func (s *Stage) onTrackGone(sid string) {
	s.mu.Lock()
	removals := s.removeSourceLocked(sid)
	s.mu.Unlock()
	s.unpublish(removals)
}

func (s *Stage) onMuted(sid string, muted bool) {
	s.mu.Lock()
	src, ok := s.sources[sid]
	if ok {
		src.muted = muted
	}
	var pubs []*lksdk.LocalTrackPublication
	for _, found := range s.mirrors {
		if pub, ok := found.pubs[sid]; ok {
			pubs = append(pubs, pub)
		}
	}
	s.mu.Unlock()
	for _, pub := range pubs {
		pub.SetMuted(muted)
	}
}

func (s *Stage) connectMirror(found *mirror, grant roomGrant) {
	metrics := s.relay.metrics
	metrics.connectAttempts.WithLabelValues(targetMirror).Inc()
	var ref atomic.Pointer[lksdk.Room]
	callback := lksdk.NewRoomCallback()
	callback.OnDisconnectedWithReason = func(reason lksdk.DisconnectionReason) {
		s.onMirrorLost(found, ref.Load(), reason)
	}
	callback.OnLocalTrackPublished = func(pub *lksdk.LocalTrackPublication, _ *lksdk.LocalParticipant) {
		s.onRepublished(found, ref.Load(), pub)
	}
	started := time.Now()
	room, err := lksdk.ConnectToRoomWithToken(grant.URL, grant.Token, callback,
		lksdk.WithAutoSubscribe(false),
		lksdk.WithConnectTimeout(connectTimeout),
		lksdk.WithInterceptors([]interceptor.Factory{keyframeInterceptorFactory{}}),
		lksdk.WithIncludeDefaultInterceptors(true),
	)
	s.mu.Lock()
	current := !s.closed && s.mirrors[found.key] == found
	if current {
		found.connecting = false
	}
	if err != nil {
		var delay time.Duration
		if current {
			delay = found.failed(time.Now())
		}
		s.mu.Unlock()
		metrics.connectFailures.WithLabelValues(targetMirror).Inc()
		if current {
			s.log.Warn("mirror connect failed", "user", found.key.user, "room", found.key.room, "error", err, "retry_in", delay.String())
		}
		return
	}
	if !current {
		s.mu.Unlock()
		room.Disconnect()
		return
	}
	ref.Store(room)
	found.room = room
	found.failures = 0
	var pending []*source
	for _, src := range s.sources {
		if src.user == found.key.user {
			pending = append(pending, src)
		}
	}
	s.mu.Unlock()
	metrics.connectSeconds.WithLabelValues(targetMirror).Observe(time.Since(started).Seconds())
	s.log.Info("mirror connected", "user", found.key.user, "room", found.key.room)
	if room.ConnectionState() == lksdk.ConnectionStateDisconnected {
		s.onMirrorLost(found, room, lksdk.GetDisconnectionReason(room.DisconnectReason()))
		return
	}
	for _, src := range pending {
		s.attach(found, room, src)
	}
}

func (s *Stage) onMirrorLost(found *mirror, room *lksdk.Room, reason lksdk.DisconnectionReason) {
	if room == nil {
		return
	}
	s.mu.Lock()
	if found.room != room || s.mirrors[found.key] != found {
		s.mu.Unlock()
		return
	}
	if reason == lksdk.DuplicateIdentity {
		s.mu.Unlock()
		s.takenOver(targetMirror)
		return
	}
	found.room = nil
	if reason == lksdk.RoomClosed || reason == lksdk.ParticipantRemoved {
		found.failed(time.Now())
	} else {
		found.retryAt = time.Now()
	}
	s.dropOutputs(found)
	found.pubs = map[string]*lksdk.LocalTrackPublication{}
	found.tracks = map[string]*relayTrack{}
	s.mu.Unlock()
	s.relay.metrics.disconnects.WithLabelValues(targetMirror, string(reason)).Inc()
	s.log.Warn("mirror disconnected", "user", found.key.user, "room", found.key.room, "reason", string(reason))
}

func (s *Stage) onRepublished(found *mirror, room *lksdk.Room, pub *lksdk.LocalTrackPublication) {
	if room == nil {
		return
	}
	s.mu.Lock()
	if found.room != room {
		s.mu.Unlock()
		return
	}
	local := pub.TrackLocal()
	var muted bool
	matched := false
	for sid, track := range found.tracks {
		previous, published := found.pubs[sid]
		if !published || previous == pub || local != webrtc.TrackLocal(track) {
			continue
		}
		found.pubs[sid] = pub
		if src, ok := s.sources[sid]; ok {
			muted = src.muted
		}
		matched = true
		break
	}
	s.mu.Unlock()
	if !matched {
		return
	}
	s.relay.metrics.republished.Inc()
	if muted {
		pub.SetMuted(true)
	}
}

func (s *Stage) dropOutputs(found *mirror) {
	for sid, track := range found.tracks {
		src, ok := s.sources[sid]
		if !ok {
			continue
		}
		current := *src.outputs.Load()
		next := make([]*relayTrack, 0, len(current))
		for _, out := range current {
			if out != track {
				next = append(next, out)
			}
		}
		src.outputs.Store(&next)
	}
}

func (s *Stage) attach(found *mirror, room *lksdk.Room, src *source) {
	s.mu.Lock()
	if found.room != room || s.sources[src.sid] != src || s.mirrors[found.key] != found {
		s.mu.Unlock()
		return
	}
	if _, taken := found.tracks[src.sid]; taken {
		s.mu.Unlock()
		return
	}
	track, err := newRelayTrack(src)
	if err != nil {
		s.mu.Unlock()
		s.log.Warn("relay track failed", "error", err)
		return
	}
	found.tracks[src.sid] = track
	s.mu.Unlock()
	started := time.Now()
	pub, err := room.LocalParticipant.PublishTrack(track, publicationOptions(src))
	s.mu.Lock()
	if err != nil {
		if found.tracks[src.sid] == track {
			delete(found.tracks, src.sid)
		}
		s.mu.Unlock()
		s.relay.metrics.publishFailures.Inc()
		s.log.Warn("mirror publish failed", "user", src.user, "room", found.key.room, "error", err)
		return
	}
	if found.room != room || s.sources[src.sid] != src || s.mirrors[found.key] != found || found.tracks[src.sid] != track {
		s.mu.Unlock()
		go func() { _ = room.LocalParticipant.UnpublishTrack(pub.SID()) }()
		return
	}
	found.pubs[src.sid] = pub
	current := *src.outputs.Load()
	next := make([]*relayTrack, 0, len(current)+1)
	next = append(next, current...)
	next = append(next, track)
	src.outputs.Store(&next)
	muted := src.muted
	s.mu.Unlock()
	s.relay.metrics.publishSeconds.Observe(time.Since(started).Seconds())
	if muted {
		pub.SetMuted(true)
	}
	src.requestKeyframe("attach")
}

func publicationOptions(src *source) *lksdk.TrackPublicationOptions {
	options := &lksdk.TrackPublicationOptions{
		Name:   src.pub.Name(),
		Source: src.pub.Source(),
		Stream: src.user,
	}
	info := src.pub.TrackInfo()
	if info == nil {
		return options
	}
	if src.video {
		width, height := info.GetWidth(), info.GetHeight()
		for _, layer := range info.GetLayers() {
			if layer.GetQuality() == src.quality && layer.GetWidth() > 0 {
				width, height = layer.GetWidth(), layer.GetHeight()
			}
		}
		options.VideoWidth = int(width)
		options.VideoHeight = int(height)
		return options
	}
	options.Stereo = info.GetStereo()
	options.DisableDTX = info.GetDisableDtx()
	for _, feature := range info.GetAudioFeatures() {
		switch feature {
		case livekit.AudioTrackFeature_TF_STEREO:
			options.Stereo = true
		case livekit.AudioTrackFeature_TF_NO_DTX:
			options.DisableDTX = true
		}
	}
	return options
}
