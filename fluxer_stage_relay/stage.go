// SPDX-License-Identifier: AGPL-3.0-or-later

package main

import (
	"log/slog"
	"math"
	"sync"
	"sync/atomic"
	"time"

	"github.com/livekit/protocol/livekit"
	lksdk "github.com/livekit/server-sdk-go/v2"
	"github.com/pion/rtp"
	"github.com/pion/webrtc/v4"
)

const keyframeInterval = 2 * time.Second

const connectDeadline = 20 * time.Second

const silentDBov = 127

const noLevel = -1

const audioLevelURI = "urn:ietf:params:rtp-hdrext:ssrc-audio-level"

type mirrorKey struct {
	user string
	room string
}

type mirror struct {
	key        mirrorKey
	grant      roomGrant
	room       *lksdk.Room
	connecting bool
	attempt    int
	pubs       map[string]*lksdk.LocalTrackPublication
	tracks     map[string]*relayTrack
}

type source struct {
	sid     string
	user    string
	track   *webrtc.TrackRemote
	pub     *lksdk.RemoteTrackPublication
	rp      *lksdk.RemoteParticipant
	extIn   map[uint8]string
	outputs atomic.Pointer[[]*relayTrack]
	muted   bool
}

type Stage struct {
	relay            *Relay
	id               string
	log              *slog.Logger
	mu               sync.Mutex
	closed           bool
	originURL        string
	originRoom       string
	originToken      string
	origin           *lksdk.Room
	originConnecting bool
	originAttempt    int
	levels           sync.Map
	shards           map[string]roomGrant
	desired          map[mirrorKey]roomGrant
	mirrors          map[mirrorKey]*mirror
	sources          map[string]*source
	activeAt         time.Time
}

func newStage(relay *Relay, id string) *Stage {
	return &Stage{
		relay:    relay,
		id:       id,
		log:      relay.log.With("stage", id),
		shards:   map[string]roomGrant{},
		desired:  map[mirrorKey]roomGrant{},
		mirrors:  map[mirrorKey]*mirror{},
		sources:  map[string]*source{},
		activeAt: time.Now(),
	}
}

func (s *Stage) idleFor() time.Duration {
	s.mu.Lock()
	defer s.mu.Unlock()
	if len(s.sources) > 0 {
		s.activeAt = time.Now()
		return 0
	}
	return time.Since(s.activeAt)
}

func (s *Stage) setOrigin(url, room, token string) {
	s.mu.Lock()
	changed := s.originURL != url || s.originRoom != room
	s.originURL, s.originRoom, s.originToken = url, room, token
	var stale *lksdk.Room
	var sids []string
	if changed && s.origin != nil {
		stale = s.origin
		s.origin = nil
		for sid := range s.sources {
			sids = append(sids, sid)
		}
	}
	start := s.origin == nil && !s.originConnecting && !s.closed
	if start {
		s.originConnecting = true
	}
	s.mu.Unlock()
	if stale != nil {
		stale.Disconnect()
	}
	for _, sid := range sids {
		s.onTrackGone(sid)
	}
	if start {
		go s.connectOrigin()
	}
}

func (s *Stage) setShards(shards []roomGrant) {
	s.mu.Lock()
	defer s.mu.Unlock()
	for _, shard := range shards {
		s.shards[shard.Room] = shard
	}
}

func (s *Stage) setSpeakers(speakers []speakerGrant) {
	desired := map[mirrorKey]roomGrant{}
	for _, speaker := range speakers {
		for _, grant := range speaker.Rooms {
			desired[mirrorKey{user: speaker.UserID, room: grant.Room}] = grant
		}
	}
	var stale []*mirror
	var start []*mirror
	s.mu.Lock()
	if s.closed {
		s.mu.Unlock()
		return
	}
	s.desired = desired
	s.activeAt = time.Now()
	for key, found := range s.mirrors {
		if _, keep := desired[key]; !keep {
			stale = append(stale, found)
			delete(s.mirrors, key)
			s.dropOutputs(found)
		}
	}
	for key, grant := range desired {
		found, ok := s.mirrors[key]
		if !ok {
			found = &mirror{key: key, pubs: map[string]*lksdk.LocalTrackPublication{}, tracks: map[string]*relayTrack{}}
			s.mirrors[key] = found
		}
		found.grant = grant
		if found.room == nil && !found.connecting {
			found.connecting = true
			start = append(start, found)
		}
	}
	s.mu.Unlock()
	for _, found := range stale {
		if found.room != nil {
			found.room.Disconnect()
		}
	}
	for _, found := range start {
		go s.connectMirror(found)
	}
}

func (s *Stage) reconcile() {
	s.mu.Lock()
	if s.closed {
		s.mu.Unlock()
		return
	}
	startOrigin := s.origin == nil && !s.originConnecting && s.originURL != ""
	if startOrigin {
		s.originConnecting = true
	}
	var start []*mirror
	for _, found := range s.mirrors {
		if found.room == nil && !found.connecting {
			found.connecting = true
			start = append(start, found)
		}
	}
	s.mu.Unlock()
	if startOrigin {
		go s.connectOrigin()
	}
	for _, found := range start {
		go s.connectMirror(found)
	}
}

func (s *Stage) close() {
	s.mu.Lock()
	s.closed = true
	origin := s.origin
	s.origin = nil
	mirrors := s.mirrors
	s.mirrors = map[mirrorKey]*mirror{}
	s.sources = map[string]*source{}
	s.mu.Unlock()
	if origin != nil {
		origin.Disconnect()
	}
	for _, found := range mirrors {
		if found.room != nil {
			found.room.Disconnect()
		}
	}
}

func (s *Stage) health() stageHealth {
	s.mu.Lock()
	defer s.mu.Unlock()
	connected := 0
	for _, found := range s.mirrors {
		if found.room != nil {
			connected++
		}
	}
	return stageHealth{
		ID:      s.id,
		Origin:  s.origin != nil,
		Sources: len(s.sources),
		Mirrors: connected,
		Shards:  len(s.shards),
	}
}

func (s *Stage) connectOrigin() {
	s.mu.Lock()
	url, token := s.originURL, s.originToken
	s.originAttempt++
	attempt := s.originAttempt
	s.mu.Unlock()
	watchdog := time.AfterFunc(connectDeadline, func() {
		s.mu.Lock()
		defer s.mu.Unlock()
		if s.originAttempt != attempt || !s.originConnecting {
			return
		}
		s.originAttempt++
		s.originConnecting = false
		s.log.Warn("origin connect timed out")
	})
	callback := lksdk.NewRoomCallback()
	callback.OnTrackSubscribed = func(track *webrtc.TrackRemote, pub *lksdk.RemoteTrackPublication, rp *lksdk.RemoteParticipant) {
		s.mu.Lock()
		current := s.originAttempt == attempt
		s.mu.Unlock()
		if !current {
			_ = pub.SetSubscribed(false)
			return
		}
		s.onTrack(track, pub, rp)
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
	var room *lksdk.Room
	callback.OnDisconnected = func() {
		s.onOriginLost(room)
	}
	connected, err := lksdk.ConnectToRoomWithToken(url, token, callback, lksdk.WithAutoSubscribe(true))
	watchdog.Stop()
	s.mu.Lock()
	current := s.originAttempt == attempt
	if current {
		s.originConnecting = false
	}
	if err != nil {
		s.mu.Unlock()
		if current {
			s.log.Warn("origin connect failed", "error", err)
		}
		return
	}
	if !current || s.closed || s.originURL != url {
		s.mu.Unlock()
		connected.Disconnect()
		return
	}
	room = connected
	s.origin = connected
	s.mu.Unlock()
	s.log.Info("origin connected", "room", connected.Name())
}

func (s *Stage) onOriginLost(room *lksdk.Room) {
	s.mu.Lock()
	if room == nil || s.origin != room {
		s.mu.Unlock()
		return
	}
	s.origin = nil
	sids := make([]string, 0, len(s.sources))
	for sid := range s.sources {
		sids = append(sids, sid)
	}
	s.mu.Unlock()
	for _, sid := range sids {
		s.onTrackGone(sid)
	}
	s.log.Warn("origin disconnected")
}

func (s *Stage) onTrack(track *webrtc.TrackRemote, pub *lksdk.RemoteTrackPublication, rp *lksdk.RemoteParticipant) {
	match := speakerIdentity.FindStringSubmatch(rp.Identity())
	if match == nil {
		_ = pub.SetSubscribed(false)
		return
	}
	if track.Kind() == webrtc.RTPCodecTypeVideo {
		_ = pub.SetVideoQuality(livekit.VideoQuality_LOW)
	}
	extIn := map[uint8]string{}
	if receiver := pub.Receiver(); receiver != nil {
		for _, ext := range receiver.GetParameters().HeaderExtensions {
			extIn[uint8(ext.ID)] = ext.URI
		}
	}
	s.log.Debug("source subscribed", "user", match[1], "kind", track.Kind().String(), "codec", track.Codec().MimeType, "extensions", extIn)
	src := &source{sid: pub.SID(), user: match[1], track: track, pub: pub, rp: rp, extIn: extIn, muted: pub.IsMuted()}
	empty := []*relayTrack{}
	src.outputs.Store(&empty)
	s.mu.Lock()
	if s.closed {
		s.mu.Unlock()
		return
	}
	s.sources[src.sid] = src
	var ready []*mirror
	for _, found := range s.mirrors {
		if found.key.user == src.user && found.room != nil {
			ready = append(ready, found)
		}
	}
	s.mu.Unlock()
	for _, found := range ready {
		s.attach(found, src)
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
	video := src.track.Kind() == webrtc.RTPCodecTypeVideo
	lastKeyframe := time.Time{}
	for {
		packet, _, err := src.track.ReadRTP()
		if err != nil {
			return
		}
		outputs := *src.outputs.Load()
		level := noLevel
		if !video {
			level = int(s.audioLevel(src.user))
		}
		for _, out := range outputs {
			if err := out.forward(packet, src.extIn, level); err != nil {
				s.relay.dropped.Add(1)
				continue
			}
			s.relay.forwarded.Add(1)
		}
		if video && len(outputs) > 0 && time.Since(lastKeyframe) >= keyframeInterval {
			lastKeyframe = time.Now()
			src.rp.WritePLI(src.track.SSRC())
		}
	}
}

func (s *Stage) onTrackGone(sid string) {
	s.mu.Lock()
	src, ok := s.sources[sid]
	if !ok {
		s.mu.Unlock()
		return
	}
	delete(s.sources, sid)
	empty := []*relayTrack{}
	src.outputs.Store(&empty)
	type removal struct {
		room *lksdk.Room
		pub  *lksdk.LocalTrackPublication
	}
	var removals []removal
	for _, found := range s.mirrors {
		if pub, ok := found.pubs[sid]; ok {
			delete(found.pubs, sid)
			delete(found.tracks, sid)
			if found.room != nil {
				removals = append(removals, removal{room: found.room, pub: pub})
			}
		}
	}
	s.mu.Unlock()
	for _, item := range removals {
		_ = item.room.LocalParticipant.UnpublishTrack(item.pub.SID())
	}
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

func (s *Stage) connectMirror(found *mirror) {
	s.mu.Lock()
	grant := found.grant
	found.attempt++
	attempt := found.attempt
	s.mu.Unlock()
	watchdog := time.AfterFunc(connectDeadline, func() {
		s.mu.Lock()
		defer s.mu.Unlock()
		if found.attempt != attempt || !found.connecting {
			return
		}
		found.attempt++
		found.connecting = false
		s.log.Warn("mirror connect timed out", "user", found.key.user, "room", found.key.room)
	})
	callback := lksdk.NewRoomCallback()
	var room *lksdk.Room
	callback.OnDisconnected = func() {
		s.onMirrorLost(found, room)
	}
	connected, err := lksdk.ConnectToRoomWithToken(grant.URL, grant.Token, callback, lksdk.WithAutoSubscribe(false))
	watchdog.Stop()
	s.mu.Lock()
	current := found.attempt == attempt
	if current {
		found.connecting = false
	}
	if err != nil {
		s.mu.Unlock()
		if current {
			s.log.Warn("mirror connect failed", "user", found.key.user, "room", found.key.room, "error", err)
		}
		return
	}
	if !current || s.closed || s.mirrors[found.key] != found {
		s.mu.Unlock()
		connected.Disconnect()
		return
	}
	room = connected
	found.room = connected
	var pending []*source
	for _, src := range s.sources {
		if src.user == found.key.user {
			pending = append(pending, src)
		}
	}
	s.mu.Unlock()
	for _, src := range pending {
		s.attach(found, src)
	}
	s.log.Info("mirror connected", "user", found.key.user, "room", found.key.room)
}

func (s *Stage) onMirrorLost(found *mirror, room *lksdk.Room) {
	s.mu.Lock()
	defer s.mu.Unlock()
	if room == nil || found.room != room {
		return
	}
	found.room = nil
	s.dropOutputs(found)
	found.pubs = map[string]*lksdk.LocalTrackPublication{}
	found.tracks = map[string]*relayTrack{}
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

func (s *Stage) attach(found *mirror, src *source) {
	s.mu.Lock()
	room := found.room
	_, exists := found.pubs[src.sid]
	s.mu.Unlock()
	if room == nil || exists {
		return
	}
	track, err := newRelayTrack(src.track.Codec().RTPCodecCapability, src.sid, src.user)
	if err != nil {
		s.log.Warn("relay track failed", "error", err)
		return
	}
	pub, err := room.LocalParticipant.PublishTrack(track, &lksdk.TrackPublicationOptions{
		Name:   src.pub.Name(),
		Source: src.pub.Source(),
		Stream: src.user,
	})
	if err != nil {
		s.log.Warn("mirror publish failed", "user", src.user, "room", found.key.room, "error", err)
		return
	}
	s.mu.Lock()
	defer s.mu.Unlock()
	if found.room != room || s.sources[src.sid] != src || s.mirrors[found.key] != found {
		go func() { _ = room.LocalParticipant.UnpublishTrack(pub.SID()) }()
		return
	}
	found.pubs[src.sid] = pub
	found.tracks[src.sid] = track
	current := *src.outputs.Load()
	next := make([]*relayTrack, 0, len(current)+1)
	next = append(next, current...)
	next = append(next, track)
	src.outputs.Store(&next)
	if src.muted {
		go pub.SetMuted(true)
	}
}

type relayTrack struct {
	*webrtc.TrackLocalStaticRTP
	extOut atomic.Pointer[map[string]uint8]
}

var forwardedExtensions = map[string]bool{
	audioLevelURI:                true,
	"urn:3gpp:video-orientation": true,
}

func newRelayTrack(codec webrtc.RTPCodecCapability, id, stream string) (*relayTrack, error) {
	local, err := webrtc.NewTrackLocalStaticRTP(codec, id, stream)
	if err != nil {
		return nil, err
	}
	track := &relayTrack{TrackLocalStaticRTP: local}
	empty := map[string]uint8{}
	track.extOut.Store(&empty)
	return track, nil
}

func (t *relayTrack) Bind(ctx webrtc.TrackLocalContext) (webrtc.RTPCodecParameters, error) {
	ids := map[string]uint8{}
	for _, ext := range ctx.HeaderExtensions() {
		ids[ext.URI] = uint8(ext.ID)
	}
	t.extOut.Store(&ids)
	slog.Debug("mirror track bound", "track", t.ID(), "extensions", ids)
	return t.TrackLocalStaticRTP.Bind(ctx)
}

func (t *relayTrack) forward(packet *rtp.Packet, extIn map[uint8]string, level int) error {
	header := packet.Header
	header.Extension = false
	header.ExtensionProfile = 0
	header.Extensions = nil
	out := *t.extOut.Load()
	hasLevel := false
	for _, id := range packet.Header.GetExtensionIDs() {
		uri := extIn[id]
		if !forwardedExtensions[uri] {
			continue
		}
		target, ok := out[uri]
		if !ok {
			continue
		}
		if err := header.SetExtension(target, packet.Header.GetExtension(id)); err != nil {
			return err
		}
		hasLevel = hasLevel || uri == audioLevelURI
	}
	if target, ok := out[audioLevelURI]; ok && !hasLevel && level != noLevel {
		value := byte(level)
		if level < silentDBov {
			value |= 0x80
		}
		if err := header.SetExtension(target, []byte{value}); err != nil {
			return err
		}
	}
	return t.WriteRTP(&rtp.Packet{Header: header, Payload: packet.Payload})
}
