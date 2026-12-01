// SPDX-License-Identifier: AGPL-3.0-or-later

package main

import (
	"log/slog"
	"sync"
	"sync/atomic"

	"github.com/pion/interceptor"
	"github.com/pion/rtcp"
	"github.com/pion/rtp"
	"github.com/pion/webrtc/v4"
)

const audioLevelURI = "urn:ietf:params:rtp-hdrext:ssrc-audio-level"

const silentDBov = 127

const noLevel = -1

var forwardedExtensions = map[string]bool{
	audioLevelURI:                true,
	"urn:3gpp:video-orientation": true,
}

var keyframeRoutes sync.Map

type relayTrack struct {
	*webrtc.TrackLocalStaticRTP
	src    *source
	extOut atomic.Pointer[map[string]uint8]
}

func newRelayTrack(src *source) (*relayTrack, error) {
	local, err := webrtc.NewTrackLocalStaticRTP(src.track.Codec().RTPCodecCapability, src.sid, src.user)
	if err != nil {
		return nil, err
	}
	track := &relayTrack{TrackLocalStaticRTP: local, src: src}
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
	keyframeRoutes.Store(ctx.SSRC(), t)
	slog.Debug("mirror track bound", "track", t.ID(), "extensions", ids)
	return t.TrackLocalStaticRTP.Bind(ctx)
}

func (t *relayTrack) Unbind(ctx webrtc.TrackLocalContext) error {
	keyframeRoutes.CompareAndDelete(ctx.SSRC(), t)
	return t.TrackLocalStaticRTP.Unbind(ctx)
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

type keyframeInterceptorFactory struct{}

func (keyframeInterceptorFactory) NewInterceptor(string) (interceptor.Interceptor, error) {
	return &keyframeInterceptor{}, nil
}

type keyframeInterceptor struct {
	interceptor.NoOp
}

func (*keyframeInterceptor) BindRTCPReader(reader interceptor.RTCPReader) interceptor.RTCPReader {
	return interceptor.RTCPReaderFunc(func(b []byte, attrs interceptor.Attributes) (int, interceptor.Attributes, error) {
		n, attrs, err := reader.Read(b, attrs)
		if err != nil {
			return n, attrs, err
		}
		if attrs == nil {
			attrs = interceptor.Attributes{}
		}
		packets, parseErr := attrs.GetRTCPPackets(b[:n])
		if parseErr != nil {
			return n, attrs, nil
		}
		for _, packet := range packets {
			switch feedback := packet.(type) {
			case *rtcp.PictureLossIndication:
				routeKeyframeRequest(feedback.MediaSSRC)
			case *rtcp.FullIntraRequest:
				for _, entry := range feedback.FIR {
					routeKeyframeRequest(entry.SSRC)
				}
			}
		}
		return n, attrs, nil
	})
}

func routeKeyframeRequest(ssrc uint32) {
	if found, ok := keyframeRoutes.Load(webrtc.SSRC(ssrc)); ok {
		found.(*relayTrack).src.requestKeyframe("pli")
	}
}
