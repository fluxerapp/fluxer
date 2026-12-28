---
# SPDX-License-Identifier: AGPL-3.0-or-later
title: Voice compatibility
description: Which clients can join calls on LiveKit and on the Fluxer voice server, and which voice and video features work on each.
draft: true
---

Fluxer runs voice on two backends, LiveKit and the Fluxer voice server. While the instance setting `fluxer_voice.enabled` is true, a call runs on the Fluxer voice server when its community is enrolled or when Fluxer picked the call, and every other call runs on LiveKit as it does today. Enrollment covers a whole community or a whole call, never a single channel.

A client that can't join a call on the Fluxer voice server is refused with a clear error before any media flows. Each table gives the LiveKit value first and the Fluxer voice server value second. A cell that hasn't been confirmed on real devices is marked as not yet checked.

## Who can join

| Client | LiveKit | Fluxer voice server | What you see when refused |
| --- | --- | --- | --- |
| Desktop app on Windows 10 and 11 | yes | yes | |
| Desktop app on macOS 13 and later | yes | yes | |
| Desktop app on Linux, with X11, Wayland or Flatpak | yes | yes | |
| Desktop app with a shell older than Chromium 152 | yes | refused | "Update the desktop app to join this call." |
| Chrome, Edge, Brave and Opera on desktop, version 100 and later | yes | yes | |
| Firefox 132 and later on desktop | yes | yes | |
| Firefox older than 132, including ESR 115 on older Windows and macOS | yes | refused | "This browser can't join this call. Try a current version of Chrome, Edge, Firefox or Safari." |
| Safari on macOS 26.4 and later | yes | yes | |
| Safari on macOS older than 26.4 | yes | refused, because WebTransport needs macOS 26.4, not yet checked for Safari 27 on macOS Sequoia | "Safari needs macOS or iOS 26.4 or later to join this call." |
| Any browser on iPhone and iPad with iOS or iPadOS 26.4 and later | yes | yes | |
| Any browser on iPhone and iPad with an older iOS or iPadOS | yes | refused | "Safari needs macOS or iOS 26.4 or later to join this call." |
| Android Chrome | yes | yes | |
| Samsung Internet | yes | not yet checked, expected to match Android Chrome | |
| Android WebView and in-app browsers | yes | not yet checked, a browser without WebCodecs is refused, and the host app must allow the microphone and camera | "This browser can't join this call. Try a current version of Chrome, Edge, Firefox or Safari." |
| Firefox for Android | yes | refused | "Firefox for Android can't join this call yet. Try Chrome or the desktop app." |
| Fluxer apps for iOS and Android, and Fluxer "Oxygen" | yes | refused | "This call uses Fluxer's new voice system, which isn't available in the mobile app yet." Older versions of these apps show "This client must be updated before joining this encrypted call." An update doesn't fix it, because these apps can't join calls on the Fluxer voice server. |
| Old versions of the web app or desktop app that are still open | yes | refused | On the Fluxer voice server, these show "This voice channel uses end-to-end encryption, and this browser can't join encrypted calls." Reloading the page or restarting the desktop app fixes it. |
| Bots and third-party clients | partial, features are up to the bot library | yes, when the library sends `fluxer_voice: true` and implements the Fluxer voice connection with QUIC and DAVE v2, and refused otherwise | A [Gateway Error](/gateway/opcodes-and-close-codes/#gateway-error) with `VOICE_E2EE_REQUIRED` when the join doesn't send `fluxer_voice: true` |
| Self-hosted instance over HTTPS | yes | no, self-hosted instances use LiveKit until the self-host preview | |
| Self-hosted instance opened over `http:` on a local network | partial, listen only, because browsers allow the microphone and camera only on secure origins | no, self-hosted instances use LiveKit until the self-host preview, and from then on an `http:` origin is refused | |
| Any client that can join, on a network that blocks UDP | yes, over TCP port 7881 or TURN over TLS on port 443 | fails with a clear error | "Your network blocks the connection voice needs (UDP)." |
| Any client that can join, when no Fluxer voice server is available for the call | not affected | refused | A [Gateway Error](/gateway/opcodes-and-close-codes/#gateway-error) with `VOICE_ENGINE_UNAVAILABLE`, after any refusal above |

## Features by client

These tables cover the clients that can join. Rows for the desktop app describe what every desktop app user gets on the Fluxer voice server.

### Calls

| Feature | LiveKit | Fluxer voice server |
| --- | --- | --- |
| Join and leave | yes | yes |
| Reconnect after a network drop | yes | yes |
| Change the region during a call | yes, media keeps flowing | partial, a region change reconnects the call. A region without a Fluxer voice server uses the nearest region that has one, and the voice panel shows the region in use. |
| Moderator moves, kicks and disconnects | yes | yes, and a move between LiveKit and the Fluxer voice server reconnects |
| Several connections per user | yes, up to `voice_connection_limit`, 5 by default | yes, up to `voice_connection_limit`, 5 by default |
| Room size | yes, up to `user_limit` (0 is no limit), and up to 25 people while anyone has a camera on | yes, up to the limit each host measures from its memory and cores, and about 3,000 members in one encryption group, not yet checked. `user_limit` and `voice_connection_limit` still apply. The limit of 25 people while anyone has a camera on doesn't apply, and video quality drops instead as more cameras come on. The connection past the limit gets the usual "This voice channel is at its user limit. Try again later or join a different channel." |
| Ringing for DM calls | yes | partial, ringing works as on LiveKit. A DM call uses the Fluxer voice server only when Fluxer picked it, and switching from one DM call to another is a fresh join. |
| Group DM calls | yes, up to 50 members | yes, Fluxer can pick a group DM call of any size |
| Peer-to-peer calls | yes, a direct connection between up to 4 people | a call that asks for peer-to-peer runs end-to-end encrypted on the Fluxer voice server when `fluxer_voice.scope_p2p` is on and the call is picked, and stays peer-to-peer otherwise. Channels with `rtc_p2p` run on it only as a direct mesh of up to 4 people on the desktop app while `fluxer_voice.direct_mesh` is on |

### Audio

| Feature | LiveKit | Fluxer voice server |
| --- | --- | --- |
| Microphone | yes | yes |
| Mute and deafen yourself | yes | yes |
| Moderator mute and deafen | yes | yes |
| Voice activity with the sensitivity slider | yes | yes |
| Microphones and speakers at 44.1 kHz | yes | partial, audio is resampled to 48 kHz, and 44.1 kHz speakers and the Firefox microphone are still being tested |
| Noise suppression with DeepFilterNet | yes | yes, as the Enhanced mode, not yet checked |
| Browser noise suppression and the other noise suppression choices | yes | partial, three modes, Off, Standard (RNNoise) and Enhanced (DeepFilterNet). Browser noise suppression is off, and the other choices use Standard, not yet checked. |
| Echo cancellation | yes, from the browser or the desktop app | yes, from Fluxer's own audio processing with browser echo cancellation off, not yet checked |
| Automatic gain control | yes, from the browser or the desktop app | yes, from Fluxer's own audio processing, which leaves the system microphone level alone, not yet checked |

#### Push to talk in the app

| Client | LiveKit | Fluxer voice server |
| --- | --- | --- |
| Desktop app | yes | yes |
| Desktop browsers | yes | yes |
| iPhone and iPad | partial, needs a keyboard | partial, needs a keyboard, not yet checked |
| Android Chrome | partial, needs a keyboard | partial, needs a keyboard, not yet checked |

#### Push to talk in the background

| Client | LiveKit | Fluxer voice server |
| --- | --- | --- |
| Desktop app | yes | yes |
| Desktop browsers | partial, only while the tab is focused | partial, only while the tab is focused |
| iPhone and iPad | no | no, phones have no keyboard shortcut for it, not yet checked |
| Android Chrome | no | no, phones have no keyboard shortcut for it, not yet checked |

### Devices and sounds

| Feature | LiveKit | Fluxer voice server |
| --- | --- | --- |
| Follow the system default device | yes | yes |
| Per-user volume | yes, up to 200% | yes, up to 800%, with a pan slider |
| Speaking indicators | yes | yes |
| Soundboard | yes | yes |
| Entrance sounds | yes, through the soundboard | yes, through the soundboard |
| Voice effects | no | no |

#### Choose a microphone

| Client | LiveKit | Fluxer voice server |
| --- | --- | --- |
| Desktop app | yes | yes |
| Desktop browsers | yes | yes |
| iPhone and iPad | partial, the OS picks the microphone | partial, the OS picks the microphone, not yet checked |
| Android Chrome | partial, the OS picks the microphone | partial, the OS picks the microphone, not yet checked |

#### Choose a speaker

| Client | LiveKit | Fluxer voice server |
| --- | --- | --- |
| Desktop app | yes | yes |
| Chrome, Edge, Brave and Opera | yes | yes |
| Firefox | yes | yes |
| Safari on macOS | no, Fluxer has no speaker picker in Safari | no, Fluxer has no speaker picker in Safari |
| iPhone and iPad | partial, the OS routes the sound | partial, the OS routes the sound, not yet checked |
| Android Chrome | partial, a speaker picker can appear, and the OS routes the sound | partial, a speaker picker can appear, and routing to a speaker or Bluetooth device is not yet checked |

### Video and screen share

| Feature | LiveKit | Fluxer voice server |
| --- | --- | --- |
| Camera | yes | yes |
| Camera quality layers for viewers | yes | yes |
| Game capture | no | no |
| Watching streams and stream previews | yes, not end-to-end encrypted, can be turned off per user and per stream | yes, not end-to-end encrypted, can be turned off per user and per stream, as on LiveKit |

#### Camera effects and backgrounds

| Client | LiveKit | Fluxer voice server |
| --- | --- | --- |
| Desktop app | yes | yes |
| Chrome, Edge, Brave and Opera | yes | yes |
| Firefox | yes | partial, not yet checked |
| Safari on macOS | yes | partial, not yet checked |
| iPhone and iPad | partial, where the browser can run the effects | partial, not yet checked |
| Android Chrome | partial, where the browser can run the effects | partial, not yet checked |

#### Screen share

| Client | LiveKit | Fluxer voice server |
| --- | --- | --- |
| Desktop app | yes, up to 4K with Plutonium and up to the instance bitrate limit, 9 Mbps by default | yes, up to 50 Mbps and 4K with Plutonium |
| Desktop browsers | yes, up to 4K with Plutonium and up to the instance bitrate limit, 9 Mbps by default | yes, up to 50 Mbps and 4K with Plutonium |
| iPhone and iPad | partial, depends on Safari for iOS 27 | not yet checked |
| Android Chrome | no, Android browsers can't share the screen | no, Android browsers can't share the screen |

#### Screen share audio

| Client | LiveKit | Fluxer voice server |
| --- | --- | --- |
| Desktop app on Windows, macOS and Linux | yes, the choices depend on the OS | yes, the choices depend on the OS |
| Desktop app on Arm | yes, the choices depend on the OS | yes, the choices depend on the OS, not yet checked on Arm |
| Chrome, Edge, Brave and Opera | partial, tab audio, and system audio where the OS allows it | partial, tab audio, and system audio where the OS allows it |
| Firefox | no | no |
| Safari on macOS | no | no |
| iPhone and iPad | no | no |
| Android Chrome | no | no |

#### Audio from one app

| Client | LiveKit | Fluxer voice server |
| --- | --- | --- |
| Desktop app | yes | yes, not yet checked on Windows 10 |
| Every browser | no | no |

#### Pop-out windows and picture in picture

| Client | LiveKit | Fluxer voice server |
| --- | --- | --- |
| Desktop app | yes, pop-out windows and picture in picture | partial, pop-out windows stay hidden until they pass testing |
| Every browser | partial, picture in picture inside the app only | partial, picture in picture inside the app only |

### Codecs and quality

| Feature | LiveKit | Fluxer voice server |
| --- | --- | --- |
| VP8 | yes | yes |
| VP9 | yes | yes |
| Opus redundancy (RED) | yes | yes |
| Opus deep redundancy (DRED) | no | no |
| Video quality for free accounts and Plutonium | yes, without Plutonium, screen share at 720p and 30 fps and camera at 720p. With Plutonium, screen share up to 4K at 120 fps and camera up to 1080p. | yes, the same tiers, enforced by the server. 120 fps is offered only where the encoder can keep up. With H.264 or VP8, 4K goes up to 60 fps and 1440p up to 120 fps, and 4K at 120 fps needs VP9, AV1 or hardware H.265 and an encoder that reports it can keep up, not yet checked. |
| Bitrate | yes, channel audio up to 384 kbps, and screen share up to the instance limit, 9 Mbps by default and 50 Mbps at most | yes, the same audio range, and screen share up to 50 Mbps with Plutonium whatever the instance limit is, or up to the instance limit without it |
| Quality lowered during a call | no, quality only follows your connection | yes, the voice server can lower quality during a call because of your plan, the channel's or the community's settings, Fluxer staff or a busy voice server, and raises it again when the limit ends. The app shows why, and Quality in the voice connection details shows what you may send and what you send |

#### AV1

| Client | LiveKit | Fluxer voice server |
| --- | --- | --- |
| Desktop app on Windows, macOS and Linux | yes | yes |
| Desktop app on Arm | yes | yes, not yet checked on Arm |
| Chrome, Edge, Brave and Opera | yes | yes |
| Firefox | partial, depends on the device | yes |
| Safari on macOS | partial, depends on the device | no, Safari doesn't offer AV1 encoding to web apps |
| iPhone and iPad | partial, depends on the device | no, Safari doesn't offer AV1 encoding to web apps |
| Android Chrome | partial, depends on the device | partial, only on arm64 and x64 devices |

#### H.264

| Client | LiveKit | Fluxer voice server |
| --- | --- | --- |
| Desktop app on Windows, macOS and Linux | yes | yes, and software encoding is capped at 720p and 30 fps |
| Desktop app on Arm | yes | yes, not yet checked on Arm |
| Chrome, Edge, Brave and Opera | yes | yes, and software encoding is capped at 720p and 30 fps |
| Firefox | yes | partial, uses the system encoder, and Linux needs FFmpeg or OpenH264 installed |
| Safari on macOS | yes | yes |
| iPhone and iPad | yes | yes |
| Android Chrome | yes | yes |

#### H.265

| Client | LiveKit | Fluxer voice server |
| --- | --- | --- |
| Desktop app on Windows, macOS and Linux | partial, needs a hardware encoder | partial, needs a hardware encoder on Windows or macOS, and Linux can't send it |
| Desktop app on Arm | partial, needs a hardware encoder | partial, not yet checked on Arm |
| Chrome, Brave and Opera | partial, needs a hardware encoder | partial, needs a hardware encoder |
| Edge | no, Edge doesn't send H.265 over WebRTC | partial, not yet checked |
| Firefox | no | no |
| Safari on macOS | partial, depends on the device | partial, depends on the device |
| iPhone and iPad | partial, depends on the device | partial, depends on the device |
| Android Chrome | partial, needs a hardware encoder | partial, needs a hardware encoder |

### Stages

A stage in a community enrolled on the Fluxer voice server runs there too, for every speaker and listener. Stages aren't end-to-end encrypted on either backend.

| Feature | LiveKit | Fluxer voice server |
| --- | --- | --- |
| Join as a listener | yes, with no microphone prompt | yes, with no microphone prompt and nothing sent from the device |
| Become a speaker after an invite or an approved request | yes, a listener in an audience shard reconnects | yes, on the same connection with no reconnect, muted until you unmute |
| Move a speaker back to the audience | yes | yes, on the same connection. The microphone, camera and screen share stop at once |
| Speaker camera and screen share | yes, while the stage has at most 300 people | yes, at any audience size. Each listener gets the speakers it shows, at the quality its device and network can take |
| Audience and speaker size | up to 100,000 people and 50 speakers | no fixed limit, the audience spreads over more voice servers as it grows, not yet checked |
| End-to-end encryption | no | no, media is encrypted between each client and the voice server, and there are no privacy or verification codes in a stage |
| Clients that are refused | none | the same clients as in a voice channel, with the same errors |

### Security and diagnostics

| Feature | LiveKit | Fluxer voice server |
| --- | --- | --- |
| End-to-end encryption, with DAVE on the Fluxer voice server | partial, only in communities with voice encryption on, off on fluxer.com, and the server has the key | yes, on every call, the server can't read the media, and each stream has its own privacy code |
| Privacy and verification codes | no | yes, a call privacy code, a privacy code for each stream and a 45-digit verification code for each member, with no warning when keys change |
| Stats and diagnostics | yes, stats for nerds, a connection quality icon and diagnostics you can copy | partial, a compact stats block and diagnostics you can copy without IP addresses, with no connection quality rating and no per-track rows |
