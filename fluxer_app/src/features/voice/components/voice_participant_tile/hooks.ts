// SPDX-License-Identifier: AGPL-3.0-or-later

import {safeReaction} from '@app/features/platform/utils/SafeReaction';
import ContextMenu from '@app/features/ui/state/ContextMenu';
import {isTrackReference, TrackRefContext, type TrackReferenceOrPlaceholder} from '@app/features/voice/call/CallHooks';
import {
	type Participant,
	ParticipantEvent,
	type RemoteTrackPublication,
	type Track,
} from '@app/features/voice/call/CallModel';
import {
	getScreenShareVideoSubscriptionRecoveryKey,
	isScreenShareVideoSubscriptionRecoveryWanted,
	screenShareVideoSubscriptionRecoveryCoordinator,
} from '@app/features/voice/components/voice_participant_tile/ScreenShareVideoSubscriptionRecovery';
import {logger} from '@app/features/voice/components/voice_participant_tile/shared';
import MediaEngine from '@app/features/voice/engine/MediaEngineFacade';
import ScreenSharePublicationMigration from '@app/features/voice/engine/ScreenSharePublicationMigration';
import {useStoreVersion} from '@app/features/voice/engine/Store';
import {
	selectVoiceMediaGraphViewerStreamKeys,
	type VoiceMediaGraphSnapshot,
} from '@app/features/voice/engine/VoiceMediaGraph';
import {
	asVoiceTrackSource,
	isScreenShareAudioPublicationLike,
	VoiceTrackSource,
} from '@app/features/voice/engine/VoiceTrackSource';
import VoiceEngineV2AppSubscriptionAdapter from '@app/features/voice/engine/v2/VoiceEngineV2AppSubscriptionAdapter';
import {
	type ScreenSharePublicationOperation,
	syncScreenSharePublication,
	syncWatchedScreenSharePublications,
} from '@app/features/voice/utils/ScreenShareSubscriptionPolicy';
import {untracked} from 'mobx';
import type React from 'react';
import {useContext, useEffect, useMemo, useRef, useState, useSyncExternalStore} from 'react';

const SCREEN_SHARE_SOURCE = VoiceTrackSource.ScreenShare as Track.Source;
const SCREEN_SHARE_AUDIO_SOURCE = VoiceTrackSource.ScreenShareAudio as Track.Source;
const VOICE_ENGINE_V2_SCREEN_SOURCE = 'screen';
const VIDEO_UNSUBSCRIBE_GRACE_MS = 2000;

export class UnsubscribeGraceGate {
	private timeoutId: ReturnType<typeof setTimeout> | null = null;

	constructor(private readonly graceMs: number) {}

	scheduleDisable(onDisable: () => void): void {
		if (this.timeoutId !== null) return;
		this.timeoutId = setTimeout(() => {
			this.timeoutId = null;
			onDisable();
		}, this.graceMs);
	}

	cancel(): void {
		if (this.timeoutId === null) return;
		clearTimeout(this.timeoutId);
		this.timeoutId = null;
	}
}

interface AutoVideoSubscriptionRequest {
	participantIdentity: string | null;
	trackSid: string | null;
	desired: boolean | null;
}

function createEmptyAutoVideoSubscriptionRequest(): AutoVideoSubscriptionRequest {
	return {participantIdentity: null, trackSid: null, desired: null};
}

export function useEffectiveTrackRef(explicit?: TrackReferenceOrPlaceholder) {
	const ctx = useContext(TrackRefContext as React.Context<TrackReferenceOrPlaceholder | undefined>);
	return (explicit ?? ctx) as TrackReferenceOrPlaceholder | undefined;
}

const subscribeNever = (): (() => void) => () => {};
const readFalse = (): boolean => false;

function hasIntersectionObserver(element: Element | null): boolean {
	const ownerWindow = element?.ownerDocument.defaultView ?? window;
	return typeof ownerWindow.IntersectionObserver !== 'undefined';
}

class IntersectionRef<T extends Element> implements React.RefObject<T | null> {
	private element: T | null = null;
	private listener: (() => void) | null = null;
	private observer: IntersectionObserver | null = null;
	private intersecting = false;

	get current(): T | null {
		return this.element;
	}

	set current(element: T | null) {
		if (element === this.element) return;
		this.element = element;
		this.observe();
	}

	readonly subscribe = (listener: () => void): (() => void) => {
		this.listener = listener;
		this.observe();
		return () => {
			this.listener = null;
			this.observe();
			this.intersecting = false;
		};
	};

	readonly read = (): boolean => !hasIntersectionObserver(this.element) || this.intersecting;

	private observe(): void {
		this.observer?.disconnect();
		this.observer = null;
		const element = this.element;
		const listener = this.listener;
		if (element === null || listener === null || !hasIntersectionObserver(element)) return;
		const ownerWindow = element.ownerDocument.defaultView ?? window;
		this.observer = new ownerWindow.IntersectionObserver(
			(observerEntries) => {
				const intersecting = observerEntries.some((entry) => entry.isIntersecting);
				if (intersecting === this.intersecting) return;
				this.intersecting = intersecting;
				listener();
			},
			{rootMargin: '120px', threshold: [0, 0.1]},
		);
		this.observer.observe(element);
	}
}

export function useIntersection<T extends Element>(enabled: boolean) {
	const [ref] = useState(() => new IntersectionRef<T>());
	const isIntersecting = useSyncExternalStore(
		enabled ? ref.subscribe : subscribeNever,
		enabled ? ref.read : readFalse,
		readFalse,
	);
	return {ref, isIntersecting};
}

function isContextMenuOnElement(element: HTMLElement | null): boolean {
	const target = ContextMenu.contextMenu?.target?.target;
	return target instanceof Node && element !== null && element.contains(target);
}

class TileContextMenuActive {
	constructor(private readonly tileElRef: React.RefObject<HTMLElement | null>) {}

	readonly subscribe = (listener: () => void): (() => void) =>
		safeReaction(() => isContextMenuOnElement(this.tileElRef.current), listener);

	readonly read = (): boolean => untracked(() => isContextMenuOnElement(this.tileElRef.current));
}

export function useTileContextMenuActive(tileElRef: React.RefObject<HTMLElement | null>) {
	const source = useMemo(() => new TileContextMenuActive(tileElRef), [tileElRef]);
	return useSyncExternalStore(source.subscribe, source.read, source.read);
}

type ManagedVideoPublicationRef = React.RefObject<RemoteTrackPublication | null>;

const managedVideoPublicationHolders = new WeakMap<RemoteTrackPublication, Set<ManagedVideoPublicationRef>>();

function holdManagedVideoPublication(
	managedPublicationRef: ManagedVideoPublicationRef,
	publication: RemoteTrackPublication,
): void {
	managedPublicationRef.current = publication;
	let holders = managedVideoPublicationHolders.get(publication);
	if (!holders) {
		holders = new Set();
		managedVideoPublicationHolders.set(publication, holders);
	}
	holders.add(managedPublicationRef);
}

function releaseManagedVideoPublication(
	managedPublicationRef: ManagedVideoPublicationRef,
	publication: RemoteTrackPublication,
): boolean {
	if (managedPublicationRef.current === publication) {
		managedPublicationRef.current = null;
	}
	const holders = managedVideoPublicationHolders.get(publication);
	holders?.delete(managedPublicationRef);
	return Boolean(holders && holders.size > 0);
}

function unsubscribeManagedVideoPublication(
	managedPublicationRef: ManagedVideoPublicationRef,
	publication: RemoteTrackPublication | null,
): void {
	if (!publication) return;
	if (releaseManagedVideoPublication(managedPublicationRef, publication)) return;
	try {
		if (publication.isSubscribed) {
			publication.setSubscribed(false);
		}
	} catch (err) {
		logger.error('setSubscribed(false) failed for managed video publication', err);
	}
}

export function useAutoVideoSubscription(opts: {
	enabled: boolean;
	trackRef: TrackReferenceOrPlaceholder;
	isIntersecting: boolean;
	videoLocallyDisabled: boolean;
	isLocalParticipant: boolean;
	isScreenShare: boolean;
}) {
	const {enabled, trackRef, isIntersecting, videoLocallyDisabled, isLocalParticipant, isScreenShare} = opts;
	const lastRequestedRef = useRef<AutoVideoSubscriptionRequest>(createEmptyAutoVideoSubscriptionRequest());
	const managedPublicationRef = useRef<RemoteTrackPublication | null>(null);
	const graceGateRef = useRef<UnsubscribeGraceGate | null>(null);
	if (graceGateRef.current === null) {
		graceGateRef.current = new UnsubscribeGraceGate(VIDEO_UNSUBSCRIBE_GRACE_MS);
	}
	useEffect(() => {
		const graceGate = graceGateRef.current;
		if (!graceGate) return;
		const unsubscribeManagedPublication = (publication: RemoteTrackPublication | null): void => {
			unsubscribeManagedVideoPublication(managedPublicationRef, publication);
		};
		const reset = (): void => {
			graceGate.cancel();
			unsubscribeManagedPublication(managedPublicationRef.current);
			lastRequestedRef.current = createEmptyAutoVideoSubscriptionRequest();
		};
		if (!enabled || isLocalParticipant || isScreenShare) {
			reset();
			return;
		}
		if (!isTrackReference(trackRef)) {
			reset();
			return;
		}
		const pub = trackRef.publication as RemoteTrackPublication | undefined;
		if (!pub || typeof pub.setSubscribed !== 'function') {
			reset();
			return;
		}
		if (managedPublicationRef.current && managedPublicationRef.current !== pub) {
			graceGate.cancel();
			unsubscribeManagedPublication(managedPublicationRef.current);
		}
		const shouldSubscribe = isIntersecting && !videoLocallyDisabled;
		const trackSid = pub.trackSid ?? null;
		const participantIdentity = trackRef.participant.identity;
		const previousRequest = lastRequestedRef.current;
		const requestChanged =
			previousRequest.trackSid !== trackSid || previousRequest.participantIdentity !== participantIdentity;
		if (requestChanged) {
			lastRequestedRef.current = {participantIdentity, trackSid, desired: null};
		}
		if (pub.isSubscribed === shouldSubscribe) {
			lastRequestedRef.current.desired = shouldSubscribe;
			if (shouldSubscribe) {
				graceGate.cancel();
				holdManagedVideoPublication(managedPublicationRef, pub);
			} else {
				releaseManagedVideoPublication(managedPublicationRef, pub);
			}
			return;
		}
		if (lastRequestedRef.current.desired === shouldSubscribe) return;
		lastRequestedRef.current.desired = shouldSubscribe;
		if (shouldSubscribe || videoLocallyDisabled) {
			graceGate.cancel();
			try {
				pub.setSubscribed(shouldSubscribe);
				if (shouldSubscribe) {
					holdManagedVideoPublication(managedPublicationRef, pub);
				} else {
					releaseManagedVideoPublication(managedPublicationRef, pub);
				}
			} catch (err) {
				logger.error('setSubscribed failed', err);
			}
			return;
		}
		graceGate.scheduleDisable(() => {
			unsubscribeManagedPublication(pub);
		});
	}, [enabled, trackRef, isIntersecting, videoLocallyDisabled, isLocalParticipant, isScreenShare]);
	useEffect(() => {
		return () => {
			graceGateRef.current?.cancel();
			lastRequestedRef.current = createEmptyAutoVideoSubscriptionRequest();
			unsubscribeManagedVideoPublication(managedPublicationRef, managedPublicationRef.current);
		};
	}, []);
}

interface ScreenShareAudioPublicationState {
	publication: RemoteTrackPublication | null;
	hasTrack: boolean;
}

const NO_SCREEN_SHARE_AUDIO_PUBLICATION: ScreenShareAudioPublicationState = Object.freeze({
	publication: null,
	hasTrack: false,
});

const SCREEN_SHARE_AUDIO_PUBLICATION_EVENTS = [
	ParticipantEvent.TrackPublished,
	ParticipantEvent.TrackUnpublished,
	ParticipantEvent.TrackSubscribed,
	ParticipantEvent.TrackUnsubscribed,
	ParticipantEvent.TrackMuted,
	ParticipantEvent.TrackUnmuted,
] as const;

function unsubscribeRemotePublication(publication: RemoteTrackPublication | null, label: string): void {
	syncScreenSharePublication({
		publication,
		label,
		shouldSubscribe: false,
		shouldEnable: false,
		onError: (operation, operationLabel, err) => logger.error(`${operation} failed for ${operationLabel}`, err),
	});
}

function getScreenShareAudioPublication(participant: Participant): RemoteTrackPublication | null {
	const direct = participant.getTrackPublication(SCREEN_SHARE_AUDIO_SOURCE) as RemoteTrackPublication | undefined;
	if (direct) return direct;
	for (const publication of participant.audioTrackPublications.values()) {
		if (isScreenShareAudioPublicationLike(publication)) {
			return publication as RemoteTrackPublication;
		}
	}
	return null;
}

class ScreenShareAudioPublicationSource {
	private state = NO_SCREEN_SHARE_AUDIO_PUBLICATION;

	constructor(private readonly participant: Participant) {}

	readonly subscribe = (listener: () => void): (() => void) => {
		const update = () => {
			const previous = this.state;
			const next = this.read();
			logger.debug('Resolved screen share audio publication', {
				participantIdentity: this.participant.identity,
				trackSid: next.publication?.trackSid ?? null,
				hasTrack: next.hasTrack,
				isSubscribed: next.publication?.isSubscribed ?? null,
				source: next.publication?.source ?? null,
				trackName: next.publication?.trackName ?? null,
			});
			if (next !== previous) listener();
		};
		for (const event of SCREEN_SHARE_AUDIO_PUBLICATION_EVENTS) this.participant.on(event, update);
		return () => {
			for (const event of SCREEN_SHARE_AUDIO_PUBLICATION_EVENTS) this.participant.off(event, update);
		};
	};

	readonly read = (): ScreenShareAudioPublicationState => {
		const publication = getScreenShareAudioPublication(this.participant);
		const hasTrack = Boolean(publication?.track);
		if (publication === this.state.publication && hasTrack === this.state.hasTrack) return this.state;
		this.state = publication === null ? NO_SCREEN_SHARE_AUDIO_PUBLICATION : {publication, hasTrack};
		return this.state;
	};
}

const readNoScreenShareAudioPublication = (): ScreenShareAudioPublicationState => NO_SCREEN_SHARE_AUDIO_PUBLICATION;

export function useScreenShareAudioPublication(
	participant: Participant,
	enabled: boolean,
): ScreenShareAudioPublicationState {
	const source = useMemo(() => new ScreenShareAudioPublicationSource(participant), [participant]);
	return useSyncExternalStore(
		enabled ? source.subscribe : subscribeNever,
		enabled ? source.read : readNoScreenShareAudioPublication,
		readNoScreenShareAudioPublication,
	);
}

export function useScreenshareWatchSubscription(opts: {
	isScreenShare: boolean;
	trackRef: TrackReferenceOrPlaceholder;
	userWantsToWatch: boolean;
	videoLocallyDisabled: boolean;
	isOwnScreenShare: boolean;
	audioEnabled: boolean;
	audioPublication?: RemoteTrackPublication | null;
	streamKey?: string;
	onVideoSubscriptionError?: (operation: ScreenSharePublicationOperation, label: string, error: unknown) => void;
	getGraphSnapshot: () => VoiceMediaGraphSnapshot;
}) {
	const {
		isScreenShare,
		trackRef,
		userWantsToWatch,
		videoLocallyDisabled,
		isOwnScreenShare,
		audioEnabled,
		audioPublication,
		streamKey,
		onVideoSubscriptionError,
		getGraphSnapshot,
	} = opts;
	const streamKeyRef = useRef(streamKey);
	streamKeyRef.current = streamKey;
	const getGraphSnapshotRef = useRef(getGraphSnapshot);
	getGraphSnapshotRef.current = getGraphSnapshot;
	useStoreVersion(ScreenSharePublicationMigration);
	const screenSharePublicationMigrationVersion = ScreenSharePublicationMigration.version;
	const publication = useMemo(() => {
		if (asVoiceTrackSource(trackRef.source) !== VoiceTrackSource.ScreenShare) return undefined;
		if (isTrackReference(trackRef)) return trackRef.publication as RemoteTrackPublication | undefined;
		return (
			ScreenSharePublicationMigration.selectScreenSharePublication(trackRef.participant) ??
			(trackRef.participant.getTrackPublication(SCREEN_SHARE_SOURCE) as RemoteTrackPublication | undefined)
		);
	}, [trackRef, screenSharePublicationMigrationVersion]);
	const publicationTrackSid = publication?.trackSid ?? null;
	const participantIdentity = trackRef.participant?.identity ?? null;
	const previousPublicationRef = useRef<RemoteTrackPublication | null>(null);
	const previousTrackSidRef = useRef<string | null>(null);
	const managedScreenShareParticipantIdentityRef = useRef<string | null>(null);
	const audioTrackSid = audioPublication?.trackSid ?? null;
	const previousAudioPublicationRef = useRef<RemoteTrackPublication | null>(null);
	const previousAudioTrackSidRef = useRef<string | null>(null);
	useEffect(() => {
		const previousParticipantIdentity = managedScreenShareParticipantIdentityRef.current;
		const shouldManageSubscription =
			isScreenShare && !isOwnScreenShare && userWantsToWatch && !videoLocallyDisabled && participantIdentity != null;
		if (!shouldManageSubscription) {
			if (previousParticipantIdentity) {
				MediaEngine.voiceEngineV2Controller.unwatchStream({
					participantIdentity: previousParticipantIdentity,
					source: VOICE_ENGINE_V2_SCREEN_SOURCE,
				});
				managedScreenShareParticipantIdentityRef.current = null;
			}
			return;
		}
		if (previousParticipantIdentity && previousParticipantIdentity !== participantIdentity) {
			MediaEngine.voiceEngineV2Controller.unwatchStream({
				participantIdentity: previousParticipantIdentity,
				source: VOICE_ENGINE_V2_SCREEN_SOURCE,
			});
		}
		MediaEngine.voiceEngineV2Controller.watchStream({
			participantIdentity,
			source: VOICE_ENGINE_V2_SCREEN_SOURCE,
			trackSid: publicationTrackSid,
			quality: 'high',
			enabled: true,
		});
		managedScreenShareParticipantIdentityRef.current = participantIdentity;
	}, [
		isScreenShare,
		isOwnScreenShare,
		userWantsToWatch,
		videoLocallyDisabled,
		participantIdentity,
		publicationTrackSid,
	]);
	useEffect(() => {
		const pub = publication;
		if (!isScreenShare || isOwnScreenShare || !pub) {
			unsubscribeRemotePublication(previousPublicationRef.current, 'previous screen share publication');
			previousPublicationRef.current = null;
			previousTrackSidRef.current = null;
			return;
		}
		if (previousTrackSidRef.current && previousTrackSidRef.current !== publicationTrackSid) {
			unsubscribeRemotePublication(previousPublicationRef.current, 'previous screen share publication');
		}
		previousPublicationRef.current = pub;
		previousTrackSidRef.current = publicationTrackSid;
	}, [isScreenShare, publication, publicationTrackSid, isOwnScreenShare]);
	useEffect(() => {
		const pub = publication;
		if (!isScreenShare || isOwnScreenShare || !userWantsToWatch || videoLocallyDisabled || !pub) return;
		const recoveryKey = getScreenShareVideoSubscriptionRecoveryKey({
			trackSid: publicationTrackSid,
			streamKey,
			participantIdentity,
		});
		if (!recoveryKey) return;
		return screenShareVideoSubscriptionRecoveryCoordinator.acquire({
			key: recoveryKey,
			publication: pub,
			streamKey,
			participantIdentity,
			isStillWanted: () =>
				isScreenShareVideoSubscriptionRecoveryWanted(getGraphSnapshotRef.current(), streamKeyRef.current),
			onRetry: (retry) => {
				logger.warn('Retrying stalled screen share video subscription', retry);
			},
			recover: () => {
				if (participantIdentity == null) return;
				VoiceEngineV2AppSubscriptionAdapter.reattachScreenShareAfterPublish(participantIdentity);
			},
			onError: (operation, label, err) => {
				logger.error(`${operation} failed for ${label}`, err);
				onVideoSubscriptionError?.(operation, label, err);
			},
		});
	}, [
		isScreenShare,
		isOwnScreenShare,
		publication,
		publicationTrackSid,
		participantIdentity,
		streamKey,
		userWantsToWatch,
		videoLocallyDisabled,
		onVideoSubscriptionError,
	]);
	useEffect(() => {
		const pub = audioPublication;
		if (!isScreenShare || isOwnScreenShare || !pub) {
			unsubscribeRemotePublication(previousAudioPublicationRef.current, 'previous screen share audio publication');
			previousAudioPublicationRef.current = null;
			previousAudioTrackSidRef.current = null;
			return;
		}
		const shouldSubscribe = userWantsToWatch;
		logger.debug('Evaluating screen share audio subscription', {
			participantIdentity: trackRef.participant?.identity,
			trackSid: audioTrackSid,
			shouldSubscribe,
			audioEnabled,
			isSubscribed: pub.isSubscribed,
			hasTrack: Boolean(pub.track),
		});
		if (previousAudioTrackSidRef.current && previousAudioTrackSidRef.current !== audioTrackSid) {
			unsubscribeRemotePublication(previousAudioPublicationRef.current, 'previous screen share audio publication');
		}
		previousAudioPublicationRef.current = pub;
		previousAudioTrackSidRef.current = audioTrackSid;
		syncWatchedScreenSharePublications({
			isScreenShare,
			isOwnScreenShare,
			userWantsToWatch,
			videoLocallyDisabled,
			audioEnabled,
			videoPublication: null,
			audioPublication: pub,
			onError: (operation, label, err) => logger.error(`${operation} failed for ${label}`, err),
		});
	}, [
		isScreenShare,
		isOwnScreenShare,
		audioPublication,
		audioTrackSid,
		userWantsToWatch,
		audioEnabled,
		videoLocallyDisabled,
		trackRef.participant?.identity,
	]);
	useEffect(() => {
		return () => {
			const currentStreamKey = streamKeyRef.current;
			const stillWatching =
				currentStreamKey != null &&
				selectVoiceMediaGraphViewerStreamKeys(getGraphSnapshotRef.current()).includes(currentStreamKey);
			if (stillWatching) {
				logger.debug('Preserving screen share subscriptions for PiP transition', {streamKey: currentStreamKey});
				previousPublicationRef.current = null;
				previousTrackSidRef.current = null;
				managedScreenShareParticipantIdentityRef.current = null;
				previousAudioPublicationRef.current = null;
				previousAudioTrackSidRef.current = null;
				return;
			}
			const managedParticipantIdentity = managedScreenShareParticipantIdentityRef.current;
			if (managedParticipantIdentity) {
				MediaEngine.voiceEngineV2Controller.unwatchStream({
					participantIdentity: managedParticipantIdentity,
					source: VOICE_ENGINE_V2_SCREEN_SOURCE,
				});
			}
			unsubscribeRemotePublication(previousPublicationRef.current, 'screen share publication cleanup');
			unsubscribeRemotePublication(previousAudioPublicationRef.current, 'screen share audio publication cleanup');
			previousPublicationRef.current = null;
			previousTrackSidRef.current = null;
			managedScreenShareParticipantIdentityRef.current = null;
			previousAudioPublicationRef.current = null;
			previousAudioTrackSidRef.current = null;
		};
	}, []);
}
