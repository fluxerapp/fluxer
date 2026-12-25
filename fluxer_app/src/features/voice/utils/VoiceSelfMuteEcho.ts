// SPDX-License-Identifier: AGPL-3.0-or-later

export function adoptedEchoSelfMute({
	echoed,
	forced,
	held,
	fluxerVoice,
}: {
	echoed: boolean;
	forced: boolean;
	held: boolean;
	fluxerVoice: boolean;
}): boolean | undefined {
	if (held || (fluxerVoice && echoed && forced)) return undefined;
	return echoed;
}

export function seededSelfMute({
	server,
	forced,
	held,
	speakDenied,
	local,
	fluxerVoice,
}: {
	server: boolean | undefined;
	forced: boolean;
	held: boolean;
	speakDenied: boolean;
	local: boolean;
	fluxerVoice: boolean;
}): boolean {
	if (server === undefined) return local;
	return (
		adoptedEchoSelfMute({echoed: server, forced, held: held || (fluxerVoice && speakDenied), fluxerVoice}) ?? local
	);
}
