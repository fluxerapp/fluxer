// SPDX-License-Identifier: AGPL-3.0-or-later

export type StreamAudioSubstitution = {readonly ok: true} | {readonly ok: false; readonly error: unknown};

export async function substituteStreamAudio<Handle extends {readonly track: MediaStreamTrack}>(
	stream: MediaStream,
	open: () => Promise<Handle>,
	commit: (handle: Handle) => void,
	release: (handle: Handle | null) => Promise<void>,
): Promise<StreamAudioSubstitution> {
	let handle: Handle | null = null;
	try {
		handle = await open();
		removeStreamAudio(stream);
		stream.addTrack(handle.track);
		commit(handle);
		return {ok: true};
	} catch (error) {
		await release(handle);
		removeStreamAudio(stream);
		return {ok: false, error};
	}
}

function removeStreamAudio(stream: MediaStream): void {
	for (const track of stream.getAudioTracks()) {
		stream.removeTrack(track);
		try {
			track.stop();
		} catch {}
	}
}
