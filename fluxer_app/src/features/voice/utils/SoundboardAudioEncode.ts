// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	SOUNDBOARD_SOUND_CONTENT_TYPES,
	SOUNDBOARD_SOUND_MAX_BYTES,
	SOUNDBOARD_SOUND_MAX_DURATION_MS,
} from '@fluxer/constants/src/SoundboardConstants';

const OPUS_SAMPLE_RATE_HZ = 48_000;
const OPUS_CHANNELS = 1;

export async function canEncodeSoundboardOpus(): Promise<boolean> {
	try {
		const {canEncodeAudio, QUALITY_HIGH} = await import('mediabunny');
		return await canEncodeAudio('opus', {
			numberOfChannels: OPUS_CHANNELS,
			sampleRate: OPUS_SAMPLE_RATE_HZ,
			quality: QUALITY_HIGH,
		});
	} catch {
		return false;
	}
}

async function renderSelection(buffer: AudioBuffer, startSeconds: number, endSeconds: number): Promise<AudioBuffer> {
	const durationSeconds = Math.max(0, endSeconds - startSeconds);
	const offline = new OfflineAudioContext({
		numberOfChannels: OPUS_CHANNELS,
		length: Math.max(1, Math.round(durationSeconds * OPUS_SAMPLE_RATE_HZ)),
		sampleRate: OPUS_SAMPLE_RATE_HZ,
	});
	const source = offline.createBufferSource();
	source.buffer = buffer;
	source.connect(offline.destination);
	source.start(0, startSeconds, durationSeconds);
	return offline.startRendering();
}

export async function encodeSoundboardOggOpus(
	buffer: AudioBuffer,
	startSeconds: number,
	endSeconds: number,
): Promise<Blob> {
	const {AudioBufferSource, BufferTarget, OggOutputFormat, Output, QUALITY_HIGH} = await import('mediabunny');
	const selection = await renderSelection(buffer, startSeconds, endSeconds);
	const output = new Output({format: new OggOutputFormat(), target: new BufferTarget()});
	const source = new AudioBufferSource({codec: 'opus', quality: QUALITY_HIGH});
	output.addAudioTrack(source);
	await output.start();
	await source.add(selection);
	source.close();
	await output.finalize();
	const bytes = output.target.buffer;
	if (bytes === null) throw new Error('Ogg Opus output was not finalized');
	return new Blob([bytes], {type: SOUNDBOARD_SOUND_CONTENT_TYPES.ogg});
}

export function isUploadableSoundboardFile(file: File, durationSeconds: number): boolean {
	const type = file.type.toLowerCase();
	const name = file.name.toLowerCase();
	const isMp3 = type === 'audio/mpeg' || type === 'audio/mp3' || name.endsWith('.mp3');
	const isOgg = type === 'audio/ogg' || type === 'audio/opus' || name.endsWith('.ogg') || name.endsWith('.opus');
	return (
		(isMp3 || isOgg) &&
		file.size <= SOUNDBOARD_SOUND_MAX_BYTES &&
		durationSeconds * 1000 <= SOUNDBOARD_SOUND_MAX_DURATION_MS
	);
}
