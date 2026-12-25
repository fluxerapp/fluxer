// SPDX-License-Identifier: AGPL-3.0-or-later

const DEV_JS_NAME = 'assets/[name].js';
const PRODUCTION_JS_NAME = 'assets/[contenthash:16].js';
const PRODUCTION_WORKER_JS_NAME = 'assets/[contenthash:16].worker.js';
const PRODUCTION_VOICE_WORKER_JS_NAME = 'assets/[contenthash:16].voice.worker.js';

function getChunkRuntimeNames(runtime) {
	if (runtime == null) {
		return [];
	}
	if (typeof runtime === 'string') {
		return [runtime];
	}
	if (typeof runtime[Symbol.iterator] === 'function') {
		return [...runtime].filter((name) => typeof name === 'string');
	}
	return [];
}

function getRuntimeNames(pathData) {
	return [...getChunkRuntimeNames(pathData.runtime), ...getChunkRuntimeNames(pathData.chunk?.runtime)];
}

function getChunkPathNames(pathData) {
	const chunkName = pathData.chunk?.name;
	return [...(typeof chunkName === 'string' ? [chunkName] : []), ...getRuntimeNames(pathData)];
}

function isVoiceWorkerName(name) {
	return name.startsWith('fluxer-voice-') && name.endsWith('.worker');
}

export function isWorkerPath(pathData) {
	return getChunkPathNames(pathData).some((name) => name.endsWith('.worker'));
}

export function isVoiceWorkerPath(pathData) {
	const chunkName = pathData.chunk?.name;
	if (typeof chunkName === 'string' && isVoiceWorkerName(chunkName)) {
		return true;
	}
	const runtimeNames = getRuntimeNames(pathData);
	return runtimeNames.length > 0 && runtimeNames.every(isVoiceWorkerName);
}

export function createJsFilename({isProduction}) {
	return (pathData) => {
		if (pathData.chunk?.name === 'sw') {
			return 'sw.js';
		}
		if (!isProduction) {
			return DEV_JS_NAME;
		}
		if (isVoiceWorkerPath(pathData)) {
			return PRODUCTION_VOICE_WORKER_JS_NAME;
		}
		return isWorkerPath(pathData) ? PRODUCTION_WORKER_JS_NAME : PRODUCTION_JS_NAME;
	};
}
