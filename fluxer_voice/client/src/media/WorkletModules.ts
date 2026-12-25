// SPDX-License-Identifier: AGPL-3.0-or-later

const registrations = new WeakMap<BaseAudioContext, Map<string, Promise<void>>>();

async function addSourceModule(context: BaseAudioContext, source: string): Promise<void> {
	const url = URL.createObjectURL(new Blob([source], {type: 'text/javascript'}));
	try {
		await context.audioWorklet.addModule(url);
	} finally {
		URL.revokeObjectURL(url);
	}
}

export function ensureWorkletModule(context: BaseAudioContext, source: string): Promise<void> {
	let modules = registrations.get(context);
	if (modules == null) {
		modules = new Map();
		registrations.set(context, modules);
	}
	const existing = modules.get(source);
	if (existing != null) {
		return existing;
	}
	const owner = modules;
	const registration = addSourceModule(context, source).catch((error: unknown) => {
		owner.delete(source);
		throw error;
	});
	owner.set(source, registration);
	return registration;
}
