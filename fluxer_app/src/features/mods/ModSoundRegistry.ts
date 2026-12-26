// SPDX-License-Identifier: AGPL-3.0-or-later

type ModSoundResolver = (soundType: string) => string | null;

let resolver: ModSoundResolver | null = null;

export function setModSoundResolver(next: ModSoundResolver): void {
	resolver = next;
}

export function getModSoundUrl(soundType: string): string | null {
	return resolver?.(soundType) ?? null;
}
