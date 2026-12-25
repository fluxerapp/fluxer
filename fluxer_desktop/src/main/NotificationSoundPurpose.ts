// SPDX-License-Identifier: AGPL-3.0-or-later

export function notificationSoundAllowed(
	purpose: unknown,
	messageSoundAllowed: () => Promise<boolean>,
): Promise<boolean> {
	return purpose === 'call-ring' ? Promise.resolve(true) : messageSoundAllowed();
}
