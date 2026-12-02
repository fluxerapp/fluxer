// SPDX-License-Identifier: AGPL-3.0-or-later

export function applyLocalNickname(
	existingDisplayName: string,
	localNickname: string | null,
	username: string,
): string {
	return localNickname ? `${localNickname} - [${username}]` : existingDisplayName;
}

