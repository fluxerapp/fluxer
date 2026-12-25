// SPDX-License-Identifier: AGPL-3.0-or-later

export function showsInstanceVoicePortHint(refusal: string, selfHosted: boolean): boolean {
	return selfHosted && refusal === 'mediaUnreachable';
}
