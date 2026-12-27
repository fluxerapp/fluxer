// SPDX-License-Identifier: AGPL-3.0-or-later

let rememberedEmail: string | null = null;

export function rememberAuthEmail(email: string): void {
	const trimmed = email.trim();
	rememberedEmail = trimmed.length === 0 ? null : trimmed;
}

export function readRememberedAuthEmail(): string | null {
	return rememberedEmail;
}
