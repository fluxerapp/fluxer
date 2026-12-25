// SPDX-License-Identifier: AGPL-3.0-or-later

export type VoiceLogFields = Readonly<Record<string, unknown>>;

export interface VoiceClientLogger {
	debug(message: string, fields?: VoiceLogFields): void;
	info(message: string, fields?: VoiceLogFields): void;
	warn(message: string, fields?: VoiceLogFields): void;
	error(message: string, fields?: VoiceLogFields): void;
}
