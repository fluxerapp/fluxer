// SPDX-License-Identifier: AGPL-3.0-or-later

export const WebSocketCloseCode = Object.freeze({
	NORMAL_CLOSURE: 1000,
	CLIENT_RESUMABLE: 4000,
} as const);

export type WebSocketCloseCode = (typeof WebSocketCloseCode)[keyof typeof WebSocketCloseCode];
