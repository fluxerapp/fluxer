// SPDX-License-Identifier: AGPL-3.0-or-later

export const SocketReadyState = Object.freeze({
	CONNECTING: 0,
	OPEN: 1,
	CLOSING: 2,
	CLOSED: 3,
} as const);

export type SocketReadyState = (typeof SocketReadyState)[keyof typeof SocketReadyState];
