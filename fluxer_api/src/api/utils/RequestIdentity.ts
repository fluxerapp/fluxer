// SPDX-License-Identifier: AGPL-3.0-or-later

const firstRequests = new WeakMap<Request, Request>();

export function noteRequestReplaced(previous: Request, next: Request): void {
	if (previous !== next) firstRequests.set(next, firstRequestOf(previous));
}

export function firstRequestOf(request: Request): Request {
	return firstRequests.get(request) ?? request;
}
