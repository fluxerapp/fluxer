// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/features/platform/utils/AppLogger';
import {compareDefault, type IEqualsComparer, type IReactionDisposer, type IReactionPublic, reaction} from 'mobx';

const logger = new Logger('SafeReaction');

const UNREAD: unique symbol = Symbol('SafeReaction.unread');

interface SafeReactionOptions<T, FireImmediately extends boolean> {
	equals?: IEqualsComparer<T>;
	fireImmediately?: FireImmediately;
}

type Previous<T, FireImmediately extends boolean> = FireImmediately extends true ? T | undefined : T;

export function safeReaction<T, FireImmediately extends boolean = false>(
	expression: (r: IReactionPublic) => T,
	effect: (value: T, previous: Previous<T, FireImmediately>, r: IReactionPublic) => void,
	options: SafeReactionOptions<T, FireImmediately> = {},
): IReactionDisposer {
	const equals = options.equals ?? compareDefault;
	let last: T | typeof UNREAD = UNREAD;
	let fired = false;
	return reaction<T | typeof UNREAD, boolean>(
		(r) => {
			try {
				last = expression(r);
			} catch (error) {
				logger.error('Reaction expression failed', error);
			}
			return last;
		},
		(value, previous, r) => {
			if (value === UNREAD) return;
			const firstImmediate = !fired && options.fireImmediately === true;
			fired = true;
			let known: T | undefined;
			if (firstImmediate) known = undefined;
			else known = previous === UNREAD ? value : previous;
			try {
				effect(value, known as Previous<T, FireImmediately>, r);
			} catch (error) {
				logger.error('Reaction effect failed', error);
			}
		},
		{
			fireImmediately: options.fireImmediately ?? false,
			equals: (a, b) => (a === UNREAD || b === UNREAD ? a === b : equals(a, b)),
		},
	);
}
