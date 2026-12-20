// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Routes} from '@app/app/Routes';
import type {TabIconKind} from '@app/features/desktop_tabs/components/TabIcons';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

type RoutePaths = typeof Routes;
type NamedRoutePath = RoutePaths[
	| 'ME'
	| 'FAVORITES'
	| 'DISCOVER'
	| 'LEGACY_DISCOVER'
	| 'BOOKMARKS'
	| 'MENTIONS'
	| 'NOTIFICATIONS'
	| 'YOU'
	| 'OPERATOR_PASS'];

export const NAMED_ROUTE_DESCRIPTORS = {
	friends: msg({
		message: 'Friends',
		comment: 'Desktop tabs. Label of a tab showing the friends list.',
	}),
	favorites: msg({
		message: 'Favorite channels',
		comment: 'Desktop tabs. Label of a tab showing the Favorite channels list.',
	}),
	explore: msg({
		message: 'Explore',
		comment: 'Desktop tabs. Label of a tab showing the Explore page where people find communities.',
	}),
	bookmarks: msg({
		message: 'Bookmarks',
		comment: 'Desktop tabs. Label of a tab showing saved messages.',
	}),
	mentions: msg({
		message: 'Mentions',
		comment: 'Desktop tabs. Label of a tab showing recent mentions.',
	}),
	notifications: msg({
		message: 'Notifications',
		comment: 'Desktop tabs. Label of a tab showing notifications.',
	}),
	you: msg({
		message: 'You',
		comment: 'Desktop tabs. Label of a tab showing the You page with your own profile and status.',
	}),
	operatorPass: msg({
		message: 'Operator Pass',
		comment: 'Desktop tabs. Label of a tab showing the Operator Pass page. Operator Pass is a product name.',
	}),
	profile: msg({
		message: 'Profile',
		comment: 'Desktop tabs. Label of a tab opening the profile of someone whose name is not loaded yet.',
	}),
} as const;

type FixedRouteLabel = Exclude<keyof typeof NAMED_ROUTE_DESCRIPTORS, 'profile'>;

export type FixedRouteLabels = Readonly<Record<keyof typeof NAMED_ROUTE_DESCRIPTORS, string>>;

const FIXED_NAMED_ROUTES: ReadonlyArray<{
	readonly paths: ReadonlyArray<NamedRoutePath>;
	readonly label: FixedRouteLabel;
	readonly kind: TabIconKind;
}> = [
	{paths: ['/channels/@me'], label: 'friends', kind: 'friends'},
	{paths: ['/channels/@favorites'], label: 'favorites', kind: 'favorites'},
	{paths: ['/channels/@explore', '/channels/@discover'], label: 'explore', kind: 'explore'},
	{paths: ['/bookmarks'], label: 'bookmarks', kind: 'bookmarks'},
	{paths: ['/mentions'], label: 'mentions', kind: 'mentions'},
	{paths: ['/notifications'], label: 'notifications', kind: 'notifications'},
	{paths: ['/you'], label: 'you', kind: 'you'},
	{paths: ['/channels/@operator-pass'], label: 'operatorPass', kind: 'operator_pass'},
];

export function fixedRouteLabels(i18n: I18n): FixedRouteLabels {
	return {
		friends: i18n._(NAMED_ROUTE_DESCRIPTORS.friends),
		favorites: i18n._(NAMED_ROUTE_DESCRIPTORS.favorites),
		explore: i18n._(NAMED_ROUTE_DESCRIPTORS.explore),
		bookmarks: i18n._(NAMED_ROUTE_DESCRIPTORS.bookmarks),
		mentions: i18n._(NAMED_ROUTE_DESCRIPTORS.mentions),
		notifications: i18n._(NAMED_ROUTE_DESCRIPTORS.notifications),
		you: i18n._(NAMED_ROUTE_DESCRIPTORS.you),
		operatorPass: i18n._(NAMED_ROUTE_DESCRIPTORS.operatorPass),
		profile: i18n._(NAMED_ROUTE_DESCRIPTORS.profile),
	};
}

export function routePath(route: string): string {
	return route.split(/[?#]/u)[0] ?? route;
}

export function fixedNamedRoute(
	route: string,
	labels: FixedRouteLabels,
): {readonly label: string; readonly kind: TabIconKind} | null {
	const path = routePath(route);
	const named = FIXED_NAMED_ROUTES.find((candidate) => (candidate.paths as ReadonlyArray<string>).includes(path));
	return named === undefined ? null : {label: labels[named.label], kind: named.kind};
}
