// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RouteRateLimitConfig} from '@app/api/middleware/RateLimitMiddleware';
import {ms} from 'itty-time';

export const DonationRateLimitConfigs = {
	DONATION_REQUEST_LINK: {
		bucket: 'donation:request_link',
		config: {limit: 3, windowMs: ms('1 hour')},
		trustForwardedClientIp: true,
		emailBucket: {
			bucket: 'donation:request_link:email',
			config: {limit: 10, windowMs: ms('1 hour')},
		},
	} as RouteRateLimitConfig,
	DONATION_MANAGE: {
		bucket: 'donation:manage',
		config: {limit: 10, windowMs: ms('1 minute')},
		trustForwardedClientIp: true,
	} as RouteRateLimitConfig,
	DONATION_CHECKOUT: {
		bucket: 'donation:checkout',
		config: {limit: 10, windowMs: ms('1 hour')},
		trustForwardedClientIp: true,
		emailBucket: {
			bucket: 'donation:checkout:email',
			config: {limit: 10, windowMs: ms('1 hour')},
		},
	} as RouteRateLimitConfig,
	DONATION_CHECKOUT_DAILY: {
		bucket: 'donation:checkout_daily',
		config: {limit: 20, windowMs: ms('1 day'), exemptFromGlobal: true},
		trustForwardedClientIp: true,
	} as RouteRateLimitConfig,
	DONATION_CANCEL: {
		bucket: 'donation:cancel',
		config: {limit: 10, windowMs: ms('1 minute')},
		trustForwardedClientIp: true,
	} as RouteRateLimitConfig,
} as const;
