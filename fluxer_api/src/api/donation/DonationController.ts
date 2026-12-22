// SPDX-License-Identifier: AGPL-3.0-or-later

import {HostedOnlyRoute} from '@app/api/middleware/BillingRouteAvailability';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {
	DonationCancelRequest,
	DonationCheckoutRequest,
	DonationCheckoutResponse,
	DonationManageQuery,
	DonationRequestLinkRequest,
} from '@fluxer/schema/src/domains/donation/DonationSchemas';

export function DonationController(app: HonoApp) {
	app.post(
		'/donations/request-link',
		HostedOnlyRoute,
		OpenAPI({
			operationId: 'request_donation_magic_link',
			requestSchema: DonationRequestLinkRequest,
			responseSchema: null,
			statusCode: 204,
			security: [],
			tags: 'Donations',
		}),
	);
	app.get(
		'/donations/manage',
		HostedOnlyRoute,
		OpenAPI({
			operationId: 'manage_donation',
			responseSchema: null,
			statusCode: 302,
			security: [],
			tags: 'Donations',
		}),
		Validator('query', DonationManageQuery),
	);
	app.post(
		'/donations/manage',
		HostedOnlyRoute,
		OpenAPI({
			operationId: 'redeem_donation_magic_link',
			responseSchema: null,
			statusCode: 302,
			security: [],
			tags: 'Donations',
		}),
		Validator('query', DonationManageQuery),
	);
	app.post(
		'/donations/cancel',
		HostedOnlyRoute,
		OpenAPI({
			operationId: 'cancel_donation_with_link',
			requestSchema: DonationCancelRequest,
			responseSchema: null,
			statusCode: 204,
			security: [],
			tags: 'Donations',
		}),
	);
	app.post(
		'/donations/checkout',
		HostedOnlyRoute,
		OpenAPI({
			operationId: 'create_donation_checkout',
			requestSchema: DonationCheckoutRequest,
			responseSchema: DonationCheckoutResponse,
			statusCode: 200,
			security: [],
			tags: 'Donations',
		}),
	);
}
