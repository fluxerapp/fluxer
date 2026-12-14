// SPDX-License-Identifier: AGPL-3.0-or-later

import {LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {HostedOnlyRoute} from '@app/api/middleware/BillingRouteAvailability';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {SudoVerificationSchema} from '@fluxer/schema/src/domains/auth/AuthSchemas';
import {
	ClaimAppStoreTransactionRequest,
	ClaimGooglePlayPurchaseRequest,
	StoreBillingContextResponse,
	StorePurchaseClaimResponse,
	StorePurchaseIdParam,
	StorePurchaseListResponse,
} from '@fluxer/schema/src/domains/premium/PremiumSchemas';

export function StoreBillingController(app: HonoApp) {
	app.get(
		'/premium/store',
		HostedOnlyRoute,
		OpenAPI({
			operationId: 'get_store_billing_context',
			responseSchema: StoreBillingContextResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Premium',
		}),
	);
	app.post(
		'/premium/store/app-store/transactions',
		HostedOnlyRoute,
		OpenAPI({
			operationId: 'claim_app_store_transaction',
			responseSchema: StorePurchaseClaimResponse,
			requestSchema: ClaimAppStoreTransactionRequest,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Premium',
		}),
	);
	app.post(
		'/premium/store/google-play/purchases',
		HostedOnlyRoute,
		LoginRequired,
		OpenAPI({
			operationId: 'claim_google_play_purchase',
			requestSchema: ClaimGooglePlayPurchaseRequest,
			responseSchema: StorePurchaseClaimResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Premium',
		}),
	);
	app.get(
		'/premium/store/purchases',
		HostedOnlyRoute,
		LoginRequired,
		OpenAPI({
			operationId: 'list_store_purchases',
			responseSchema: StorePurchaseListResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Premium',
		}),
	);
	app.delete(
		'/premium/store/purchases/:purchase_id',
		HostedOnlyRoute,
		LoginRequired,
		OpenAPI({
			operationId: 'release_store_purchase',
			requestSchema: SudoVerificationSchema,
			requestBodyRequired: false,
			responseSchema: null,
			statusCode: 204,
			security: ['bearerToken', 'sessionToken'],
			tags: 'Premium',
		}),
		Validator('param', StorePurchaseIdParam),
	);
}
