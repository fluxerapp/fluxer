// SPDX-License-Identifier: AGPL-3.0-or-later

import {DefaultUserOnly, LoginRequired} from '@app/api/middleware/AuthMiddleware';
import {HostedOnlyRoute} from '@app/api/middleware/BillingRouteAvailability';
import {OpenAPI} from '@app/api/middleware/ResponseTypeMiddleware';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {Validator} from '@app/api/Validator';
import {
	OperatorPassCertificateFileResponse,
	OperatorPassCertificateLinkResponse,
	OperatorPassCertificateResponse,
	OperatorPassCertificateTokenParam,
	OperatorPassCheckoutRequest,
	OperatorPassCheckoutResponse,
	OperatorPassLabsGreetingRequest,
	OperatorPassLabsJoinResponse,
	OperatorPassLabsOperatorsRequest,
	OperatorPassLatestReleaseResponse,
	OperatorPassListingResponse,
	OperatorPassListingUpdateRequest,
	OperatorPassOfferAcceptRequest,
	OperatorPassOfferCreateRequest,
	OperatorPassOfferIdParam,
	OperatorPassOfferResponse,
	OperatorPassPassesResponse,
	OperatorPassPassIdParam,
	OperatorPassPurchaseIdParam,
	OperatorPassPurchaseListQuery,
	OperatorPassPurchaseListResponse,
	OperatorPassPurchaseResponse,
	OperatorPassStateQuery,
	OperatorPassStateResponse,
	OperatorPassVisionaryTurnOnRequest,
	OperatorPassWallResponse,
	OperatorPassWithdrawRequest,
} from '@fluxer/schema/src/domains/operator_pass/OperatorPassSchemas';

const TAG = 'Operator Pass';

export function OperatorPassController(app: HonoApp) {
	app.get(
		'/operator-pass/listing',
		HostedOnlyRoute,
		OpenAPI({
			operationId: 'get_operator_pass_listing',
			responseSchema: OperatorPassListingResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: TAG,
		}),
	);
	app.put(
		'/operator-pass/listing',
		HostedOnlyRoute,
		OpenAPI({
			operationId: 'update_operator_pass_listing',
			responseSchema: OperatorPassListingResponse,
			requestSchema: OperatorPassListingUpdateRequest,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: TAG,
		}),
	);
	app.get(
		'/operator-pass/passes',
		HostedOnlyRoute,
		OpenAPI({
			operationId: 'list_operator_passes',
			responseSchema: OperatorPassPassesResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: TAG,
		}),
	);
	app.put(
		'/operator-pass/labs-greeting',
		HostedOnlyRoute,
		OpenAPI({
			operationId: 'update_operator_pass_labs_greeting',
			responseSchema: OperatorPassPassesResponse,
			requestSchema: OperatorPassLabsGreetingRequest,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: TAG,
		}),
	);
	app.put(
		'/operator-pass/labs-operators',
		HostedOnlyRoute,
		OpenAPI({
			operationId: 'update_operator_pass_labs_operators',
			responseSchema: OperatorPassPassesResponse,
			requestSchema: OperatorPassLabsOperatorsRequest,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: TAG,
		}),
	);
	app.get(
		'/operator-pass/state',
		HostedOnlyRoute,
		OpenAPI({
			operationId: 'get_operator_pass_state',
			responseSchema: OperatorPassStateResponse,
			statusCode: 200,
			security: [],
			tags: TAG,
		}),
		Validator('query', OperatorPassStateQuery),
	);
	app.post(
		'/operator-pass/checkout',
		HostedOnlyRoute,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'create_operator_pass_checkout',
			requestSchema: OperatorPassCheckoutRequest,
			requestBodyRequired: false,
			responseSchema: OperatorPassCheckoutResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: TAG,
		}),
	);
	app.get(
		'/operator-pass/purchases',
		HostedOnlyRoute,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'list_operator_pass_purchases',
			responseSchema: OperatorPassPurchaseListResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: TAG,
		}),
		Validator('query', OperatorPassPurchaseListQuery),
	);
	app.get(
		'/operator-pass/certificates/:token',
		HostedOnlyRoute,
		OpenAPI({
			operationId: 'get_operator_pass_certificate',
			responseSchema: OperatorPassCertificateResponse,
			statusCode: 200,
			security: [],
			tags: TAG,
		}),
		Validator('param', OperatorPassCertificateTokenParam),
	);
	app.get(
		'/operator-pass/certificates/:token/pdf',
		HostedOnlyRoute,
		OpenAPI({
			operationId: 'get_operator_pass_certificate_pdf',
			responseSchema: OperatorPassCertificateFileResponse,
			responseContentType: 'application/pdf',
			statusCode: 200,
			security: [],
			tags: TAG,
		}),
		Validator('param', OperatorPassCertificateTokenParam),
	);
	app.post(
		'/operator-pass/passes/:pass_id/certificate-link/reset',
		HostedOnlyRoute,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'reset_operator_pass_certificate_link',
			responseSchema: OperatorPassCertificateLinkResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: TAG,
		}),
		Validator('param', OperatorPassPassIdParam),
	);
	app.post(
		'/operator-pass/purchases/:purchase_id/withdraw',
		HostedOnlyRoute,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'withdraw_operator_pass_purchase',
			requestSchema: OperatorPassWithdrawRequest,
			responseSchema: OperatorPassPurchaseResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: TAG,
		}),
		Validator('param', OperatorPassPurchaseIdParam),
	);
	app.post(
		'/operator-pass/labs/join',
		HostedOnlyRoute,
		LoginRequired,
		OpenAPI({
			operationId: 'join_operator_pass_labs',
			responseSchema: OperatorPassLabsJoinResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: TAG,
		}),
	);
	app.post(
		'/operator-pass/visionary/turn-on',
		HostedOnlyRoute,
		LoginRequired,
		OpenAPI({
			operationId: 'turn_on_operator_pass_visionary',
			requestSchema: OperatorPassVisionaryTurnOnRequest,
			responseSchema: OperatorPassPassesResponse,
			statusCode: 200,
			security: ['sessionToken'],
			tags: TAG,
		}),
	);
	app.post(
		'/operator-pass/passes/:pass_id/offers',
		HostedOnlyRoute,
		DefaultUserOnly,
		OpenAPI({
			operationId: 'create_operator_pass_offer',
			requestSchema: OperatorPassOfferCreateRequest,
			requestBodyRequired: false,
			responseSchema: OperatorPassOfferResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: TAG,
		}),
		Validator('param', OperatorPassPassIdParam),
	);
	app.post(
		'/operator-pass/passes/:pass_id/withdraw',
		HostedOnlyRoute,
		LoginRequired,
		OpenAPI({
			operationId: 'withdraw_operator_pass',
			requestSchema: OperatorPassWithdrawRequest,
			responseSchema: OperatorPassPassesResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: TAG,
		}),
		Validator('param', OperatorPassPassIdParam),
	);
	app.get(
		'/operator-pass/offers/:offer_id',
		HostedOnlyRoute,
		LoginRequired,
		OpenAPI({
			operationId: 'get_operator_pass_offer',
			responseSchema: OperatorPassOfferResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: TAG,
		}),
		Validator('param', OperatorPassOfferIdParam),
	);
	app.delete(
		'/operator-pass/offers/:offer_id',
		HostedOnlyRoute,
		LoginRequired,
		OpenAPI({
			operationId: 'withdraw_operator_pass_offer',
			responseSchema: OperatorPassOfferResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: TAG,
		}),
		Validator('param', OperatorPassOfferIdParam),
	);
	app.post(
		'/operator-pass/offers/:offer_id/accept',
		HostedOnlyRoute,
		LoginRequired,
		OpenAPI({
			operationId: 'accept_operator_pass_offer',
			requestSchema: OperatorPassOfferAcceptRequest,
			responseSchema: OperatorPassOfferResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: TAG,
		}),
		Validator('param', OperatorPassOfferIdParam),
	);
	app.post(
		'/operator-pass/offers/:offer_id/decline',
		HostedOnlyRoute,
		LoginRequired,
		OpenAPI({
			operationId: 'decline_operator_pass_offer',
			responseSchema: OperatorPassOfferResponse,
			statusCode: 200,
			security: ['bearerToken', 'sessionToken'],
			tags: TAG,
		}),
		Validator('param', OperatorPassOfferIdParam),
	);
	app.get(
		'/operator-pass/wall',
		HostedOnlyRoute,
		OpenAPI({
			operationId: 'get_operator_pass_wall',
			responseSchema: OperatorPassWallResponse,
			statusCode: 200,
			security: [],
			tags: TAG,
		}),
	);
	app.get(
		'/operator-pass/releases/latest',
		HostedOnlyRoute,
		OpenAPI({
			operationId: 'get_operator_pass_latest_release',
			responseSchema: OperatorPassLatestReleaseResponse,
			statusCode: 200,
			security: [],
			tags: TAG,
		}),
	);
}
