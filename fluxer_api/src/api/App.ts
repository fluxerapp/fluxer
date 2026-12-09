// SPDX-License-Identifier: AGPL-3.0-or-later

import {createInitializer, createShutdown} from '@app/api/app/APILifecycle';
import {registerControllers} from '@app/api/app/ControllerRegistry';
import {configureMiddleware} from '@app/api/app/MiddlewarePipeline';
import type {APIConfig} from '@app/api/config/APIConfig';
import {recordRequestOutcome} from '@app/api/infrastructure/events/RequestOutcomeCounts';
import {StorageFullError, StorageReadOnlyError} from '@app/api/infrastructure/IStorageService';
import {BotLibraryMetricsMiddleware} from '@app/api/middleware/BotLibraryMetricsMiddleware';
import {InternalPathMiddleware} from '@app/api/middleware/InternalPathMiddleware';
import {recordRequestStatus} from '@app/api/middleware/RequestErrorTelemetry';
import type {ServiceSingletonDependencies} from '@app/api/middleware/ServiceSingletons';
import type {HonoApp, HonoEnv} from '@app/api/types/HonoEnv';
import {AppErrorHandler, AppNotFoundHandler} from '@fluxer/errors/src/domains/core/ErrorHandlers';
import {ServiceUnavailableError} from '@fluxer/errors/src/domains/core/ServiceUnavailableError';
import {IpBannedError} from '@fluxer/errors/src/domains/moderation/IpBannedError';
import {resolveErrorStatus} from '@fluxer/errors/src/error_handling/ErrorIntrospection';
import {createMetricsMiddleware} from '@fluxer/hono/src/middleware/Metrics';
import {LOCKED_DOWN_PERMISSIONS_POLICY, securityHeaders} from '@fluxer/hono/src/middleware/SecurityHeaders';
import type {LoggerInterface} from '@fluxer/logger/src/LoggerInterface';
import {setIsDevelopment} from '@fluxer/schema/src/primitives/UrlValidators';
import {KVClientError, KVClientErrorCode} from '@pkgs/kv_client/src/KVClientError';
import type {Context} from 'hono';
import {Hono} from 'hono';

interface CreateAPIAppOptions extends ServiceSingletonDependencies {
	config: APIConfig;
	logger: LoggerInterface;
	registerRoutes?: (routes: HonoApp) => void;
}

interface APIAppResult {
	app: HonoApp;
	initialize: () => Promise<void>;
	shutdown: () => Promise<void>;
	renderMetrics: () => string;
}

function isUnavailableDependency(error: Error): boolean {
	if (error instanceof StorageReadOnlyError || error instanceof StorageFullError) return true;
	return (
		error instanceof KVClientError &&
		(error.code === KVClientErrorCode.TIMEOUT || error.code === KVClientErrorCode.REQUEST_FAILED)
	);
}

function TelemetryAwareAppErrorHandler(error: Error, ctx: Context<HonoEnv>): Response | Promise<Response> {
	const err = isUnavailableDependency(error) ? new ServiceUnavailableError({cause: error}) : error;
	if (!(err instanceof IpBannedError)) {
		const status = resolveErrorStatus(err);
		if (status !== null && !ctx.get('user')) {
			recordRequestStatus(ctx.req.raw, status);
		}
		if (status !== null) {
			recordRequestOutcome(ctx, status);
		}
	}
	return AppErrorHandler(err, ctx);
}

export async function createAPIApp(options: CreateAPIAppOptions): Promise<APIAppResult> {
	const {config, logger} = options;
	const shutdownApiLifecycle = createShutdown(config, logger);
	setIsDevelopment(config.nodeEnv === 'development');
	const routes = new Hono<HonoEnv>({strict: true});
	configureMiddleware(routes, {
		logger,
		nodeEnv: config.nodeEnv,
		corsOrigins: [...config.endpoints.webAppOrigins, config.endpoints.marketing],
		trustClientIpHeader: config.proxy.trust_client_ip_header,
		clientIpHeaderName: config.proxy.client_ip_header,
		maxInflightRequests: config.maxInflightRequests,
	});
	routes.onError(TelemetryAwareAppErrorHandler);
	routes.notFound(AppNotFoundHandler);
	registerControllers(routes, config);
	options.registerRoutes?.(routes);
	const app = new Hono<HonoEnv>({strict: true});
	const {middleware: metricsMiddleware, metricsHandler, renderMetrics} = createMetricsMiddleware('api');
	app.use('*', metricsMiddleware);
	app.use('*', BotLibraryMetricsMiddleware);
	app.get('/_metrics', metricsHandler);
	app.use(
		'*',
		securityHeaders({
			contentSecurityPolicy: "default-src 'none'; base-uri 'none'; form-action 'none'; frame-ancestors 'none'",
			permissionsPolicy: LOCKED_DOWN_PERMISSIONS_POLICY,
		}),
	);
	app.use('*', InternalPathMiddleware);
	app.route('/v1', routes);
	app.route('/', routes);
	app.onError(TelemetryAwareAppErrorHandler);
	app.notFound(AppNotFoundHandler);
	return {
		app,
		initialize: createInitializer(config, logger, {operatorPassWallPublisher: options.operatorPassWallPublisher}),
		shutdown: shutdownApiLifecycle,
		renderMetrics,
	};
}
