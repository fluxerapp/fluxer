// SPDX-License-Identifier: AGPL-3.0-or-later

import {createAPIApp} from '@app/api/App';
import {createAdminPortApp} from '@app/api/admin/AdminPort';
import {OPERATOR_SOCKET_PATH} from '@app/api/admin/operator/OperatorRequests';
import {listenOperatorSocket} from '@app/api/admin/operator/OperatorSocket';
import {API_HTTP_DRAIN_MS, API_SHUTDOWN_TIMEOUT_MS, closeHttpServers} from '@app/api/app/APIShutdown';
import {buildAPIServerOptions, initializeConfig} from '@app/api/Config';
import {sizeProcessForHost} from '@app/api/infrastructure/HostResources';
import {initializeLogger} from '@app/api/Logger';
import {getVoiceTopology} from '@app/api/middleware/ServiceRegistry';
import {serveFluxerVoiceScrapeTargets} from '@app/api/voice/FluxerVoiceScrapeTargets';
import {startEmbeddedWorker, stopEmbeddedWorker} from '@app/api/worker/EmbeddedWorker';
import {Config} from '@app/Config';
import {Logger} from '@app/Logger';
import {createMetricsPortApp} from '@fluxer/hono/src/middleware/Metrics';
import {createServer, setupGracefulShutdown} from '@fluxer/hono/src/Server';

async function main(): Promise<void> {
	initializeConfig(Config);
	initializeLogger(Logger);
	const host = sizeProcessForHost(Logger);
	const {app, initialize, shutdown, renderMetrics} = await createAPIApp({
		config: Config,
		logger: Logger,
	});
	await initialize();
	process.on('uncaughtException', (error) => {
		Logger.error({error}, 'Uncaught exception');
	});
	process.on('unhandledRejection', (reason) => {
		Logger.error({reason}, 'Unhandled rejection (suppressed)');
	});
	const server = createServer(app, buildAPIServerOptions(Config));
	Logger.info({port: Config.port}, `Starting Fluxer API on port ${Config.port}`);
	const operatorServer = await listenOperatorSocket(
		app,
		{enabled: Config.adminAccess.operatorSocketEnabled, socketPath: OPERATOR_SOCKET_PATH},
		Logger,
	);
	const metricsServer =
		Config.metricsPort === undefined
			? null
			: createServer(
					serveFluxerVoiceScrapeTargets(
						createMetricsPortApp(renderMetrics),
						() => getVoiceTopology()?.listFluxerVoiceServers() ?? [],
					),
					{
						port: Config.metricsPort,
						hostname: Config.host,
						onListen: (info) => Logger.info({port: info.port}, 'API metrics listening'),
					},
				);
	const adminServer =
		Config.adminPort === undefined
			? null
			: createServer(createAdminPortApp(app), {
					...buildAPIServerOptions(Config),
					port: Config.adminPort,
					onListen: (info) => Logger.info({port: info.port}, 'API admin port listening'),
				});
	let stopping: Promise<void> | null = null;
	const stop = (): Promise<void> => (stopping ??= stopServices());
	const stopServices = async (): Promise<void> => {
		const servers = [server, operatorServer, metricsServer, adminServer].filter((entry) => entry !== null);
		await Promise.all([closeHttpServers(servers, API_HTTP_DRAIN_MS, Logger), stopEmbeddedWorker()]);
		await shutdown();
	};
	setupGracefulShutdown(stop, {logger: Logger, timeoutMs: API_SHUTDOWN_TIMEOUT_MS});
	if (Config.worker.embedded) {
		try {
			await startEmbeddedWorker(host.cores);
		} catch (error) {
			Logger.fatal({error}, 'Failed to start the embedded worker');
			const forceExit = new Promise<void>((resolve) => setTimeout(resolve, 30000).unref());
			await Promise.race([stop().catch(() => undefined), forceExit]);
			process.exit(1);
		}
	}
}

main().catch((err) => {
	Logger.fatal({error: err}, 'Failed to start Fluxer API');
	process.exit(1);
});
