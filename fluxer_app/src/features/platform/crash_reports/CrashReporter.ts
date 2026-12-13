// SPDX-License-Identifier: AGPL-3.0-or-later

import Config from '@app/features/app/config/Config';
import {Endpoints} from '@app/features/app/constants/Endpoints';
import {snapshotCrashBreadcrumbs} from '@app/features/platform/crash_reports/Breadcrumbs';
import {
	CRASH_ERROR_TYPE_PATTERN,
	CRASH_REPORT_MAX_MESSAGE_LENGTH,
	type CrashReportKind,
	type CrashReportRequest,
} from '@app/features/platform/crash_reports/CrashReportPayload';
import {scrubCrashReportText} from '@app/features/platform/crash_reports/CrashReportScrubber';
import type {CrashReportTarget} from '@app/features/platform/crash_reports/CrashReportTarget';
import {parseCrashStack} from '@app/features/platform/crash_reports/StackParser';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {isDesktop} from '@app/features/ui/utils/NativeUtils';
import {i18n} from '@lingui/core';
import Bowser from 'bowser';
import {makeAutoObservable, runInAction} from 'mobx';

const logger = new Logger('CrashReporter');

const SEND_TIMEOUT_MS = 10_000;
const ENVIRONMENT_TEXT = /[^A-Za-z0-9 ._-]/gu;
const LOCALE_PATTERN = /^[A-Za-z]{2,3}(?:-[A-Za-z0-9]{2,8}){0,2}$/u;
const VERSION_PATTERN = /^[0-9A-Za-z._+-]{1,32}$/u;

export type CrashReportStatus = 'idle' | 'sending' | 'sent' | 'failed';

function toError(error: unknown): Error {
	if (error instanceof Error) return error;
	return new Error(typeof error === 'string' ? error : 'Unknown error');
}

function environmentText(value: string | undefined, fallback: string): string {
	const cleaned = (value ?? '').replace(ENVIRONMENT_TEXT, '').trim().slice(0, 32);
	return cleaned.length > 0 ? cleaned : fallback;
}

function readEnvironment(): CrashReportRequest['environment'] {
	const parsed = Bowser.parse(navigator.userAgent);
	const major = parsed.browser.version?.split('.')[0];
	const platformType = parsed.platform.type;
	const locale = i18n.locale || navigator.language;
	return {
		browser: environmentText(major ? `${parsed.browser.name} ${major}` : parsed.browser.name, 'Unknown'),
		os: environmentText(parsed.os.name, 'Unknown'),
		locale: LOCALE_PATTERN.test(locale) ? locale : 'en',
		form_factor: platformType === 'mobile' || platformType === 'tablet' ? platformType : 'desktop',
		online: navigator.onLine,
	};
}

function readErrorType(error: Error): string {
	const name = error.name?.trim() ?? '';
	return CRASH_ERROR_TYPE_PATTERN.test(name) ? name : 'Error';
}

function buildReport(error: Error, kind: CrashReportKind, crashedAt: number): CrashReportRequest {
	return {
		report_id: crypto.randomUUID(),
		app: isDesktop() ? 'desktop' : 'web',
		version: VERSION_PATTERN.test(Config.BUILD_VERSION) ? Config.BUILD_VERSION : 'dev',
		channel: Config.RELEASE_CHANNEL,
		kind,
		occurred_at: new Date(crashedAt).toISOString(),
		error: {
			type: readErrorType(error),
			message: scrubCrashReportText(error.message ?? '').slice(0, CRASH_REPORT_MAX_MESSAGE_LENGTH),
			frames: parseCrashStack(error.stack),
		},
		environment: readEnvironment(),
		breadcrumbs: snapshotCrashBreadcrumbs(crashedAt),
	};
}

class CrashReporter {
	report: CrashReportRequest | null = null;
	status: CrashReportStatus = 'idle';
	private capturedErrors = new WeakSet<Error>();

	constructor() {
		makeAutoObservable<CrashReporter, 'capturedErrors'>(this, {capturedErrors: false}, {autoBind: true});
	}

	capture(error: unknown, kind: CrashReportKind): void {
		const normalized = toError(error);
		if (this.capturedErrors.has(normalized)) return;
		this.capturedErrors.add(normalized);
		try {
			this.report = buildReport(normalized, kind, Date.now());
			this.status = 'idle';
		} catch (captureError) {
			logger.warn('Failed to capture a crash report', captureError);
		}
	}

	async send(target: CrashReportTarget): Promise<void> {
		const report = this.report;
		if (report === null || this.status === 'sending' || this.status === 'sent') {
			return;
		}
		this.status = 'sending';
		try {
			const response = await fetch(`${target.endpoint.replace(/\/$/u, '')}${Endpoints.CLIENT_CRASH_REPORTS}`, {
				method: 'POST',
				credentials: 'omit',
				cache: 'no-store',
				headers: {Authorization: target.token, 'Content-Type': 'application/json'},
				body: JSON.stringify(report),
				signal: AbortSignal.timeout(SEND_TIMEOUT_MS),
			});
			runInAction(() => {
				this.status = response.ok ? 'sent' : 'failed';
			});
		} catch (error) {
			logger.warn('Failed to send a crash report', error);
			runInAction(() => {
				this.status = 'failed';
			});
		}
	}
}

export default new CrashReporter();
