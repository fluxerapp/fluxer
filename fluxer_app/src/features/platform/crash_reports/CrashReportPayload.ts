// SPDX-License-Identifier: AGPL-3.0-or-later

export const CRASH_REPORT_MAX_FRAMES = 50;
export const CRASH_REPORT_MAX_BREADCRUMBS = 30;
export const CRASH_REPORT_MAX_MESSAGE_LENGTH = 1024;
export const CRASH_REPORT_MAX_BREADCRUMB_AGE_MS = 86_400_000;

export const CRASH_BREADCRUMB_NAME_PATTERN = /^[A-Za-z0-9_-]{1,64}$/u;
export const CRASH_FRAME_FILE_PATTERN = /^[A-Za-z0-9_-][A-Za-z0-9._-]{0,127}\.m?js$/u;
export const CRASH_ERROR_TYPE_PATTERN = /^[\w$.]{1,64}$/u;

export type CrashReportKind = 'render' | 'startup' | 'sign_in' | 'fatal';

export type CrashBreadcrumbType =
	| 'route'
	| 'gateway'
	| 'voice'
	| 'modal'
	| 'account'
	| 'visibility'
	| 'network'
	| 'chunk';

export interface CrashReportFrame {
	file: string;
	function: string;
	line: number;
	column: number;
}

export interface CrashBreadcrumb {
	type: CrashBreadcrumbType;
	name: string;
	ms_before: number;
}

export interface CrashReportRequest {
	report_id: string;
	app: 'web' | 'desktop';
	version: string;
	channel: 'stable' | 'canary';
	kind: CrashReportKind;
	occurred_at: string;
	error: {
		type: string;
		message: string;
		frames: Array<CrashReportFrame>;
	};
	environment: {
		browser: string;
		os: string;
		locale: string;
		form_factor: 'desktop' | 'tablet' | 'mobile';
		online: boolean;
	};
	breadcrumbs: Array<CrashBreadcrumb>;
}
