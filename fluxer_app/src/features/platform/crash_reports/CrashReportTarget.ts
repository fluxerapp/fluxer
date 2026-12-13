// SPDX-License-Identifier: AGPL-3.0-or-later

import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import CrashReportAccess from '@app/features/platform/crash_reports/CrashReportAccess';
import SessionManager from '@app/features/platform/state/AuthSession';

export interface CrashReportTarget {
	endpoint: string;
	token: string;
}

export function resolveCrashReportTarget(): CrashReportTarget | null {
	const token = SessionManager.token;
	if (!token || !CrashReportAccess.enabled) return null;
	try {
		return {endpoint: RuntimeConfig.transportApiEndpoint, token};
	} catch {
		return null;
	}
}
