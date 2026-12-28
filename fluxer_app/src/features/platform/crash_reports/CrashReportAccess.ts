// SPDX-License-Identifier: AGPL-3.0-or-later

import {Endpoints} from '@app/features/app/constants/Endpoints';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import DeveloperOptions from '@app/features/devtools/state/DeveloperOptions';
import SessionManager from '@app/features/platform/state/AuthSession';
import {getProtectedLocalStorage} from '@app/features/platform/state/ProtectedWebStorage';
import {http} from '@app/features/platform/transport/RestTransport';
import {HttpError} from '@app/features/platform/types/EndpointError';
import {makeAutoObservable, runInAction} from 'mobx';

const CRASH_REPORTS_USERS_STORAGE_KEY = 'crash_reports_users';

function readStoredUserIds(): ReadonlySet<string> {
	try {
		const raw = getProtectedLocalStorage()?.getItem(CRASH_REPORTS_USERS_STORAGE_KEY) ?? null;
		if (raw === null) return new Set();
		const parsed: unknown = JSON.parse(raw);
		if (!Array.isArray(parsed)) return new Set();
		return new Set(parsed.filter((value): value is string => typeof value === 'string'));
	} catch {
		return new Set();
	}
}

function writeStoredUserIds(userIds: ReadonlySet<string>): void {
	try {
		const storage = getProtectedLocalStorage();
		if (userIds.size === 0) storage?.removeItem(CRASH_REPORTS_USERS_STORAGE_KEY);
		else storage?.setItem(CRASH_REPORTS_USERS_STORAGE_KEY, JSON.stringify([...userIds]));
	} catch {}
}

function instanceOffersCrashReports(): boolean {
	const snapshot = RuntimeConfig.getSnapshotOrNull();
	return snapshot !== null && !snapshot.features.self_hosted && !DeveloperOptions.selfHostedModeOverride;
}

function isDefiniteRefusal(error: unknown): boolean {
	return error instanceof HttpError && error.status >= 400 && error.status < 500 && error.status !== 429;
}

class CrashReportAccessState {
	storedUserIds: ReadonlySet<string> = readStoredUserIds();
	private checkedUserId: string | null = null;

	constructor() {
		makeAutoObservable<CrashReportAccessState, 'checkedUserId'>(this, {checkedUserId: false}, {autoBind: true});
	}

	get enabled(): boolean {
		const userId = SessionManager.userId;
		return userId ? instanceOffersCrashReports() && this.storedUserIds.has(userId) : false;
	}

	async check(userId: string): Promise<void> {
		if (this.checkedUserId === userId || !instanceOffersCrashReports()) return;
		this.checkedUserId = userId;
		let enabled: boolean;
		try {
			await http.get(Endpoints.CLIENT_CRASH_REPORTS);
			enabled = true;
		} catch (error) {
			if (!isDefiniteRefusal(error)) {
				this.checkedUserId = null;
				return;
			}
			enabled = false;
		}
		runInAction(() => this.remember(userId, enabled));
	}

	private remember(userId: string, enabled: boolean): void {
		if (this.storedUserIds.has(userId) === enabled) return;
		const next = new Set(this.storedUserIds);
		if (enabled) next.add(userId);
		else next.delete(userId);
		this.storedUserIds = next;
		writeStoredUserIds(next);
	}
}

const CrashReportAccess = new CrashReportAccessState();

export default CrashReportAccess;
