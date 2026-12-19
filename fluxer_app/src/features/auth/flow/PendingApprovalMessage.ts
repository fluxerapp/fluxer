// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const PENDING_APPROVAL_DESCRIPTOR = msg({
	message: 'Your account request is pending approval. You can sign in after an admin approves it.',
	comment: 'Notice after creating an account on an instance where admins approve new accounts.',
});

export function pendingApprovalMessage(i18n: I18n, runtimeSnapshot: RuntimeConfigSnapshot): string {
	return runtimeSnapshot.registration.pending_approval_message ?? i18n._(PENDING_APPROVAL_DESCRIPTOR);
}
