// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import {getExtensions, requestExtension} from '@app/api/extension/Extensions';
import {z} from 'zod';

const ExportReplySchema = z.object({
	sections: z.record(z.string().regex(/^[a-z][a-z0-9_]*$/), z.unknown()),
});

const DeleteReplySchema = z.object({ok: z.literal(true)});

export async function collectExtensionExportSections(userId: UserID): Promise<Record<string, unknown>> {
	const sections: Record<string, unknown> = {};
	for (const extension of getExtensions()) {
		if (!extension.lifecycle.has('user.export')) continue;
		const reply = ExportReplySchema.parse(
			await requestExtension(extension, {v: 1, op: 'user.export', user_id: userId.toString()}),
		);
		Object.assign(sections, reply.sections);
	}
	return sections;
}

export async function deleteExtensionUserData(userId: UserID): Promise<void> {
	for (const extension of getExtensions()) {
		if (!extension.lifecycle.has('user.delete')) continue;
		DeleteReplySchema.parse(await requestExtension(extension, {v: 1, op: 'user.delete', user_id: userId.toString()}));
	}
}
