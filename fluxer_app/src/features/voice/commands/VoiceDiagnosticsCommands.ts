// SPDX-License-Identifier: AGPL-3.0-or-later

import {writeClipboardText} from '@app/features/ui/commands/TextCopyCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {COPIED_STATS_JSON_DESCRIPTOR} from '@app/features/voice/components/StatsForNerdsCopyDescriptors';
import type {I18n} from '@lingui/core';

export async function writeVoiceDiagnosticsToClipboard(): Promise<void> {
	const {buildStatsForNerdsCopyPayload, collectStatsForNerdsSnapshot, voiceDiagnosticsHeader} = await import(
		'@app/features/voice/utils/StatsForNerdsCopy'
	);
	const data = collectStatsForNerdsSnapshot();
	let payload: Record<string, unknown>;
	try {
		payload = await buildStatsForNerdsCopyPayload(data);
	} catch {
		payload = {...voiceDiagnosticsHeader(), statsForNerds: data};
	}
	await writeClipboardText(JSON.stringify(payload, null, 2));
}

export async function copyVoiceDiagnostics(i18n: I18n): Promise<void> {
	await writeVoiceDiagnosticsToClipboard();
	ToastCommands.createToast({type: 'success', children: i18n._(COPIED_STATS_JSON_DESCRIPTOR)});
}
