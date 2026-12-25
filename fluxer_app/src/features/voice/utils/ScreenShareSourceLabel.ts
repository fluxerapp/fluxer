// SPDX-License-Identifier: AGPL-3.0-or-later

import type {
	PublishedScreenShareSource,
	ScreenSharePortalSurface,
} from '@app/features/voice/state/ActiveScreenShareSource';

export type ScreenShareSourceLabel = {kind: 'name'; name: string} | {kind: 'screen'} | {kind: 'window'};

interface ScreenShareSourceLabelInput {
	readonly publishedSource: PublishedScreenShareSource | null;
	readonly sourceId: string | null;
	readonly portalSurface: ScreenSharePortalSurface | null;
	readonly sourceName: string | null;
}

function surfaceLabel(input: ScreenShareSourceLabelInput): ScreenShareSourceLabel | null {
	if (input.publishedSource === 'app' || input.sourceId?.startsWith('window:') || input.portalSurface === 'window') {
		return {kind: 'window'};
	}
	if (input.publishedSource === 'display' || input.portalSurface === 'monitor') return {kind: 'screen'};
	return null;
}

export function selectScreenShareSourceLabel(
	input: ScreenShareSourceLabelInput,
	hidePersonalInformation: boolean,
): ScreenShareSourceLabel | null {
	if (input.publishedSource === null) return null;
	const name = input.sourceName?.trim() ?? '';
	if (name.length > 0 && !hidePersonalInformation) return {kind: 'name', name};
	return surfaceLabel(input);
}
