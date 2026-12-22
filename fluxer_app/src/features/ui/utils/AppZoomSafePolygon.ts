// SPDX-License-Identifier: AGPL-3.0-or-later

import {appZoomPx} from '@app/features/ui/utils/AppZoomUtils';
import {type HandleClose, safePolygon} from '@floating-ui/react';

export function appZoomSafePolygon(designBufferPx: number): HandleClose {
	const options = {requireIntent: false};
	let buffer = Number.NaN;
	let polygon: HandleClose = safePolygon(options);
	const handleClose: HandleClose = (context) => {
		const nextBuffer = appZoomPx(designBufferPx, context.elements.floating?.ownerDocument);
		if (nextBuffer !== buffer) {
			buffer = nextBuffer;
			polygon = safePolygon({...options, buffer});
		}
		return polygon(context);
	};
	handleClose.__options = options;
	return handleClose;
}
