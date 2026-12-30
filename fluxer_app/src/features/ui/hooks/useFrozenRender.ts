// SPDX-License-Identifier: AGPL-3.0-or-later

import {createContext, type ReactElement, useContext, useRef} from 'react';

export const FrozenRenderContext = createContext(false);

export function useFrozenRender(element: ReactElement): ReactElement {
	const frozen = useContext(FrozenRenderContext);
	const lastRef = useRef(element);
	if (!frozen) lastRef.current = element;
	return lastRef.current;
}
