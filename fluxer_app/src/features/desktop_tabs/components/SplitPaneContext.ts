// SPDX-License-Identifier: AGPL-3.0-or-later

import {createContext, useContext} from 'react';

export interface SplitPane {
	readonly focused: boolean;
	readonly visible: boolean;
}

const WHOLE_VIEW: SplitPane = {focused: true, visible: true};

export const SplitPaneContext = createContext<SplitPane>(WHOLE_VIEW);

export function useSplitPane(): SplitPane {
	return useContext(SplitPaneContext);
}
