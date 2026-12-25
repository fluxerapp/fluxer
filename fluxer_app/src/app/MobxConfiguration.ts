// SPDX-License-Identifier: AGPL-3.0-or-later

import {configure} from 'mobx';

export function configureMobx(): void {
	configure({disableErrorBoundaries: true, enforceActions: 'observed'});
}
