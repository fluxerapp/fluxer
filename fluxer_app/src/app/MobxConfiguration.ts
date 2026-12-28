// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/features/platform/utils/AppLogger';
import {configure, onReactionError} from 'mobx';

const logger = new Logger('mobx');

export function configureMobx(): void {
	configure({enforceActions: 'observed'});
	onReactionError((error) => logger.error('Reaction failed', error));
}
