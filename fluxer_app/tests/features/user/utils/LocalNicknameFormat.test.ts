// SPDX-License-Identifier: AGPL-3.0-or-later

import {applyLocalNickname} from '@app/features/user/utils/LocalNicknameFormat';
import {describe, expect, it} from 'vitest';

describe('applyLocalNickname', () => {
	it('shows the local nickname followed by the real username', () => {
		expect(applyLocalNickname('Existing', 'Funny', 'realUser')).toBe('Funny - [realUser]');
	});

	it('preserves Fluxer name resolution when no local nickname exists', () => {
		expect(applyLocalNickname('Existing server nickname', null, 'realUser')).toBe('Existing server nickname');
	});
});

