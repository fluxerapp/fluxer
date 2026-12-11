// SPDX-License-Identifier: AGPL-3.0-or-later

import ExpressionPicker from '@app/features/emoji/state/ExpressionPicker';
import Navigation from '@app/features/navigation/state/Navigation';
import ActiveComposer from '@app/features/threads/state/ActiveComposer';

export function openFavoritesPicker(): void {
	const channelId = Navigation.channelId;
	if (channelId) ExpressionPicker.open(ActiveComposer.resolve(channelId), 'memes');
}
