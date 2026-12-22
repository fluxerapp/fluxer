// SPDX-License-Identifier: AGPL-3.0-or-later

import {createChannelGlyph, WARNING_BADGE_PATH} from '@app/features/ui/components/icons/ChannelGlyph';

export const MatureMediaChannelIcon = createChannelGlyph({
	fill: 'M208,32H80A16,16,0,0,0,64,48V64H48A16,16,0,0,0,32,80V208a16,16,0,0,0,16,16H176a16,16,0,0,0,16-16V192h16a16,16,0,0,0,16-16V48A16,16,0,0,0,208,32ZM80,48H208v69.38l-16.7-16.7a16,16,0,0,0-22.62,0L93.37,176H80Zm96,160H48V80H64v96a16,16,0,0,0,16,16h96ZM104,88a16,16,0,1,1,16,16A16,16,0,0,1,104,88Z',
	badge: WARNING_BADGE_PATH,
	clearCorner: true,
});
