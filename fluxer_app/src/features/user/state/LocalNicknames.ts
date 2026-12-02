// SPDX-License-Identifier: AGPL-3.0-or-later

import SelectedGuild from '@app/features/navigation/state/SelectedGuild';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {getElectronAPI} from '@app/features/ui/utils/NativeUtils';
import {LocalNicknameCache, type LocalNicknameStorage} from '@app/features/user/state/LocalNicknameCache';
import {reaction} from 'mobx';

const logger = new Logger('LocalNicknames');
const electronApi = getElectronAPI();
const storage: LocalNicknameStorage | null =
	electronApi?.readLocalNicknames && electronApi.writeLocalNickname
		? {
				read: (guildId) => electronApi.readLocalNicknames!(guildId),
				write: (guildId, userId, nickname) => electronApi.writeLocalNickname!(guildId, userId, nickname),
			}
		: null;

const LocalNicknames = new LocalNicknameCache(storage);

reaction(
	() => SelectedGuild.selectedGuildId,
	(guildId) => {
		void LocalNicknames.loadGuild(guildId).catch((error) => {
			logger.error(`Failed to load local nicknames for guild ${guildId ?? 'none'}`, error);
		});
	},
	{fireImmediately: true},
);

export default LocalNicknames;

