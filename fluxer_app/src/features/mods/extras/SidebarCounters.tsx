// SPDX-License-Identifier: AGPL-3.0-or-later

import Guilds from '@app/features/guild/state/Guilds';
import Extras from '@app/features/mods/extras/Extras';
import styles from '@app/features/mods/extras/Extras.module.css';
import Presence from '@app/features/presence/state/Presence';
import Relationships from '@app/features/relationship/state/Relationships';
import {StatusTypes} from '@fluxer/constants/src/StatusConstants';
import {RelationshipTypes} from '@fluxer/constants/src/UserConstants';
import {observer} from 'mobx-react-lite';

const FriendsOnline = observer(function FriendsOnline() {
	const online = Relationships.relationshipList.filter(
		({id, type}) => type === RelationshipTypes.FRIEND && Presence.getStatus(id) !== StatusTypes.OFFLINE,
	).length;
	return (
		<span className={styles.counter} data-flx="mods.extras.sidebar-counters.friends-online">
			<span className={styles.onlineDot} aria-hidden data-flx="mods.extras.sidebar-counters.online-dot" />
			<span data-flx="mods.extras.sidebar-counters.friends-online-text">{`${online} online`}</span>
		</span>
	);
});

const ServerCount = observer(function ServerCount() {
	const servers = Guilds.getGuilds().length;
	return (
		<span className={styles.counter} data-flx="mods.extras.sidebar-counters.server-count">
			{`${servers} ${servers === 1 ? 'server' : 'servers'}`}
		</span>
	);
});

export const SidebarCounters = observer(function SidebarCounters() {
	const showFriends = Extras.isOn('friendsOnline');
	const showServers = Extras.isOn('serverCount');
	if (!showFriends && !showServers) return null;
	return (
		<div className={styles.counters} data-flx="mods.extras.sidebar-counters.counters">
			{showFriends ? <FriendsOnline data-flx="mods.extras.sidebar-counters.friends" /> : null}
			{showServers ? <ServerCount data-flx="mods.extras.sidebar-counters.servers" /> : null}
		</div>
	);
});
