// SPDX-License-Identifier: AGPL-3.0-or-later

import {StatusSlate} from '@app/features/app/components/dialogs/shared/StatusSlate';
import {ChannelHeader} from '@app/features/channel/components/ChannelHeader';
import {ChannelPageHeaderTitle} from '@app/features/channel/components/ChannelPageHeaderTitle';
import {ChannelViewScaffold} from '@app/features/channel/components/channel_view/ChannelViewScaffold';
import {
	NO_ROLES_YOU_CAN_PICK_DESCRIPTOR,
	NOTHING_TO_PICK_TITLE_DESCRIPTOR,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleMessages';
import styles from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoles.module.css';
import {SelfAssignableRolesView} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRolesView';
import Guilds from '@app/features/guild/state/Guilds';
import SelfAssignableRoleEditor from '@app/features/guild/state/SelfAssignableRoleEditor';
import {canOpenSelfAssignableRolesPage} from '@app/features/guild/utils/SelfAssignableRoles';
import {ROLES_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Scroller} from '@app/features/ui/components/Scroller';
import {useFluxerDocumentTitle} from '@app/features/window/hooks/useFluxerDocumentTitle';
import {useLingui} from '@lingui/react/macro';
import {ShieldIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useMemo} from 'react';

interface SelfAssignableRolesPageProps {
	readonly guildId: string;
}

export const SelfAssignableRolesPage: React.FC<SelfAssignableRolesPageProps> = observer(
	function SelfAssignableRolesPage({guildId}) {
		const {i18n} = useLingui();
		const guild = Guilds.getGuild(guildId);
		const available = guild != null && canOpenSelfAssignableRolesPage(guild);
		useEffect(() => {
			if (!available) SelfAssignableRoleEditor.takeOpenRequest(guildId);
		}, [available, guildId]);
		useFluxerDocumentTitle(useMemo(() => [i18n._(ROLES_DESCRIPTOR), guild?.name], [guild?.name, i18n.locale]));
		const headerLeftContent = useMemo(
			() => (
				<ChannelPageHeaderTitle
					icon={ShieldIcon}
					label={i18n._(ROLES_DESCRIPTOR)}
					data-flx="guild.self-assignable-roles.self-assignable-roles-page.header-left-content.channel-page-header-title"
				/>
			),
			[i18n.locale],
		);
		return (
			<ChannelViewScaffold
				header={
					<ChannelHeader
						leftContent={headerLeftContent}
						showMembersToggle={false}
						showPins={false}
						data-flx="guild.self-assignable-roles.self-assignable-roles-page.channel-header"
					/>
				}
				chatArea={
					available ? (
						<Scroller
							className={styles.pageScroller}
							key={guildId}
							data-flx="guild.self-assignable-roles.self-assignable-roles-page.page-scroller"
						>
							<SelfAssignableRolesView
								guildId={guildId}
								data-flx="guild.self-assignable-roles.self-assignable-roles-page.self-assignable-roles-view"
							/>
						</Scroller>
					) : (
						<div
							className={styles.unavailable}
							data-flx="guild.self-assignable-roles.self-assignable-roles-page.unavailable"
						>
							<StatusSlate
								Icon={ShieldIcon}
								title={i18n._(NOTHING_TO_PICK_TITLE_DESCRIPTOR)}
								description={i18n._(NO_ROLES_YOU_CAN_PICK_DESCRIPTOR)}
								data-flx="guild.self-assignable-roles.self-assignable-roles-page.status-slate"
							/>
						</div>
					)
				}
				data-flx="guild.self-assignable-roles.self-assignable-roles-page.channel-view-scaffold"
			/>
		);
	},
);
