// SPDX-License-Identifier: AGPL-3.0-or-later

import {SettingsSection} from '@app/features/app/components/dialogs/shared/SettingsSection';
import Progress from '@app/features/mods/quest/Progress';
import {openQuest, QUEST_TITLE} from '@app/features/mods/quest/QuestButton';
import rowStyles from '@app/features/theme_settings/ThemesTab.module.css';
import {Button} from '@app/features/ui/button/Button';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {observer} from 'mobx-react-lite';
import type React from 'react';

export const ModLevelsSection: React.FC = observer(() => (
	<SettingsSection
		id="mods-levels"
		title={QUEST_TITLE}
		description="Earn XP for chatting, calls, challenges and fights. Your progress is kept on this device, and only you can see it."
		actions={
			<Button variant="secondary" small onClick={openQuest} data-flx="mods.quest.mod-levels-section.button.open">
				Open
			</Button>
		}
		data-flx="mods.quest.mod-levels-section.settings-section"
	>
		<div className={rowStyles.stack} data-flx="mods.quest.mod-levels-section.stack">
			<Switch
				label="Levels"
				description="Shows your level by your name and counts XP. Turning this off keeps what you have earned."
				value={Progress.isShown}
				onChange={Progress.setShown}
				data-flx="mods.quest.mod-levels-section.switch.levels"
			/>
			<Switch
				label="Level-up effects"
				description="Celebrates new levels and finished challenges on screen. There is less movement when reduced motion is on."
				value={Progress.hasEffects}
				disabled={!Progress.isShown}
				onChange={Progress.setEffects}
				data-flx="mods.quest.mod-levels-section.switch.effects"
			/>
		</div>
	</SettingsSection>
));
