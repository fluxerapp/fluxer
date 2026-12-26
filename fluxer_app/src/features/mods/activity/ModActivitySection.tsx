// SPDX-License-Identifier: AGPL-3.0-or-later

import {SettingsSection} from '@app/features/app/components/dialogs/shared/SettingsSection';
import ModActivity from '@app/features/mods/activity/ModActivity';
import styles from '@app/features/mods/ModsTab.module.css';
import rowStyles from '@app/features/theme_settings/ThemesTab.module.css';
import {Button} from '@app/features/ui/button/Button';
import {Combobox} from '@app/features/ui/components/form/FormCombobox';
import {Input} from '@app/features/ui/components/form/FormInput';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {getElectronAPI} from '@app/features/ui/utils/NativeUtils';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useState} from 'react';

function titleFromProcess(process: string): string {
	return process
		.replace(/\.exe$/iu, '')
		.replace(/[-_]+/gu, ' ')
		.trim();
}

const AddProgram: React.FC = observer(() => {
	const [programs, setPrograms] = useState<ReadonlyArray<string> | null>(null);
	const [loading, setLoading] = useState(false);
	const [process, setProcess] = useState('');
	const [name, setName] = useState('');
	const load = async () => {
		setLoading(true);
		try {
			setPrograms((await getElectronAPI()?.modActivity?.listPrograms()) ?? []);
		} catch {
			setPrograms([]);
		} finally {
			setLoading(false);
		}
	};
	if (programs === null) {
		return (
			<div data-flx="mods.mod-activity-section.add-program.start">
				<Button
					variant="secondary"
					small
					submitting={loading}
					onClick={() => void load()}
					data-flx="mods.mod-activity-section.add-program.button.load"
				>
					Add a game that isn't found
				</Button>
			</div>
		);
	}
	const close = () => {
		setPrograms(null);
		setProcess('');
		setName('');
	};
	return (
		<div className={rowStyles.stack} data-flx="mods.mod-activity-section.add-program.stack">
			<Combobox<string>
				label="Open the game, then pick it here"
				value={process}
				options={programs.map((program) => ({value: program, label: program}))}
				onChange={(value) => {
					setProcess(value);
					setName(titleFromProcess(value));
				}}
				data-flx="mods.mod-activity-section.add-program.combobox"
			/>
			<Input
				label="Name to show"
				value={name}
				maxLength={100}
				onChange={(event) => setName(event.target.value)}
				data-flx="mods.mod-activity-section.add-program.input"
			/>
			<div className={styles.filePicker} data-flx="mods.mod-activity-section.add-program.actions">
				<Button
					small
					disabled={!process || !name.trim()}
					onClick={() => {
						ModActivity.addProgram({process: process.toLowerCase(), name: name.trim()});
						close();
					}}
					data-flx="mods.mod-activity-section.add-program.button.save"
				>
					Add game
				</Button>
				<Button
					variant="secondary"
					small
					onClick={() => void load()}
					submitting={loading}
					data-flx="mods.mod-activity-section.add-program.button.refresh"
				>
					Refresh list
				</Button>
				<Button
					variant="secondary"
					small
					onClick={close}
					data-flx="mods.mod-activity-section.add-program.button.cancel"
				>
					Cancel
				</Button>
			</div>
		</div>
	);
});

export const ModActivitySection: React.FC = observer(() => {
	const {settings, detectedGame, canDetectGames, wanted} = ModActivity;
	const isHidden = detectedGame !== null && settings.hidden.includes(detectedGame);
	const otherHidden = settings.hidden.filter((name) => name !== detectedGame);
	return (
		<SettingsSection
			id="mods-activity"
			title="Activity status"
			description="Shows what you're doing as your custom status, so everyone who can see your profile sees it, whatever app they use. Your own status comes back afterwards."
			data-flx="mods.mod-activity-section.settings-section"
		>
			<div className={rowStyles.stack} data-flx="mods.mod-activity-section.stack">
				<Switch
					label="Show the game I'm playing"
					description={
						canDetectGames
							? 'Finds Steam games and popular games from other launchers. You can add the rest yourself.'
							: 'Needs the latest full download of this desktop app.'
					}
					value={settings.showGames && canDetectGames}
					disabled={!canDetectGames}
					onChange={(showGames) => ModActivity.update({showGames})}
					data-flx="mods.mod-activity-section.switch.games"
				/>
				<Switch
					label="Show the mod music I'm listening to"
					description="Only while no game is showing."
					value={settings.showMusic}
					onChange={(showMusic) => ModActivity.update({showMusic})}
					data-flx="mods.mod-activity-section.switch.music"
				/>
				{settings.showGames || settings.showMusic ? (
					<p className={rowStyles.note} data-flx="mods.mod-activity-section.now-showing">
						{wanted ? `Showing now: ${wanted.emojiName} ${wanted.text}` : 'Nothing to show right now.'}
					</p>
				) : null}
				{settings.showGames && detectedGame ? (
					<div data-flx="mods.mod-activity-section.hide-current">
						<Button
							variant="secondary"
							small
							onClick={() => ModActivity.setHidden(detectedGame, !isHidden)}
							data-flx="mods.mod-activity-section.button.hide-current"
						>
							{isHidden ? `Show ${detectedGame} again` : `Never show ${detectedGame}`}
						</Button>
					</div>
				) : null}
				{settings.showGames && (settings.programs.length > 0 || otherHidden.length > 0) ? (
					<div className={rowStyles.list} data-flx="mods.mod-activity-section.list">
						{settings.programs.map((program) => (
							<div key={program.process} className={rowStyles.row} data-flx="mods.mod-activity-section.program-row">
								<div className={rowStyles.rowText} data-flx="mods.mod-activity-section.program-text">
									<span className={rowStyles.rowLabel} data-flx="mods.mod-activity-section.program-name">
										{program.name}
									</span>
									<span className={rowStyles.rowMeta} data-flx="mods.mod-activity-section.program-process">
										{program.process}
									</span>
								</div>
								<Button
									variant="secondary"
									small
									aria-label={`Remove ${program.name}`}
									onClick={() => ModActivity.removeProgram(program.process)}
									data-flx="mods.mod-activity-section.button.remove-program"
								>
									Remove
								</Button>
							</div>
						))}
						{otherHidden.map((name) => (
							<div key={name} className={rowStyles.row} data-flx="mods.mod-activity-section.hidden-row">
								<div className={rowStyles.rowText} data-flx="mods.mod-activity-section.hidden-text">
									<span className={rowStyles.rowLabel} data-flx="mods.mod-activity-section.hidden-name">
										{name}
									</span>
									<span className={rowStyles.rowDescription} data-flx="mods.mod-activity-section.hidden-note">
										Never shown
									</span>
								</div>
								<Button
									variant="secondary"
									small
									aria-label={`Show ${name} again`}
									onClick={() => ModActivity.setHidden(name, false)}
									data-flx="mods.mod-activity-section.button.unhide"
								>
									Show again
								</Button>
							</div>
						))}
					</div>
				) : null}
				{settings.showGames && canDetectGames ? <AddProgram data-flx="mods.mod-activity-section.add-program" /> : null}
			</div>
		</SettingsSection>
	);
});
