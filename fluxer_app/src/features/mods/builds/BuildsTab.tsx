// SPDX-License-Identifier: AGPL-3.0-or-later

import {SettingsSection} from '@app/features/app/components/dialogs/shared/SettingsSection';
import {SettingsTabContainer, SettingsTabContent} from '@app/features/app/components/dialogs/shared/SettingsTabLayout';
import styles from '@app/features/mods/builds/BuildsTab.module.css';
import ModBuilds from '@app/features/mods/builds/ModBuilds';
import SharedLibrary, {type SharedItem} from '@app/features/mods/builds/SharedLibrary';
import rowStyles from '@app/features/theme_settings/ThemesTab.module.css';
import {Button} from '@app/features/ui/button/Button';
import {Input} from '@app/features/ui/components/form/FormInput';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {openExternalUrl} from '@app/features/ui/utils/NativeUtils';
import inlineStyles from '@app/features/user/components/modals/tabs/TabInline.module.css';
import {type ModBuild, SHARED_LIBRARY_FOLDER} from '@fluxer/desktop_ipc/src/ModBuildsContract';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useState} from 'react';

const SHORT_LIST = 5;

function formatDate(iso: string): string {
	const date = new Date(iso);
	return Number.isNaN(date.getTime())
		? ''
		: date.toLocaleString(undefined, {month: 'short', day: 'numeric', hour: 'numeric', minute: '2-digit'});
}

function formatMegabytes(bytes: number): string {
	return `${(bytes / 1024 / 1024).toFixed(1)} MB`;
}

const Progress: React.FC<{id: string}> = observer(({id}) => {
	const {progress} = ModBuilds;
	const known = progress?.id === id && progress.totalBytes > 0;
	const share = known ? progress.doneBytes / progress.totalBytes : 0;
	return (
		<div data-flx="mods.builds-tab.progress">
			<span className={rowStyles.rowDescription} data-flx="mods.builds-tab.progress.text">
				{known
					? `Downloading ${formatMegabytes(progress.doneBytes)} of ${formatMegabytes(progress.totalBytes)}`
					: 'Checking what changed…'}
			</span>
			<div className={styles.progress} data-flx="mods.builds-tab.progress.track">
				<div
					className={styles.progressBar}
					style={{transform: `scaleX(${share})`}}
					data-flx="mods.builds-tab.progress.bar"
				/>
			</div>
		</div>
	);
});

const CurrentBuild: React.FC = observer(() => {
	const {current, update, state, busyId} = ModBuilds;
	if (!current) return null;
	const isUpdating = update !== null && busyId === update.id;
	return (
		<>
			{state?.failed ? (
				<p className={rowStyles.rowWarning} data-flx="mods.builds-tab.current.failed">
					“{state.failed.title}” didn't start, so Fluxer went back to a version that works.
				</p>
			) : null}
			<div className={styles.current} data-flx="mods.builds-tab.current.box">
				<div className={rowStyles.rowText} data-flx="mods.builds-tab.current.text">
					<p className={styles.currentTitle} data-flx="mods.builds-tab.current.title">
						{current.title}
					</p>
					<span className={rowStyles.rowDescription} data-flx="mods.builds-tab.current.version">
						{`Version ${current.version || 'unknown'} from ${current.repo}`}
					</span>
					{update ? (
						<span className={rowStyles.rowDescription} data-flx="mods.builds-tab.current.update">
							{`Update ready: ${update.title}`}
						</span>
					) : null}
					{isUpdating ? <Progress id={update.id} data-flx="mods.builds-tab.current.progress" /> : null}
				</div>
				{update ? (
					<Button
						small
						submitting={isUpdating}
						disabled={busyId !== null && !isUpdating}
						onClick={() => void ModBuilds.updateNow(update)}
						data-flx="mods.builds-tab.current.button.update"
					>
						Update and restart
					</Button>
				) : (
					<Button
						variant="secondary"
						small
						onClick={() => void ModBuilds.refresh()}
						data-flx="mods.builds-tab.current.button.check"
					>
						Check for updates
					</Button>
				)}
			</div>
		</>
	);
});

const BuildRow: React.FC<{build: ModBuild}> = observer(({build}) => {
	const [open, setOpen] = useState(false);
	const {busyId, current, state} = ModBuilds;
	const isBuiltIn = build.repo === state?.home && build.version === state.builtInVersion;
	const isRunning = current?.id === build.id || (isBuiltIn && current?.id === null);
	const isReady = isBuiltIn || ModBuilds.isInstalled(build.id);
	const isBusy = busyId === build.id;
	return (
		<div className={rowStyles.row} data-flx="mods.builds-tab.build-row">
			<div className={rowStyles.rowText} data-flx="mods.builds-tab.build-row.text">
				<span className={rowStyles.rowLabel} data-flx="mods.builds-tab.build-row.title">
					{build.title}
				</span>
				<span className={rowStyles.rowDescription} data-flx="mods.builds-tab.build-row.date">
					{[formatDate(build.publishedAt), `version ${build.version}`].filter(Boolean).join(', ')}
				</span>
				{isBusy ? <Progress id={build.id} data-flx="mods.builds-tab.build-row.progress" /> : null}
				{open ? (
					<pre className={styles.notes} data-flx="mods.builds-tab.build-row.notes">
						{build.notes || 'No notes.'}
					</pre>
				) : null}
			</div>
			<div className={rowStyles.rowControls} data-flx="mods.builds-tab.build-row.controls">
				<Button
					variant="secondary"
					small
					aria-expanded={open}
					aria-label={`What changed in ${build.title}`}
					onClick={() => setOpen(!open)}
					data-flx="mods.builds-tab.build-row.button.notes"
				>
					{open ? 'Hide changes' : 'Changes'}
				</Button>
				{isRunning ? (
					<span className={rowStyles.rowDescription} data-flx="mods.builds-tab.build-row.running">
						In use
					</span>
				) : null}
				{!isRunning && isReady ? (
					<>
						{isBuiltIn ? null : (
							<Button
								variant="secondary"
								small
								aria-label={`Delete ${build.title}`}
								onClick={() => void ModBuilds.remove(build.id)}
								data-flx="mods.builds-tab.build-row.button.delete"
							>
								Delete
							</Button>
						)}
						<Button
							small
							aria-label={`Switch to ${build.title} and restart`}
							onClick={() => void ModBuilds.switchTo(isBuiltIn ? null : build.id)}
							data-flx="mods.builds-tab.build-row.button.switch"
						>
							Switch
						</Button>
					</>
				) : null}
				{!isRunning && !isReady ? (
					<Button
						small
						submitting={isBusy}
						disabled={busyId !== null && !isBusy}
						aria-label={`Download ${build.title}`}
						onClick={() => void ModBuilds.download(build)}
						data-flx="mods.builds-tab.build-row.button.download"
					>
						Download
					</Button>
				) : null}
			</div>
		</div>
	);
});

const RepoBuilds: React.FC<{repo: string}> = observer(({repo}) => {
	const [showAll, setShowAll] = useState(false);
	const list = ModBuilds.lists[repo];
	const builds = list?.builds ?? [];
	return (
		<div className={styles.group} data-flx="mods.builds-tab.repo-builds">
			<p className={rowStyles.fieldLabel} data-flx="mods.builds-tab.repo-builds.name">
				{repo}
			</p>
			{list?.error ? (
				<p className={rowStyles.note} data-flx="mods.builds-tab.repo-builds.error">
					{list.error}
				</p>
			) : null}
			{!list?.error && builds.length === 0 ? (
				<p className={rowStyles.note} data-flx="mods.builds-tab.repo-builds.empty">
					{list && !list.loading ? 'No builds published yet.' : 'Loading…'}
				</p>
			) : null}
			<div className={rowStyles.list} data-flx="mods.builds-tab.repo-builds.list">
				{(showAll ? builds : builds.slice(0, SHORT_LIST)).map((build) => (
					<BuildRow key={build.id} build={build} data-flx="mods.builds-tab.repo-builds.build-row" />
				))}
			</div>
			{builds.length > SHORT_LIST ? (
				<div data-flx="mods.builds-tab.repo-builds.more">
					<Button
						variant="secondary"
						small
						onClick={() => setShowAll(!showAll)}
						data-flx="mods.builds-tab.repo-builds.button.more"
					>
						{showAll ? 'Show fewer' : `Show all ${builds.length}`}
					</Button>
				</div>
			) : null}
		</div>
	);
});

/** The version that came with the full download, for when it isn't one of the published builds listed below it. */
const BuiltInRow: React.FC = observer(() => {
	const {state} = ModBuilds;
	if (!state?.active) return null;
	const isListed = ModBuilds.lists[state.home]?.builds.some((build) => build.version === state.builtInVersion);
	if (isListed) return null;
	return (
		<div className={rowStyles.row} data-flx="mods.builds-tab.built-in-row">
			<div className={rowStyles.rowText} data-flx="mods.builds-tab.built-in-row.text">
				<span className={rowStyles.rowLabel} data-flx="mods.builds-tab.built-in-row.title">
					Built-in version
				</span>
				<span className={rowStyles.rowDescription} data-flx="mods.builds-tab.built-in-row.version">
					{`Came with your full download, version ${state.builtInVersion}`}
				</span>
			</div>
			<div className={rowStyles.rowControls} data-flx="mods.builds-tab.built-in-row.controls">
				<Button
					small
					aria-label="Switch to the built-in version and restart"
					onClick={() => void ModBuilds.switchTo(null)}
					data-flx="mods.builds-tab.built-in-row.button.switch"
				>
					Switch
				</Button>
			</div>
		</div>
	);
});

const SharedCard: React.FC<{item: SharedItem}> = observer(({item}) => {
	const status = SharedLibrary.status(item);
	const isBusy = SharedLibrary.busyKey === item.key;
	return (
		<div className={styles.card} data-flx="mods.builds-tab.shared-card">
			{item.previewUrl ? (
				<img className={styles.preview} src={item.previewUrl} alt="" data-flx="mods.builds-tab.shared-card.preview" />
			) : (
				<div className={styles.preview} aria-hidden data-flx="mods.builds-tab.shared-card.swatches">
					{item.colors.map((color) => (
						<span
							key={color}
							className={styles.swatch}
							style={{backgroundColor: color}}
							data-flx="mods.builds-tab.shared-card.swatch"
						/>
					))}
				</div>
			)}
			<div className={styles.cardBody} data-flx="mods.builds-tab.shared-card.body">
				<span className={rowStyles.rowLabel} data-flx="mods.builds-tab.shared-card.name">
					{item.name}
				</span>
				<span className={rowStyles.rowDescription} data-flx="mods.builds-tab.shared-card.author">
					{`${item.kind === 'mod' ? 'Mod' : 'Theme'} from ${item.author}`}
				</span>
				{item.description ? (
					<span className={rowStyles.rowDescription} data-flx="mods.builds-tab.shared-card.description">
						{item.description}
					</span>
				) : null}
				<div className={styles.cardActions} data-flx="mods.builds-tab.shared-card.actions">
					{status === 'added' ? null : (
						<Button
							small
							submitting={isBusy}
							disabled={SharedLibrary.busyKey !== null && !isBusy}
							aria-label={status === 'changed' ? `Update ${item.name}` : `Add ${item.name}`}
							onClick={() => void SharedLibrary.add(item)}
							data-flx="mods.builds-tab.shared-card.button.add"
						>
							{status === 'changed' ? 'Update' : 'Add'}
						</Button>
					)}
					{status === 'new' ? null : (
						<Switch
							compact
							ariaLabel={`Use ${item.name}`}
							value={SharedLibrary.isOn(item)}
							onChange={(on) => void SharedLibrary.setOn(item, on)}
							data-flx="mods.builds-tab.shared-card.switch"
						/>
					)}
				</div>
			</div>
		</div>
	);
});

const PeopleSection: React.FC = observer(() => {
	const [text, setText] = useState('');
	const [adding, setAdding] = useState(false);
	const add = async () => {
		setAdding(true);
		try {
			if (await ModBuilds.addSource(text)) {
				setText('');
				void SharedLibrary.refresh();
			}
		} finally {
			setAdding(false);
		}
	};
	return (
		<SettingsSection
			id="builds-people"
			title="People you follow"
			description="Add a friend's GitHub fork to see their builds and themes here. Only add people you trust: a build runs inside your signed-in Fluxer and could read your messages or act as you."
			data-flx="mods.builds-tab.people.settings-section"
		>
			<div className={rowStyles.stack} data-flx="mods.builds-tab.people.stack">
				<form
					className={styles.addSource}
					onSubmit={(event) => {
						event.preventDefault();
						if (text.trim() && !adding) void add();
					}}
					data-flx="mods.builds-tab.people.form"
				>
					<div className={styles.addSourceInput} data-flx="mods.builds-tab.people.input-wrapper">
						<Input
							label="GitHub fork"
							placeholder="name/fluxer or a GitHub link"
							value={text}
							onChange={(event) => setText(event.target.value)}
							data-flx="mods.builds-tab.people.input"
						/>
					</div>
					<Button
						type="submit"
						submitting={adding}
						disabled={!text.trim()}
						data-flx="mods.builds-tab.people.button.add"
					>
						Add
					</Button>
				</form>
				<div className={rowStyles.list} data-flx="mods.builds-tab.people.list">
					{ModBuilds.state?.sources.map((repo) => (
						<div key={repo} className={rowStyles.row} data-flx="mods.builds-tab.people.row">
							<div className={rowStyles.rowText} data-flx="mods.builds-tab.people.row-text">
								<span className={rowStyles.rowLabel} data-flx="mods.builds-tab.people.row-label">
									{repo}
								</span>
							</div>
							<Button
								variant="secondary"
								small
								aria-label={`Remove ${repo}`}
								onClick={() => void ModBuilds.removeSource(repo).then(() => SharedLibrary.refresh())}
								data-flx="mods.builds-tab.people.button.remove"
							>
								Remove
							</Button>
						</div>
					))}
				</div>
			</div>
		</SettingsSection>
	);
});

const BuildsSections: React.FC = observer(() => {
	const isAvailable = ModBuilds.api !== null;
	useEffect(() => {
		if (isAvailable) void ModBuilds.refresh().then(() => SharedLibrary.refresh());
	}, [isAvailable]);
	if (!isAvailable) {
		return (
			<p className={rowStyles.note} data-flx="mods.builds-tab.unavailable">
				Builds need the desktop app made from this version of Fluxer. If you're in it already, get the latest full
				download once, and this page will work from then on.
			</p>
		);
	}
	const home = ModBuilds.state?.home;
	return (
		<>
			<SettingsSection id="builds-current" title="This build" data-flx="mods.builds-tab.current.settings-section">
				<CurrentBuild data-flx="mods.builds-tab.current" />
			</SettingsSection>
			<SettingsSection
				id="builds-list"
				title="All builds"
				description="Downloads only get the parts that changed. Switching restarts Fluxer, and if a build doesn't start, it goes back by itself."
				data-flx="mods.builds-tab.list.settings-section"
			>
				<BuiltInRow data-flx="mods.builds-tab.list.built-in-row" />
				{ModBuilds.repos.map((repo) => (
					<RepoBuilds key={repo} repo={repo} data-flx="mods.builds-tab.list.repo-builds" />
				))}
			</SettingsSection>
			<SettingsSection
				id="builds-themes"
				title="Shared theme library"
				description="Themes and mods from you and the people you follow. They can change how Fluxer looks and sounds, but can't run code."
				actions={
					<>
						<Button
							variant="secondary"
							small
							submitting={SharedLibrary.loading}
							onClick={() => void SharedLibrary.refresh()}
							data-flx="mods.builds-tab.themes.button.refresh"
						>
							Refresh
						</Button>
						{home ? (
							<Button
								variant="secondary"
								small
								onClick={() => void openExternalUrl(`https://github.com/${home}/upload/main/${SHARED_LIBRARY_FOLDER}`)}
								data-flx="mods.builds-tab.themes.button.share"
							>
								Share a theme
							</Button>
						) : null}
					</>
				}
				data-flx="mods.builds-tab.themes.settings-section"
			>
				{Object.entries(SharedLibrary.errors).map(([repo, error]) => (
					<p key={repo} className={rowStyles.note} data-flx="mods.builds-tab.themes.error">
						{`${repo}: ${error}`}
					</p>
				))}
				{SharedLibrary.items.length === 0 ? (
					<p className={rowStyles.note} data-flx="mods.builds-tab.themes.empty">
						{SharedLibrary.loading ? 'Loading…' : 'Nothing shared yet.'}
					</p>
				) : null}
				<div className={styles.library} data-flx="mods.builds-tab.themes.grid">
					{SharedLibrary.items.map((item) => (
						<SharedCard key={item.key} item={item} data-flx="mods.builds-tab.themes.card" />
					))}
				</div>
			</SettingsSection>
			<PeopleSection data-flx="mods.builds-tab.people-section" />
			<SettingsSection
				id="builds-publish"
				title="Publish your own"
				description="Anyone can do this from their own fork, without changing yours."
				data-flx="mods.builds-tab.publish.settings-section"
			>
				<ol className={styles.steps} data-flx="mods.builds-tab.publish.steps">
					<li data-flx="mods.builds-tab.publish.step-fork">Fork {home} on GitHub.</li>
					<li data-flx="mods.builds-tab.publish.step-actions">
						Open the Actions tab in the fork and turn workflows on. GitHub leaves them off in new forks.
					</li>
					<li data-flx="mods.builds-tab.publish.step-build">
						Push a change to the interface, or run “publish mods interface” from the Actions tab. The build shows up in
						this list a few minutes later.
					</li>
					<li data-flx="mods.builds-tab.publish.step-themes">
						For a theme, put the .css file or mod .zip in the {SHARED_LIBRARY_FOLDER} folder. A picture with the same
						name becomes its preview. No build needed.
					</li>
					<li data-flx="mods.builds-tab.publish.step-follow">
						Ask your friends to add your fork under “People you follow”.
					</li>
				</ol>
			</SettingsSection>
		</>
	);
});

export const BuildsTab: React.FC = observer(() => (
	<SettingsTabContainer data-flx="mods.builds-tab.settings-tab-container">
		<SettingsTabContent data-flx="mods.builds-tab.settings-tab-content">
			<BuildsSections data-flx="mods.builds-tab.builds-sections" />
		</SettingsTabContent>
	</SettingsTabContainer>
));

export const BuildsInlineContent: React.FC = observer(() => (
	<div className={inlineStyles.container} data-flx="mods.builds-tab.builds-inline-content.div">
		<BuildsSections data-flx="mods.builds-tab.builds-inline-content.builds-sections" />
	</div>
));
