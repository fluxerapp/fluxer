// SPDX-License-Identifier: AGPL-3.0-or-later

import * as AccessibilityCommands from '@app/features/accessibility/commands/AccessibilityCommands';
import Accessibility from '@app/features/accessibility/state/Accessibility';
import {SettingsSection} from '@app/features/app/components/dialogs/shared/SettingsSection';
import {SettingsTabContainer, SettingsTabContent} from '@app/features/app/components/dialogs/shared/SettingsTabLayout';
import {HelpCenterArticleSlug} from '@app/features/app/config/HelpCenterConstants';
import {DESKTOP_DOWNLOAD_URL} from '@app/features/app/config/I18nDisplayConstants';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import Updater from '@app/features/app/state/Updater';
import {exportFavorites, pickAndImportFavorites} from '@app/features/favorites/commands/FavoritesTransferCommands';
import {hasFavoritesShortcut} from '@app/features/favorites/components/FavoriteDisplay';
import {
	copiesStatusIcon,
	copiesStatusText,
	relativeTime,
	UP_TO_DATE_DESCRIPTOR,
} from '@app/features/favorites/components/FavoritesCopiesStatus';
import {FavoritesLibrary} from '@app/features/favorites/components/FavoritesLibrary';
import {
	COPIES_DESKTOP_ONLY_DESCRIPTOR,
	COPIES_ON_THIS_COMPUTER_DESCRIPTOR,
	EXPORT_FAVORITES_DESCRIPTOR,
	FAVORITES_DISPLAY_DESCRIPTOR,
	FAVORITES_TRANSFER_DESCRIPTOR,
	GET_DESKTOP_APP_DESCRIPTOR,
	HOW_FAVORITES_WORKS_DESCRIPTOR,
	IMPORT_FAVORITES_DESCRIPTOR,
	LEARN_MORE_DESCRIPTOR,
	OPEN_FAVORITES_DESCRIPTOR,
	RESTORED_FILES_DESCRIPTOR,
	TRANSFER_PREPARING_DESCRIPTOR,
	TRANSFER_PROGRESS_DESCRIPTOR,
} from '@app/features/favorites/components/FavoritesMessages';
import styles from '@app/features/favorites/components/FavoritesSettings.module.css';
import FavoriteItems from '@app/features/favorites/state/FavoriteItems';
import FavoritesCopies from '@app/features/favorites/state/FavoritesCopies';
import {favoriteFileSize} from '@app/features/favorites/utils/FavoriteFileSize';
import {FavoritesTransfer} from '@app/features/favorites/utils/FavoritesFiles';
import {CANCEL_DESCRIPTOR, TRY_AGAIN_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {openExternalUrlWithWarning} from '@app/features/messaging/utils/ExternalLinkUtils';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {KeybindHint} from '@app/features/ui/keybind_hint/KeybindHint';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import * as HelpCenterUtils from '@app/features/ui/utils/HelpCenterUtils';
import {isDesktop} from '@app/features/ui/utils/NativeUtils';
import {WarningAlert} from '@app/features/ui/warning_alert/WarningAlert';
import inlineStyles from '@app/features/user/components/modals/tabs/TabInline.module.css';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {DesktopIcon, QuestionIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useId} from 'react';

const OPEN_FOLDER_DESCRIPTOR = msg({
	message: 'Open folder',
	comment: 'Button that opens the folder with copies of favorites.',
});
const CHOOSE_FOLDER_DESCRIPTOR = msg({
	message: 'Choose folder',
	comment: 'Button that picks the folder for copies of favorites.',
});
const PAUSE_DESCRIPTOR = msg({message: 'Pause', comment: 'Button that pauses copying favorites to this computer.'});
const RESUME_DESCRIPTOR = msg({message: 'Resume', comment: 'Button that resumes copying favorites to this computer.'});
const KEEP_COPIES_DESCRIPTOR = msg({
	message: 'Keep copies on this computer',
	comment: 'Switch in Favorites settings in the desktop app.',
});
const KEEP_COPIES_TEXT_DESCRIPTOR = msg({
	message:
		'Fluxer copies every favorite into a folder you choose and updates the folder when you add or remove favorites. If the original file of a favorite is no longer available, you can restore it from its copy in that folder.',
	comment: 'Description of the switch that keeps copies of favorites on this computer.',
});
const TURNED_OFF_DESCRIPTOR = msg({
	message: 'Copying is off. Your folder and the files in it are still there.',
	comment: 'Shown under the copies switch while it is off and a folder exists.',
});
const REMOVED_NOTE_DESCRIPTOR = msg({
	message:
		'When you remove a favorite, its copy moves to the Removed folder in this folder and is deleted after 30 days.',
	comment: 'Note under the copies folder in Favorites settings.',
});
const STATUS_DESCRIPTOR = msg({message: 'Status', comment: 'Label of the copies status in Favorites settings.'});
const FILES_DESCRIPTOR = msg({message: 'Files', comment: 'Label of how many copies are on this computer.'});
const ON_DISK_DESCRIPTOR = msg({message: 'On disk', comment: 'Label of how much space the copies use.'});
const LAST_COPIED_DESCRIPTOR = msg({
	message: 'Last copied',
	comment: 'Label of when the copies on this computer were last brought up to date.',
});
const NEVER_DESCRIPTOR = msg({message: 'Not yet', comment: 'Shown when the copies were never brought up to date.'});
const RESTORE_BANNER_TITLE_DESCRIPTOR = msg({
	message: 'Missing files',
	comment: 'Title of the banner in Favorites settings in the desktop app when original files of favorites are gone.',
});
const RESTORE_BANNER_DESCRIPTOR = msg({
	message:
		'{count, plural, one {The original file of # favorite is no longer available. You can restore it from the copy on this computer.} other {The original files of # favorites are no longer available. You can restore them from the copies on this computer.}}',
	comment: 'Banner in Favorites settings in the desktop app when files are missing and local copies exist.',
});
const RESTORE_ALL_DESCRIPTOR = msg({
	message: 'Restore all',
	comment: 'Button that uploads every missing favorite file again from this computer.',
});
const RESTORING_DESCRIPTOR = msg({
	message: 'Restoring {done, number} of {total, number}',
	comment: 'Progress while missing favorite files are uploaded again.',
});
const COPIES_NEED_UPDATE_DESCRIPTOR = msg({
	message: 'Update the desktop app to keep a copy of every favorite in a folder you choose.',
	comment:
		'Note in Favorites settings in an older desktop app that cannot keep copies of favorites yet, under the heading Copies on this computer.',
});
const CHECK_FOR_UPDATES_DESCRIPTOR = msg({
	message: 'Check for updates',
	comment: 'Button in Favorites settings in an older desktop app that looks for a desktop app update.',
});
const EXPORT_AND_IMPORT_TEXT_DESCRIPTOR = msg({
	message:
		"An export is a single .zip with every file and a list of names, tags and where each one came from. Importing it doesn't need the original messages or links and skips anything you already have.",
	comment: 'Description of export and import in Favorites settings.',
});
const SHOW_IN_SUGGESTIONS_DESCRIPTOR = msg({
	message: 'Show favorites in suggestions',
	comment: 'Switch that shows favorites next to emojis when typing a colon.',
});
const SHOW_IN_SUGGESTIONS_TEXT_DESCRIPTOR = msg({
	message: 'When you type a colon and a word in the message box, matching favorites show up next to emojis.',
	comment: 'Description of the switch Show favorites in suggestions.',
});
const SHOW_BUTTON_DESCRIPTOR = msg({
	message: 'Show Favorites button',
	comment: 'Switch that shows the Favorites button next to the message box.',
});
const SHOW_BUTTON_TEXT_DESCRIPTOR = msg({
	message: 'Shows a star button next to the message box. Select it to open Favorites.',
	comment: 'Description of the switch Show Favorites button.',
});

const StatusStrip = observer(() => {
	const {i18n} = useLingui();
	const {status} = FavoritesCopies;
	if (!FavoritesCopies.showsStatus) return null;
	const text = copiesStatusText(i18n, status, true);
	if (status.state === 'error') {
		return (
			<WarningAlert
				title={text.title}
				actions={
					status.error === 'disk_full' ? (
						<Button
							variant="secondary"
							small
							onClick={() => void FavoritesCopies.retry()}
							data-flx="favorites.settings.status-strip.retry"
						>
							{i18n._(TRY_AGAIN_DESCRIPTOR)}
						</Button>
					) : (
						<Button
							variant="secondary"
							small
							onClick={() => void FavoritesCopies.chooseFolder()}
							data-flx="favorites.settings.status-strip.choose"
						>
							{i18n._(CHOOSE_FOLDER_DESCRIPTOR)}
						</Button>
					)
				}
				data-flx="favorites.settings.status-strip"
			>
				{text.detail}
			</WarningAlert>
		);
	}
	const Icon = copiesStatusIcon(status.state);
	const busy = status.state === 'copying';
	return (
		<div className={styles.statusLine} data-flx="favorites.settings.status-strip">
			<Icon
				weight={busy ? 'bold' : 'fill'}
				className={clsx(styles.statusIcon, text.tone === 'ok' && styles.statusIconOk, busy && styles.busyIcon)}
				data-flx="favorites.settings.status-strip.icon"
			/>
			<span className={styles.statusText} data-flx="favorites.settings.status-strip.text">
				<span className={styles.statusTitle} data-flx="favorites.settings.status-strip.title">
					{text.title}
				</span>
				<span className={styles.statusDetail} data-flx="favorites.settings.status-strip.detail">
					{text.detail}
				</span>
			</span>
			<Button
				variant="secondary"
				small
				onClick={FavoritesCopies.openFolder}
				data-flx="favorites.settings.status-strip.open"
			>
				{i18n._(OPEN_FOLDER_DESCRIPTOR)}
			</Button>
		</div>
	);
});

type HelpAnchor = 'copies' | 'file-missing' | 'export';

function favoritesHelpUrl(anchor?: HelpAnchor): string | null {
	const url = HelpCenterUtils.getURL(HelpCenterArticleSlug.Favorites);
	return url && anchor ? `${url}#${anchor}` : url;
}

const LearnMoreLink = ({anchor}: {anchor: HelpAnchor}) => {
	const {i18n} = useLingui();
	const url = favoritesHelpUrl(anchor);
	if (!url) return null;
	return (
		<button
			type="button"
			className={styles.helpLink}
			onClick={() => openExternalUrlWithWarning(url)}
			data-flx={`favorites.settings.help.${anchor}`}
		>
			{i18n._(LEARN_MORE_DESCRIPTOR)}
		</button>
	);
};

const RestoreBanner = observer(() => {
	const {i18n} = useLingui();
	const missing = FavoritesCopies.missingWithCopy;
	const restoring = FavoritesCopies.restoring;
	if (!FavoritesCopies.hasRestoreWork) return null;
	return (
		<WarningAlert
			title={i18n._(RESTORE_BANNER_TITLE_DESCRIPTOR)}
			actions={
				<Button
					variant="secondary"
					small
					disabled={restoring !== null}
					onClick={() =>
						void FavoritesCopies.restoreAll(i18n).then((restored) => {
							if (restored > 0) {
								ToastCommands.success(i18n._(RESTORED_FILES_DESCRIPTOR, {count: restored}));
							}
						})
					}
					data-flx="favorites.settings.restore-banner.button"
				>
					{restoring
						? i18n._(RESTORING_DESCRIPTOR, {done: restoring.done, total: restoring.total})
						: i18n._(RESTORE_ALL_DESCRIPTOR)}
				</Button>
			}
			data-flx="favorites.settings.restore-banner"
		>
			{i18n._(RESTORE_BANNER_DESCRIPTOR, {count: missing.length})}{' '}
			<LearnMoreLink anchor="file-missing" data-flx="favorites.favorites-settings.restore-banner.learn-more-link" />
		</WarningAlert>
	);
});

const CopiesSection = observer(() => {
	const {i18n} = useLingui();
	const {config, status} = FavoritesCopies;
	const folder = status.folder ?? config.folder ?? FavoritesCopies.defaultFolder;
	const folderSplit = folder ? Math.max(folder.lastIndexOf('/'), folder.lastIndexOf('\\')) + 1 : 0;
	const folderHead = folder?.slice(0, folderSplit) ?? '';
	const folderTail = folder?.slice(folderSplit) ?? '';
	const text = copiesStatusText(i18n, status);
	const facts = [
		['status', STATUS_DESCRIPTOR, text.tone === 'ok' ? i18n._(UP_TO_DATE_DESCRIPTOR) : text.title],
		['files', FILES_DESCRIPTOR, status.files.toLocaleString(getFormattingLocale())],
		['size', ON_DISK_DESCRIPTOR, favoriteFileSize(status.bytes)],
		['synced', LAST_COPIED_DESCRIPTOR, relativeTime(status.lastSyncedAt) ?? i18n._(NEVER_DESCRIPTOR)],
	] as const;
	return (
		<div data-flx="favorites.settings.copies-anchor">
			<SettingsSection
				id="favorites-copies"
				tabType="favorites"
				title={i18n._(COPIES_ON_THIS_COMPUTER_DESCRIPTOR)}
				data-flx="favorites.settings.copies"
			>
				<div className={styles.sectionBody} data-flx="favorites.settings.copies.body">
					<Switch
						label={i18n._(KEEP_COPIES_DESCRIPTOR)}
						description={i18n._(config.enabled || !config.folder ? KEEP_COPIES_TEXT_DESCRIPTOR : TURNED_OFF_DESCRIPTOR)}
						value={config.enabled}
						onChange={FavoritesCopies.setEnabled}
						data-flx="favorites.settings.copies.switch"
					/>
					{config.enabled && (
						<>
							<div className={styles.folderRow} data-flx="favorites.settings.copies.folder">
								<Tooltip text={folder ?? ''} maxWidth="xl" data-flx="favorites.settings.copies.path-tooltip">
									<span className={styles.folderPath} data-flx="favorites.settings.copies.path">
										<span className={styles.folderHead} data-flx="favorites.settings.copies.path-head">
											{folderHead}
										</span>
										<span className={styles.folderTail} data-flx="favorites.settings.copies.path-tail">
											{folderTail}
										</span>
									</span>
								</Tooltip>
								<div className={styles.buttons} data-flx="favorites.settings.copies.folder-buttons">
									<Button
										variant="secondary"
										small
										onClick={() => void FavoritesCopies.chooseFolder()}
										data-flx="favorites.settings.copies.choose"
									>
										{i18n._(CHOOSE_FOLDER_DESCRIPTOR)}
									</Button>
									<Button
										variant="secondary"
										small
										onClick={FavoritesCopies.openFolder}
										data-flx="favorites.settings.copies.open"
									>
										{i18n._(OPEN_FOLDER_DESCRIPTOR)}
									</Button>
									{status.state !== 'error' && (
										<Button
											variant="secondary"
											small
											onClick={() => FavoritesCopies.setPaused(!config.paused)}
											data-flx="favorites.settings.copies.pause"
										>
											{i18n._(config.paused ? RESUME_DESCRIPTOR : PAUSE_DESCRIPTOR)}
										</Button>
									)}
								</div>
							</div>
							<dl className={styles.facts} data-flx="favorites.settings.copies.facts">
								{facts.map(([key, label, value]) => (
									<div key={key} className={styles.fact} data-flx={`favorites.settings.copies.fact.${key}`}>
										<dt data-flx={`favorites.settings.copies.fact.${key}.label`}>{i18n._(label)}</dt>
										<dd data-flx={`favorites.settings.copies.fact.${key}.value`}>{value}</dd>
									</div>
								))}
							</dl>
							<p className={styles.note} data-flx="favorites.settings.copies.note">
								{i18n._(REMOVED_NOTE_DESCRIPTOR)}{' '}
								<LearnMoreLink anchor="copies" data-flx="favorites.favorites-settings.copies-section.learn-more-link" />
							</p>
						</>
					)}
				</div>
			</SettingsSection>
		</div>
	);
});

const TransferSection = observer(() => {
	const {i18n} = useLingui();
	const busy = FavoritesTransfer.busy;
	const progressId = useId();
	const needsUpdate = isDesktop();
	const showDesktopNote =
		!FavoritesCopies.available && !MobileLayout.enabled && (needsUpdate || !RuntimeConfig.isSelfHosted());
	return (
		<SettingsSection
			id="favorites-transfer"
			tabType="favorites"
			title={i18n._(FAVORITES_TRANSFER_DESCRIPTOR)}
			description={i18n._(EXPORT_AND_IMPORT_TEXT_DESCRIPTOR)}
			data-flx="favorites.settings.transfer"
		>
			<div className={styles.sectionBody} data-flx="favorites.settings.transfer.body">
				<div className={styles.buttons} data-flx="favorites.settings.transfer.buttons">
					<Button
						variant="secondary"
						small
						disabled={busy || FavoriteItems.total === 0}
						onClick={() => void exportFavorites(i18n)}
						data-flx="favorites.settings.transfer.export"
					>
						{i18n._(EXPORT_FAVORITES_DESCRIPTOR)}
					</Button>
					<Button
						variant="secondary"
						small
						disabled={busy}
						onClick={() => pickAndImportFavorites(i18n)}
						data-flx="favorites.settings.transfer.import"
					>
						{i18n._(IMPORT_FAVORITES_DESCRIPTOR)}
					</Button>
				</div>
				{favoritesHelpUrl('export') && (
					<p className={styles.note} data-flx="favorites.settings.transfer.help">
						<LearnMoreLink anchor="export" data-flx="favorites.favorites-settings.transfer-section.learn-more-link" />
					</p>
				)}
				{busy && FavoritesTransfer.kind && (
					<div className={styles.progressRow} data-flx="favorites.settings.transfer.progress-row">
						<span id={progressId} className={styles.progressText} data-flx="favorites.settings.transfer.progress">
							{FavoritesTransfer.total > 0
								? i18n._(TRANSFER_PROGRESS_DESCRIPTOR, {
										kind: FavoritesTransfer.kind,
										done: FavoritesTransfer.done,
										total: FavoritesTransfer.total,
									})
								: i18n._(TRANSFER_PREPARING_DESCRIPTOR, {kind: FavoritesTransfer.kind})}
						</span>
						<Button
							variant="secondary"
							small
							onClick={FavoritesTransfer.cancel}
							data-flx="favorites.settings.transfer.cancel"
						>
							{i18n._(CANCEL_DESCRIPTOR)}
						</Button>
						<div
							className={styles.progressTrack}
							role="progressbar"
							aria-labelledby={progressId}
							{...(FavoritesTransfer.total > 0 && {
								'aria-valuemin': 0,
								'aria-valuemax': FavoritesTransfer.total,
								'aria-valuenow': FavoritesTransfer.done,
							})}
							data-flx="favorites.settings.transfer.progress-track"
						>
							{FavoritesTransfer.total > 0 ? (
								<div
									className={styles.progressFill}
									style={{transform: `scaleX(${FavoritesTransfer.done / FavoritesTransfer.total})`}}
									data-flx="favorites.settings.transfer.progress-fill"
								/>
							) : (
								<div className={styles.progressSweep} data-flx="favorites.settings.transfer.progress-sweep" />
							)}
						</div>
					</div>
				)}
				{showDesktopNote && (
					<div className={styles.card} data-flx="favorites.settings.transfer.desktop-note">
						<DesktopIcon
							weight="fill"
							className={styles.cardIcon}
							data-flx="favorites.settings.transfer.desktop-icon"
						/>
						<span className={styles.cardText} data-flx="favorites.settings.transfer.desktop-text">
							<span className={styles.cardTitle} data-flx="favorites.settings.transfer.desktop-title">
								{i18n._(COPIES_ON_THIS_COMPUTER_DESCRIPTOR)}
							</span>
							<span className={styles.cardDetail} data-flx="favorites.settings.transfer.desktop-detail">
								{i18n._(needsUpdate ? COPIES_NEED_UPDATE_DESCRIPTOR : COPIES_DESKTOP_ONLY_DESCRIPTOR)}
							</span>
						</span>
						{needsUpdate ? (
							<Button
								variant="secondary"
								small
								submitting={Updater.isChecking}
								onClick={() => void Updater.checkForUpdates(true, true)}
								data-flx="favorites.settings.transfer.update-button"
							>
								{i18n._(CHECK_FOR_UPDATES_DESCRIPTOR)}
							</Button>
						) : (
							<Button
								variant="secondary"
								small
								onClick={() => openExternalUrlWithWarning(DESKTOP_DOWNLOAD_URL)}
								data-flx="favorites.settings.transfer.desktop-button"
							>
								{i18n._(GET_DESKTOP_APP_DESCRIPTOR)}
							</Button>
						)}
					</div>
				)}
			</div>
		</SettingsSection>
	);
});

const DisplaySection = observer(() => {
	const {i18n} = useLingui();
	return (
		<SettingsSection
			id="favorites-picker"
			tabType="favorites"
			title={i18n._(FAVORITES_DISPLAY_DESCRIPTOR)}
			data-flx="favorites.settings.picker"
		>
			<div className={styles.sectionBody} data-flx="favorites.settings.picker.body">
				<Switch
					label={i18n._(SHOW_IN_SUGGESTIONS_DESCRIPTOR)}
					description={i18n._(SHOW_IN_SUGGESTIONS_TEXT_DESCRIPTOR)}
					value={Accessibility.showMemesInExpressionAutocomplete}
					onChange={(value) => AccessibilityCommands.update({showMemesInExpressionAutocomplete: value})}
					data-flx="favorites.settings.picker.suggestions"
				/>
				<Switch
					label={i18n._(SHOW_BUTTON_DESCRIPTOR)}
					description={i18n._(SHOW_BUTTON_TEXT_DESCRIPTOR)}
					value={Accessibility.showMemesButton}
					onChange={(value) => AccessibilityCommands.update({showMemesButton: value})}
					data-flx="favorites.settings.picker.button"
				/>
				{hasFavoritesShortcut() && !MobileLayout.enabled && (
					<div className={styles.footer} data-flx="favorites.settings.footer">
						<span data-flx="favorites.settings.footer.label">{i18n._(OPEN_FAVORITES_DESCRIPTOR)}</span>
						<span className={styles.footerKeys} data-flx="favorites.settings.footer.keys">
							<KeybindHint action="chat_toggle_saved_media" data-flx="favorites.settings.footer.keybind" />
						</span>
					</div>
				)}
			</div>
		</SettingsSection>
	);
});

const TopNotices = observer(() => {
	if (!FavoritesCopies.showsStatus && !FavoritesCopies.hasRestoreWork) return null;
	return (
		<div className={styles.stack} data-flx="favorites.settings.top-notices">
			<StatusStrip data-flx="favorites.settings.status-strip-wrap" />
			<RestoreBanner data-flx="favorites.settings.restore-banner-wrap" />
		</div>
	);
});

const FavoritesSettingsSections = observer(() => {
	const desktop = FavoritesCopies.available;
	const {i18n} = useLingui();
	const helpUrl = favoritesHelpUrl();
	return (
		<>
			{desktop && <TopNotices data-flx="favorites.settings.top" />}
			<DisplaySection data-flx="favorites.settings.picker-wrap" />
			{desktop && <CopiesSection data-flx="favorites.settings.copies-wrap" />}
			<TransferSection data-flx="favorites.settings.transfer-wrap" />
			{helpUrl && (
				<div className={styles.footer} data-flx="favorites.settings.footer.help-row">
					<button
						type="button"
						className={styles.helpLink}
						onClick={() => openExternalUrlWithWarning(helpUrl)}
						data-flx="favorites.settings.footer.help"
					>
						<QuestionIcon weight="fill" size={remFromPx(16)} data-flx="favorites.settings.footer.help-icon" />
						{i18n._(HOW_FAVORITES_WORKS_DESCRIPTOR)}
					</button>
				</div>
			)}
			<FavoritesLibrary data-flx="favorites.settings.library-wrap" />
		</>
	);
});

const FavoritesSettingsTab: React.FC = observer(() => (
	<SettingsTabContainer data-flx="favorites.settings.container">
		<SettingsTabContent data-flx="favorites.settings.content">
			<FavoritesSettingsSections data-flx="favorites.settings.sections" />
		</SettingsTabContent>
	</SettingsTabContainer>
));

export default FavoritesSettingsTab;

export const FavoritesSettingsInlineContent = observer(() => (
	<div className={inlineStyles.container} data-flx="favorites.settings.inline">
		<FavoritesSettingsSections data-flx="favorites.settings.inline.sections" />
	</div>
));
