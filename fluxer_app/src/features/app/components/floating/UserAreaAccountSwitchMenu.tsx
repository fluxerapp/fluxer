// SPDX-License-Identifier: AGPL-3.0-or-later

import AccountEngine from '@app/features/account_engine/state/AccountEngine';
import styles from '@app/features/app/components/floating/UserAreaAccountSwitchMenu.module.css';
import {useAccountHoverAvatarURL} from '@app/features/auth/AccountAvatarUtils';
import {resolveAccountInstanceKey, resolveAccountInstanceLabel} from '@app/features/auth/AccountDisplayUtils';
import {useAccountDisplayIdentityView} from '@app/features/auth/components/accounts/AccountIdentity';
import {SESSION_EXPIRED_DESCRIPTOR} from '@app/features/auth/components/accounts/account_switcher_modal/AccountPickerShared';
import {InstanceBrandMark} from '@app/features/auth/components/InstanceBrandMark';
import {resolveInstanceLabel} from '@app/features/auth/flow/instance_selector/InstanceDirectoryStorage';
import {resolveInstanceBrandIconUrl, resolveInstanceProductName} from '@app/features/auth/InstanceBranding';
import {getAccountKey} from '@app/features/auth/state/AccountStorageKey';
import {desktopTabsLayout, getDesktopTabsBridge} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import TabsOtherAccounts from '@app/features/desktop_tabs/state/TabsOtherAccounts';
import {ACTIVE_ACCOUNT_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import Keybind from '@app/features/input/state/InputKeybind';
import type {Account} from '@app/features/platform/state/AuthSession';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import * as PopoutCommands from '@app/features/ui/commands/PopoutCommands';
import {MentionBadge} from '@app/features/ui/components/MentionBadge';
import {MockAvatar} from '@app/features/ui/components/MockAvatar';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {formatKeyHintText} from '@app/features/ui/keybind_hint/KeybindHint';
import {flxElementClassName} from '@app/lib/react';
import type {DesktopTabsSearchAccount} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {isOfficialInstanceHost} from '@fluxer/instance_bootstrap/src/OfficialInstance';
import {Trans, useLingui} from '@lingui/react/macro';
import {CheckIcon, GearIcon, PlusIcon, SidebarSimpleIcon} from '@phosphor-icons/react';
import clsx from 'clsx';
import {reaction} from 'mobx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useMemo} from 'react';

const UNKNOWN_INSTANCE_GROUP_KEY = 'unknown';

interface AccountInstanceGroup {
	readonly groupKey: string;
	readonly instanceLabel: string | null;
	readonly isOfficial: boolean;
	readonly iconUrl: string | null;
	readonly accounts: Array<Account>;
}

interface AccountInstanceGroups {
	readonly groups: Array<AccountInstanceGroup>;
	readonly hasMultipleInstances: boolean;
}

function createAccountInstanceGroups(accounts: ReadonlyArray<Account>): Array<AccountInstanceGroup> {
	const groups: Array<AccountInstanceGroup> = [];
	const groupsByKey = new Map<string, AccountInstanceGroup>();
	let unknownGroup: AccountInstanceGroup | null = null;
	for (const account of accounts) {
		const instanceKey = resolveAccountInstanceKey(account);
		if (instanceKey == null) {
			if (unknownGroup == null) {
				unknownGroup = {
					groupKey: UNKNOWN_INSTANCE_GROUP_KEY,
					instanceLabel: null,
					isOfficial: false,
					iconUrl: null,
					accounts: [],
				};
			}
			unknownGroup.accounts.push(account);
			continue;
		}
		const groupKey = `instance:${instanceKey}`;
		let group = groupsByKey.get(groupKey);
		if (group == null) {
			const domain = resolveAccountInstanceLabel(account);
			const isOfficial = isOfficialInstanceHost(instanceKey);
			const productName = isOfficial ? null : resolveInstanceProductName(account.instance);
			group = {
				groupKey,
				instanceLabel: domain == null ? null : resolveInstanceLabel(productName, domain),
				isOfficial,
				iconUrl: isOfficial ? null : resolveInstanceBrandIconUrl(account.instance),
				accounts: [],
			};
			groupsByKey.set(groupKey, group);
			groups.push(group);
		}
		group.accounts.push(account);
	}
	if (unknownGroup != null) {
		groups.push(unknownGroup);
	}
	return groups;
}

function useAccountInstanceGroups(accounts: ReadonlyArray<Account>): AccountInstanceGroups {
	const groups = useMemo(() => createAccountInstanceGroups(accounts), [accounts]);
	return {groups, hasMultipleInstances: groups.length > 1};
}

interface SwitchAccountMenuItemProps {
	readonly account: Account;
	readonly currentAccountKey: string | null;
	readonly onSelect: (account: Account) => void;
	readonly onClose: () => void;
}

const SwitchAccountMenuItem = observer(
	({account, currentAccountKey, onSelect, onClose}: SwitchAccountMenuItemProps): React.ReactElement => {
		const {i18n} = useLingui();
		const accountKey = getAccountKey(account);
		const isCurrent = accountKey === currentAccountKey;
		const isExpired = account.isValid === false;
		const [avatarHoverRef, avatarUrl] = useAccountHoverAvatarURL(account);
		const identityView = useAccountDisplayIdentityView(account);
		const mentionCount = AccountEngine.getMentionCount(accountKey);
		let metaLabel: string | null = null;
		if (isExpired) {
			metaLabel = i18n._(SESSION_EXPIRED_DESCRIPTOR);
		} else if (isCurrent) {
			metaLabel = i18n._(ACTIVE_ACCOUNT_DESCRIPTOR);
		}
		return (
			<FocusRing offset={-2} data-flx="app.floating.user-area-account-switch-menu.focus-ring">
				<button
					ref={avatarHoverRef}
					type="button"
					className={styles.accountMenuItem}
					onClick={() => {
						if (!isCurrent) {
							onSelect(account);
						}
						onClose();
						PopoutCommands.close();
					}}
					data-flx="app.floating.user-area-account-switch-menu.account-menu-item.select.button"
				>
					<flx-app-account-switch-item-avatar
						className={flxElementClassName(styles.accountMenuAvatar)}
						data-flx="app.floating.user-area-account-switch-menu.account-menu-avatar"
					>
						<MockAvatar
							size={24}
							avatarUrl={avatarUrl}
							userTag={identityView.tagLabel}
							data-flx="app.floating.user-area-account-switch-menu.mock-avatar"
						/>
					</flx-app-account-switch-item-avatar>
					<flx-app-account-switch-item-info
						className={flxElementClassName(styles.accountMenuInfo)}
						data-flx="app.floating.user-area-account-switch-menu.account-menu-info"
					>
						<span
							className={styles.accountMenuTag}
							data-flx="app.floating.user-area-account-switch-menu.account-menu-tag"
						>
							<span
								className={styles.accountMenuNameText}
								dir="auto"
								data-flx="app.floating.user-area-account-switch-menu.account-menu-name-text"
							>
								{identityView.displayLabel}
							</span>
							<MentionBadge
								mentionCount={mentionCount}
								size="small"
								data-flx="app.floating.user-area-account-switch-menu.mention-badge"
							/>
						</span>
						{metaLabel == null ? null : (
							<span
								className={clsx(styles.accountMenuMeta, isExpired && styles.accountMenuMetaExpired)}
								data-flx="app.floating.user-area-account-switch-menu.account-menu-meta"
							>
								{metaLabel}
							</span>
						)}
					</flx-app-account-switch-item-info>
					{isCurrent ? (
						<flx-app-account-switch-item-check
							className={flxElementClassName(styles.accountMenuCheck)}
							data-flx="app.floating.user-area-account-switch-menu.account-menu-check"
						>
							<CheckIcon
								size={remFromPx(10)}
								weight="bold"
								data-flx="app.floating.user-area-account-switch-menu.check-icon"
							/>
						</flx-app-account-switch-item-check>
					) : null}
				</button>
			</FocusRing>
		);
	},
);

interface UserAreaAccountSwitchMenuProps {
	readonly accounts: Array<Account>;
	readonly currentAccountKey: string | null;
	readonly onSelect: (account: Account) => void;
	readonly onManage: () => void;
	readonly onClose: () => void;
	readonly 'data-flx'?: string;
}

export const UserAreaAccountSwitchMenu = observer(
	({accounts, currentAccountKey, onSelect, onManage, onClose}: UserAreaAccountSwitchMenuProps) => {
		const {groups, hasMultipleInstances} = useAccountInstanceGroups(accounts);
		const renderAccount = (account: Account): React.ReactNode => (
			<SwitchAccountMenuItem
				key={getAccountKey(account)}
				account={account}
				currentAccountKey={currentAccountKey}
				onSelect={onSelect}
				onClose={onClose}
				data-flx="app.floating.user-area-account-switch-menu.switch-account-menu-item"
			/>
		);
		const renderInstanceGroup = (group: AccountInstanceGroup): React.ReactNode => (
			<flx-app-account-switch-menu-instance
				key={group.groupKey}
				className={flxElementClassName(styles.instanceGroup)}
				data-flx="app.floating.user-area-account-switch-menu.instance-group"
			>
				{group.instanceLabel == null ? null : (
					<flx-app-account-switch-menu-instance-title
						className={flxElementClassName(styles.instanceHeading)}
						data-flx="app.floating.user-area-account-switch-menu.instance-heading"
					>
						<span
							className={styles.instanceHeadingMark}
							data-flx="app.floating.user-area-account-switch-menu.instance-heading-mark"
						>
							<InstanceBrandMark
								isOfficial={group.isOfficial}
								iconUrl={group.iconUrl}
								size={12}
								data-flx="app.floating.user-area-account-switch-menu.instance-brand-mark"
							/>
						</span>
						<span
							className={styles.instanceHeadingLabel}
							data-flx="app.floating.user-area-account-switch-menu.instance-heading-label"
						>
							{group.instanceLabel}
						</span>
					</flx-app-account-switch-menu-instance-title>
				)}
				<flx-app-account-switch-menu-accounts
					className={flxElementClassName(styles.instanceAccounts)}
					data-flx="app.floating.user-area-account-switch-menu.instance-accounts"
				>
					{group.accounts.map(renderAccount)}
				</flx-app-account-switch-menu-accounts>
			</flx-app-account-switch-menu-instance>
		);
		const renderAccounts = (): React.ReactNode => {
			if (!hasMultipleInstances) {
				return accounts.map(renderAccount);
			}
			return groups.map(renderInstanceGroup);
		};
		return (
			<flx-app-account-switch-menu
				className={flxElementClassName(styles.switchMenu)}
				data-flx="app.floating.user-area-account-switch-menu.switch-menu"
			>
				<flx-app-account-switch-menu-list
					className={flxElementClassName(styles.switchMenuList)}
					data-flx="app.floating.user-area-account-switch-menu.switch-menu-list"
				>
					{renderAccounts()}
				</flx-app-account-switch-menu-list>
				<flx-app-account-switch-menu-footer
					className={flxElementClassName(styles.switchMenuFooter)}
					data-flx="app.floating.user-area-account-switch-menu.switch-menu-footer"
				>
					<FocusRing offset={-2} data-flx="app.floating.user-area-account-switch-menu.focus-ring--2">
						<button
							type="button"
							className={styles.manageAccountsButton}
							onClick={() => {
								onClose();
								onManage();
							}}
							data-flx="app.floating.user-area-account-switch-menu.manage-accounts-button.manage"
						>
							<GearIcon
								size={remFromPx(16)}
								weight="bold"
								data-flx="app.floating.user-area-account-switch-menu.gear-icon"
							/>
							<Trans>Manage accounts</Trans>
						</button>
					</FocusRing>
				</flx-app-account-switch-menu-footer>
			</flx-app-account-switch-menu>
		);
	},
);

interface TabsAccountMenuItemProps {
	readonly account: DesktopTabsSearchAccount;
	readonly showHost: boolean;
	readonly onClose: () => void;
}

const TabsAccountMenuItem = ({account, showHost, onClose}: TabsAccountMenuItemProps): React.ReactElement => (
	<FocusRing offset={-2} data-flx="app.floating.user-area-account-switch-menu.tabs-account.focus-ring">
		<button
			type="button"
			className={styles.accountMenuItem}
			onClick={() => {
				onClose();
				PopoutCommands.close();
				TabsOtherAccounts.open(account.railId, null);
			}}
			data-flx="app.floating.user-area-account-switch-menu.tabs-account.account-menu-item.select.button"
		>
			<flx-app-account-switch-item-avatar
				className={flxElementClassName(styles.accountMenuAvatar)}
				data-flx="app.floating.user-area-account-switch-menu.tabs-account.account-menu-avatar"
			>
				<MockAvatar
					size={24}
					avatarUrl={account.avatarDataUrl ?? undefined}
					userTag={account.username}
					data-flx="app.floating.user-area-account-switch-menu.tabs-account.mock-avatar"
				/>
			</flx-app-account-switch-item-avatar>
			<flx-app-account-switch-item-info
				className={flxElementClassName(styles.accountMenuInfo)}
				data-flx="app.floating.user-area-account-switch-menu.tabs-account.account-menu-info"
			>
				<span
					className={styles.accountMenuTag}
					data-flx="app.floating.user-area-account-switch-menu.tabs-account.account-menu-tag"
				>
					<span
						className={styles.accountMenuNameText}
						dir="auto"
						data-flx="app.floating.user-area-account-switch-menu.tabs-account.account-menu-name-text"
					>
						{account.displayName}
					</span>
					<MentionBadge
						mentionCount={account.mentions}
						size="small"
						data-flx="app.floating.user-area-account-switch-menu.tabs-account.mention-badge"
					/>
				</span>
				{showHost ? (
					<span
						className={styles.accountMenuHost}
						dir="auto"
						data-flx="app.floating.user-area-account-switch-menu.tabs-account.account-menu-host"
					>
						{account.host}
					</span>
				) : null}
			</flx-app-account-switch-item-info>
		</button>
	</FocusRing>
);

interface UserAreaTabsAccountMenuProps {
	readonly currentAccount: Account | null;
	readonly onClose: () => void;
	readonly 'data-flx'?: string;
}

export const UserAreaTabsAccountMenu = observer(({currentAccount, onClose}: UserAreaTabsAccountMenuProps) => {
	const {i18n} = useLingui();
	useEffect(
		() => reaction(() => TabsOtherAccounts.revision, TabsOtherAccounts.refreshAccounts, {fireImmediately: true}),
		[],
	);
	const showHost = TabsOtherAccounts.spanSeveralHosts;
	const accountBarShortcut = formatKeyHintText(i18n, Keybind.getByAction('tabs_toggle_account_bar').combo);
	const runAndClose = (action: () => void) => {
		onClose();
		PopoutCommands.close();
		action();
	};
	return (
		<flx-app-account-switch-menu
			className={flxElementClassName(styles.switchMenu)}
			data-flx="app.floating.user-area-account-switch-menu.tabs.switch-menu"
		>
			<flx-app-account-switch-menu-list
				className={flxElementClassName(styles.switchMenuList)}
				data-flx="app.floating.user-area-account-switch-menu.tabs.switch-menu-list"
			>
				{currentAccount == null ? null : (
					<SwitchAccountMenuItem
						account={currentAccount}
						currentAccountKey={getAccountKey(currentAccount)}
						onSelect={() => {}}
						onClose={onClose}
						data-flx="app.floating.user-area-account-switch-menu.tabs.current-account"
					/>
				)}
				{TabsOtherAccounts.accounts.map((account) => (
					<TabsAccountMenuItem
						key={account.railId}
						account={account}
						showHost={showHost}
						onClose={onClose}
						data-flx="app.floating.user-area-account-switch-menu.tabs.tabs-account-menu-item"
					/>
				))}
			</flx-app-account-switch-menu-list>
			<flx-app-account-switch-menu-footer
				className={flxElementClassName(styles.switchMenuFooter)}
				data-flx="app.floating.user-area-account-switch-menu.tabs.switch-menu-footer"
			>
				<FocusRing offset={-2} data-flx="app.floating.user-area-account-switch-menu.tabs.add-account.focus-ring">
					<button
						type="button"
						className={styles.manageAccountsButton}
						onClick={() => runAndClose(() => getDesktopTabsBridge()?.addAccount())}
						data-flx="app.floating.user-area-account-switch-menu.tabs.add-account.button"
					>
						<PlusIcon
							size={remFromPx(16)}
							weight="bold"
							data-flx="app.floating.user-area-account-switch-menu.tabs.plus-icon"
						/>
						<Trans>Add an account</Trans>
					</button>
				</FocusRing>
				{desktopTabsLayout.hasAccountsMenu ? (
					<FocusRing
						offset={-2}
						data-flx="app.floating.user-area-account-switch-menu.tabs.toggle-account-bar.focus-ring"
					>
						<button
							type="button"
							className={styles.manageAccountsButton}
							onClick={() => runAndClose(() => getDesktopTabsBridge()?.toggleRail())}
							data-flx="app.floating.user-area-account-switch-menu.tabs.toggle-account-bar.button"
						>
							<SidebarSimpleIcon
								size={remFromPx(16)}
								weight="bold"
								data-flx="app.floating.user-area-account-switch-menu.tabs.sidebar-simple-icon"
							/>
							{desktopTabsLayout.railHidden ? <Trans>Show account bar</Trans> : <Trans>Hide account bar</Trans>}
							{accountBarShortcut === '' ? null : (
								<span
									className={styles.footerShortcut}
									data-flx="app.floating.user-area-account-switch-menu.tabs.footer-shortcut"
								>
									{accountBarShortcut}
								</span>
							)}
						</button>
					</FocusRing>
				) : null}
			</flx-app-account-switch-menu-footer>
		</flx-app-account-switch-menu>
	);
});
