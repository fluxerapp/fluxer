import type {Channel} from '@app/features/channel/models/Channel';
import Guilds from '@app/features/guild/state/Guilds';
import {isKeyboardActivationKey} from '@app/features/input/utils/KeyboardUtils';
import GuildMembers from '@app/features/member/state/GuildMembers';
import {handleDeepLinkUrl} from '@app/features/navigation/utils/DeepLinkUtils';
import {SubMenu as MenuItemSubmenu} from '@app/features/ui/action_menu/ContextMenu';
import {MoreIcon} from '@app/features/ui/action_menu/ContextMenuIcons';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuGroups} from '@app/features/ui/action_menu/MenuGroups';
import {MenuItemRadio} from '@app/features/ui/action_menu/MenuItemRadio';
import {Button} from '@app/features/ui/button/Button';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import {Avatar} from '@app/features/ui/components/Avatar';
import {Input} from '@app/features/ui/components/form/FormInput';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import FocusRingManager from '@app/features/ui/focus_ring/FocusRingManager';
import FocusRingScope from '@app/features/ui/focus_ring/FocusRingScope';
import {MenuBottomSheet} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {
	LATCH_MANUAL_DESCRIPTOR,
	LATCH_OFF_DESCRIPTOR,
	LATCH_TRIGGER_SWITCHING_DESCRIPTOR,
} from '@app/features/user/components/modals/tabs/advanced_settings_tab/AdvancedChatControls';
import Personas from '@app/features/user/state/Personas';
import Users from '@app/features/user/state/Users';
import {MORE_ACTIONS_DESCRIPTOR} from '@app/features/user/utils/UserMessageDescriptors';
import {PersonaSettings_LatchMode} from '@fluxer/schema/src/gen/fluxer/user/preferences/v1/preferences_pb.js';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react';
import {Trans} from '@lingui/react/macro';
import {CrownIcon, PencilIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {runInAction} from 'mobx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useEffect, useMemo, useRef, useState} from 'react';
import {fetchUserPersonas} from '../../commands/Personas';
import {Persona} from '../../models/Persona';
import PersonaPickerMobile from '../../state/PersonaPickerMobile';
import * as styles from './PersonaPickerPopout.module.css';

const MAIN_ACCOUNT_DESCRIPTOR = msg({
	message: 'This is your account.',
	comment: 'Tooltip on the crown icon on the persona entry that represents your main account.',
});
export const PERSONA_FILTER_PLACEHOLDER_DESCRIPTOR = msg({
	message: 'Names, pronouns, or triggers',
	comment: 'Placeholder text to hint at what can be used to filter personas in the list.',
});
const PERSONA_OVERRIDE_SELECTION_DESCRIPTOR = msg({
	message: 'Select persona for...',
	comment:
		'Menu item to select the context for active personas (i.e. guild/community, channel, or everywhere) in the persona picker.',
});
const TRIGGER_BEHAVIOR_DESCRIPTOR = msg({
	message: 'Trigger behavior',
	comment: 'Menu item for persona trigger behaviors in the persona picker.',
});

const OVERRIDE_THIS_GUILD_DESCRIPTOR = msg({
	message: 'This community only',
	comment: 'Menu item for which context to activate a persona for.',
});
const OVERRIDE_THIS_CHANNEL_DESCRIPTOR = msg({
	message: 'This channel only',
	comment: 'Menu item for which context to activate a persona for.',
});
const OVERRIDE_NONE_DESCRIPTOR = msg({
	message: 'Everywhere',
	comment: 'Menu item for which context to activate a persona for.',
});

export interface PersonaPickerPopoutProps {
	channel: Channel;
	selectedId?: string;
	allowContextSelection?: boolean;
	onSelect: (persona_id: string | null, context: PersonaContextSelection) => void;
	isMobile?: boolean;
}

interface PersonaPickerItemProps {
	persona: Persona;
	index: number;
	selected?: boolean;
	highlightedResult?: boolean;
	onSelect: () => void;
}

export enum PersonaContextSelection {
	GLOBAL,
	GUILD,
	CHANNEL,
	THREAD,
}

interface PersonaPickerMobileMoreMenuSheetProps {
	isOpen: boolean;
	onClose: () => void;
	selectedContext: PersonaContextSelection;
	setSelectedContext: (v: PersonaContextSelection) => void;
	channel: Channel;
}

const PersonaPickerMobileMoreMenuSheet = observer<PersonaPickerMobileMoreMenuSheetProps>(
	({isOpen, onClose, selectedContext, setSelectedContext, channel}) => {
		const i18n = useLingui();
		return (
			<MenuBottomSheet
				isOpen={isOpen}
				onClose={onClose}
				groups={[
					{
						items: [
							{
								id: 'PERSONA_OVERRIDE_SELECTION',
								label: i18n._(PERSONA_OVERRIDE_SELECTION_DESCRIPTOR),
								items: [
									{
										label: i18n._(OVERRIDE_THIS_GUILD_DESCRIPTOR),
										selected: selectedContext === PersonaContextSelection.GUILD,
										onSelect: () => setSelectedContext(PersonaContextSelection.GUILD),
									},
									{
										label: i18n._(OVERRIDE_THIS_CHANNEL_DESCRIPTOR),
										selected: selectedContext === PersonaContextSelection.CHANNEL,
										onSelect: () => setSelectedContext(PersonaContextSelection.CHANNEL),
									},
									{
										label: i18n._(OVERRIDE_NONE_DESCRIPTOR),
										selected: selectedContext === PersonaContextSelection.GLOBAL,
										onSelect: () => {
											if (channel.guildId) Personas.clearSpecificActivePersona(channel.guildId);
											Personas.clearSpecificActivePersona(channel.id);
											setSelectedContext(PersonaContextSelection.GLOBAL);
										},
									},
								],
							},
							{
								id: 'TRIGGER_BEHAVIOR',
								label: i18n._(TRIGGER_BEHAVIOR_DESCRIPTOR),
								items: [
									{
										label: i18n._(LATCH_OFF_DESCRIPTOR),
										selected: Personas.latchMode === PersonaSettings_LatchMode.OFF,
										onSelect: () => (Personas.latchMode = PersonaSettings_LatchMode.OFF),
									},
									{
										label: i18n._(LATCH_MANUAL_DESCRIPTOR),
										selected: Personas.latchMode === PersonaSettings_LatchMode.MANUAL,
										onSelect: () => (Personas.latchMode = PersonaSettings_LatchMode.MANUAL),
									},
									{
										label: i18n._(LATCH_TRIGGER_SWITCHING_DESCRIPTOR),
										selected: Personas.latchMode === PersonaSettings_LatchMode.TRIGGER_SWITCHING,
										onSelect: () => (Personas.latchMode = PersonaSettings_LatchMode.TRIGGER_SWITCHING),
									},
								],
							},
						],
					},
				]}
				data-flx="personas.persona-picker-popout.persona-picker-mobile-more-menu-sheet.menu-bottom-sheet"
			/>
		);
	},
);

export const PersonaPickerPopout = observer<PersonaPickerPopoutProps>(({channel, onSelect, ...props}) => {
	const i18n = useLingui();
	const guild = useMemo(() => (channel.guildId ? Guilds.getGuild(channel.guildId) : null), [channel.guildId]);
	//const partner = useMemo(() => channel.isDM() ? channel.getRecipientId() || null : null, [channel.id]);
	const user = useMemo(() => Users.getCurrentUser(), []);
	const member = useMemo(() => guild && user && GuildMembers.getMember(guild.id, user.id), [guild, user]);
	if (!user) return;
	const filterInputRef = useRef<HTMLInputElement>(null);
	const rootPersona = useMemo(
		() =>
			new Persona({
				id: '',
				internal_name: user.username,
				avatar: member?.avatar || user.avatar,
				display_name: member?.nick || user.displayName,
				tags: ['main', 'primary', 'account'],
				triggers: [{prefix: '\\', suffix: null}],
				pronouns: user.pronouns || null,
				bio: null,
				avatar_color: null,
				banner_color: null,
			}),
		[user],
	);
	const [keyboardFocusedPersonaIndex, setKeyboardFocusedPersonaIndex] = useState(0);
	const [globalPersonas, setGlobalPersonas] = useState(() => Personas.getOwnPersonas());
	const [filter, setFilter] = useState('');
	const filteredPersonas = useMemo(() => {
		const sources = new Map([rootPersona, ...globalPersonas].map((v) => [v.id, v]));
		if (filter === '') return [...sources.values()];
		const sourceValues = [...sources.values()];
		const termedSources = new Map(
			sourceValues.map((v) => [
				v.id,
				[
					v.internal_name,
					v.display_name,
					v.pronouns,
					...v.triggers.map((t) => `${t.prefix || ''} ${t.suffix || ''}`),
					...v.tags,
				]
					.join(' ')
					.toLowerCase(),
			]),
		);
		const results: Array<Persona> = [];
		for (const [id, value] of termedSources.entries()) {
			if (value.includes(filter.toLowerCase())) {
				results.push(sources.get(id)!);
			}
		}
		return results;
	}, [filter, globalPersonas]);
	useEffect(() => {
		// Unset whenever focus changes
		setKeyboardFocusedPersonaIndex(0);
	}, [filter]);

	const originalContext = useMemo(
		() => () => {
			if (Personas.hasSpecificActivePersona(channel.id) && channel.isThread()) return PersonaContextSelection.THREAD;
			if (channel.parentId && Personas.hasSpecificActivePersona(channel.parentId) && channel.isThread())
				return PersonaContextSelection.CHANNEL;
			if (Personas.hasSpecificActivePersona(channel.id)) return PersonaContextSelection.CHANNEL;
			if (channel.guildId && Personas.hasSpecificActivePersona(channel.guildId)) return PersonaContextSelection.GUILD;
			return PersonaContextSelection.GLOBAL;
		},
		[Personas.contextActivePersonaIds, channel],
	);
	const [selectedContext, setSelectedContext] = useState<PersonaContextSelection>(originalContext);
	const determineSelectedPersona = useCallback(() => {
		if (selectedContext === PersonaContextSelection.CHANNEL)
			return Personas.getSpecificActivePersona(channel.id)?.id || 'UNSELECTED';
		if (channel.guildId && selectedContext === PersonaContextSelection.GUILD)
			return Personas.getSpecificActivePersona(channel.guildId)?.id || 'UNSELECTED';
		return Personas.getActivePersonaFromContext(channel.id, channel.guildId)?.id;
	}, [selectedContext, props.selectedId, Personas.contextActivePersonaIds, Personas.globalActivePersonaId]);
	const selectedPersonaId = props.selectedId ?? determineSelectedPersona() ?? '';

	useEffect(() => {
		fetchUserPersonas().then((personas) => {
			runInAction(() => {
				Personas.cachePersonas(personas);
				setGlobalPersonas(Personas.getOwnPersonas());
			});
		});
	}, [user]);

	const keyboardArrowHandler = useCallback(
		(e: React.KeyboardEvent) => {
			if (e.key === 'ArrowUp') {
				e.preventDefault();
				e.stopPropagation();
				if (keyboardFocusedPersonaIndex <= 0) return;
				setKeyboardFocusedPersonaIndex((v) => v - 1);
			} else if (e.key === 'ArrowDown') {
				e.preventDefault();
				e.stopPropagation();
				if (keyboardFocusedPersonaIndex + 1 >= filteredPersonas.length) return;
				setKeyboardFocusedPersonaIndex((v) => v + 1);
			} else if (e.key === 'Enter') {
				e.preventDefault();
				e.stopPropagation();
				onSelect(filteredPersonas[keyboardFocusedPersonaIndex].id, selectedContext);
			}
		},
		[keyboardFocusedPersonaIndex, setKeyboardFocusedPersonaIndex, filteredPersonas],
	);

	const Item = useCallback(
		({persona, index, selected, onSelect, highlightedResult}: PersonaPickerItemProps) => {
			const onKeyDown = useCallback(
				(e: React.KeyboardEvent) => {
					isKeyboardActivationKey(e.key) && onSelect();
				},
				[onSelect, persona],
			);

			const itemRef = useRef<HTMLDivElement>(null);
			useEffect(() => {
				if (highlightedResult) {
					itemRef.current?.scrollIntoView({
						behavior: 'smooth',
						block: 'nearest',
						inline: 'center',
					});
				}
			}, [highlightedResult]);

			return (
				<FocusRing data-flx="personas.persona-picker-popout.item.focus-ring">
					<div
						role="option"
						tabIndex={-1}
						className={clsx(styles.item, highlightedResult && styles.highlightedResult)}
						onClick={onSelect}
						onKeyDown={onKeyDown}
						data-selected={selected || undefined}
						data-flx="personas.persona-picker-popout.item.item.select"
						ref={itemRef}
						onFocus={() => setKeyboardFocusedPersonaIndex(index)}
					>
						<Avatar
							className={styles.avatar}
							user={user}
							guildId={channel.guildId}
							size={32}
							personaId={persona.id === '' ? undefined : persona.id}
							personaAvatar={persona.id === '' ? undefined : persona.avatar}
							data-flx="personas.persona-picker-popout.item.avatar"
						/>
						<div className={styles.nameColumn} data-flx="personas.persona-picker-popout.item.name-column">
							<span /*className={styles.primaryName}*/ data-flx="personas.persona-picker-popout.item.span">
								{persona.internal_name}
							</span>
							<span className={styles.secondaryName} data-flx="personas.persona-picker-popout.item.secondary-name">
								<span data-flx="personas.persona-picker-popout.item.span--2">
									{persona.display_name !== persona.internal_name && persona.display_name}
								</span>
								{persona.id === '' && (
									<Tooltip
										text={i18n._(MAIN_ACCOUNT_DESCRIPTOR)}
										data-flx="personas.persona-picker-popout.item.tooltip"
									>
										<CrownIcon
											size={16}
											className={styles.accountIcon}
											color="var(--accent-primary, #BA5AF2)"
											data-flx="personas.persona-picker-popout.item.account-icon"
										/>
									</Tooltip>
								)}
							</span>
						</div>
					</div>
				</FocusRing>
			);
		},
		[globalPersonas, setKeyboardFocusedPersonaIndex],
	);

	const openMoreMenu = useCallback(
		(event: React.MouseEvent<HTMLElement>) => {
			ContextMenuCommands.openFromEvent(
				event,
				(_) => {
					// Immediate feedback
					const [menuSelectedContext, setMenuSelectedContext] = useState(selectedContext);
					function selectContext(context: PersonaContextSelection) {
						setMenuSelectedContext(context);
						setSelectedContext(context);
					}
					return (
						<MenuGroups data-flx="personas.persona-picker-popout.open-more-menu.menu-groups">
							<MenuGroup data-flx="user.component-gallery-tab.open-context-menu.menu-group--3">
								{props.allowContextSelection !== false && (
									<MenuItemSubmenu
										label={i18n._(PERSONA_OVERRIDE_SELECTION_DESCRIPTOR)}
										render={() => (
											<>
												{channel.guildId && (
													<MenuItemRadio
														selected={menuSelectedContext === PersonaContextSelection.GUILD}
														onSelect={() => selectContext(PersonaContextSelection.GUILD)}
														data-flx="user.component-gallery-tab.open-context-menu.menu-item-radio.set-radio-value"
													>
														{i18n._(OVERRIDE_THIS_GUILD_DESCRIPTOR)}
													</MenuItemRadio>
												)}
												<MenuItemRadio
													selected={menuSelectedContext === PersonaContextSelection.CHANNEL}
													onSelect={() => selectContext(PersonaContextSelection.CHANNEL)}
													data-flx="user.component-gallery-tab.open-context-menu.menu-item-radio.set-radio-value"
												>
													{i18n._(OVERRIDE_THIS_CHANNEL_DESCRIPTOR)}
												</MenuItemRadio>
												<MenuItemRadio
													selected={menuSelectedContext === PersonaContextSelection.GLOBAL}
													onSelect={() => {
														if (channel.guildId) Personas.clearSpecificActivePersona(channel.guildId);
														Personas.clearSpecificActivePersona(channel.id);
														selectContext(PersonaContextSelection.GLOBAL);
													}}
													data-flx="user.component-gallery-tab.open-context-menu.menu-item-radio.set-radio-value"
												>
													{i18n._(OVERRIDE_NONE_DESCRIPTOR)}
												</MenuItemRadio>
											</>
										)}
										data-flx="personas.persona-picker-popout.open-more-menu.menu-item-submenu"
									/>
								)}
								<MenuItemSubmenu
									label={i18n._(TRIGGER_BEHAVIOR_DESCRIPTOR)}
									render={() => (
										<>
											<MenuItemRadio
												selected={Personas.latchMode === PersonaSettings_LatchMode.OFF}
												onSelect={() => (Personas.latchMode = PersonaSettings_LatchMode.OFF)}
												data-flx="user.component-gallery-tab.open-context-menu.menu-item-radio.set-radio-value"
											>
												{i18n._(LATCH_OFF_DESCRIPTOR)}
											</MenuItemRadio>
											<MenuItemRadio
												selected={Personas.latchMode === PersonaSettings_LatchMode.MANUAL}
												onSelect={() => (Personas.latchMode = PersonaSettings_LatchMode.MANUAL)}
												data-flx="user.component-gallery-tab.open-context-menu.menu-item-radio.set-radio-value"
											>
												{i18n._(LATCH_MANUAL_DESCRIPTOR)}
											</MenuItemRadio>
											<MenuItemRadio
												selected={Personas.latchMode === PersonaSettings_LatchMode.TRIGGER_SWITCHING}
												onSelect={() => (Personas.latchMode = PersonaSettings_LatchMode.TRIGGER_SWITCHING)}
												data-flx="user.component-gallery-tab.open-context-menu.menu-item-radio.set-radio-value"
											>
												{i18n._(LATCH_TRIGGER_SWITCHING_DESCRIPTOR)}
											</MenuItemRadio>
										</>
									)}
									data-flx="personas.persona-picker-popout.open-more-menu.menu-item-submenu--2"
								/>
							</MenuGroup>
						</MenuGroups>
					);
				},
				{
					align: 'bottom-right',
					returnFocus: false,
					onClose: () => setTimeout(() => filterInputRef.current?.focus(), 10),
				},
			);
		},
		[
			Personas.latchMode,
			Personas.contextActivePersonaIds,
			filterInputRef.current,
			selectedPersonaId,
			selectedContext,
			setSelectedContext,
			channel,
			i18n,
		],
	);

	const [isMobileMoreMenuOpen, setMobileMoreMenuOpen] = useState(false);

	const PersonaContextHint = useCallback(() => {
		if (selectedContext === PersonaContextSelection.CHANNEL) {
			return <Trans>Selecting for this channel only</Trans>;
		} else if (selectedContext === PersonaContextSelection.GUILD) {
			return <Trans>Selecting for this community only</Trans>;
		} else return null;
	}, [selectedContext]);

	const surfaceRef = useRef<HTMLDivElement | null>(null);
	return (
		<div
			ref={surfaceRef}
			className={clsx(styles.root, props.isMobile && styles.mobile)}
			data-flx="personas.persona-picker-popout.root"
		>
			<FocusRingScope containerRef={surfaceRef} data-flx="personas.persona-picker-popout.focus-ring-scope">
				<div className={styles.header} data-flx="personas.persona-picker-popout.header">
					<Input
						label={<Trans>Filter personas</Trans>}
						placeholder={i18n._(PERSONA_FILTER_PLACEHOLDER_DESCRIPTOR)}
						value={filter}
						type="text"
						onChange={(e) => setFilter(e.target.value)}
						onKeyDown={keyboardArrowHandler}
						ref={filterInputRef}
						onFocus={() => FocusRingManager.setRingsEnabled(false)}
						onBlur={() => FocusRingManager.setRingsEnabled(true)}
						data-flx="personas.persona-picker-popout.input.set-filter.text"
					/>
					<div className={styles.contextLabel} data-flx="personas.persona-picker-popout.context-label">
						<PersonaContextHint data-flx="personas.persona-picker-popout.persona-context-hint" />
					</div>
					<output
						aria-live="polite"
						aria-atomic="true"
						className={styles.srOnly}
						data-flx="personas.persona-picker-popout.sr-only"
					>
						{filteredPersonas[keyboardFocusedPersonaIndex]?.display_name ||
							filteredPersonas[keyboardFocusedPersonaIndex]?.internal_name ||
							''}
					</output>
				</div>
				<div tabIndex={-1} className={styles.scrollingArea} data-flx="personas.persona-picker-popout.scrolling-area">
					{filteredPersonas.map((v, i) => (
						<Item
							key={v.id}
							index={i}
							persona={v}
							selected={selectedPersonaId === v.id}
							highlightedResult={keyboardFocusedPersonaIndex === i}
							onSelect={() => onSelect(v.id, selectedContext)}
							data-flx="personas.persona-picker-popout.item.select"
						/>
					))}
				</div>
				{props.isMobile ? (
					<>
						<Button
							fitContainer
							variant="secondary"
							onClick={() => {
								handleDeepLinkUrl('fluxer://settings/user?tab=personas');
								PersonaPickerMobile.close();
							}}
							leftIcon={<PencilIcon data-flx="personas.persona-picker-popout.pencil-icon" />}
							data-flx="personas.persona-picker-popout.button.deep-link-url"
						>
							<Trans>Manage Personas</Trans>
						</Button>
						<Button
							fitContainer
							variant="secondary"
							disabled={isMobileMoreMenuOpen}
							onClick={() => setMobileMoreMenuOpen((v) => !v)}
							leftIcon={<MoreIcon data-flx="personas.persona-picker-popout.more-icon" />}
							data-flx="personas.persona-picker-popout.button.set-mobile-more-menu-open"
						>
							{i18n._(MORE_ACTIONS_DESCRIPTOR)}
						</Button>
						{isMobileMoreMenuOpen && (
							<PersonaPickerMobileMoreMenuSheet
								isOpen={isMobileMoreMenuOpen}
								onClose={() => setMobileMoreMenuOpen(false)}
								selectedContext={selectedContext}
								setSelectedContext={setSelectedContext}
								channel={channel}
								data-flx="personas.persona-picker-popout.persona-picker-mobile-more-menu-sheet"
							/>
						)}
					</>
				) : (
					<div className={styles.footer} data-flx="personas.persona-picker-popout.footer">
						<Button
							compact
							variant="ghost"
							onClick={() => {
								handleDeepLinkUrl('fluxer://settings/user?tab=personas');
							}}
							leftIcon={<PencilIcon data-flx="personas.persona-picker-popout.pencil-icon--2" />}
							data-flx="personas.persona-picker-popout.button.deep-link-url--2"
						>
							<Trans>Manage Personas</Trans>
						</Button>
						<Button
							compact
							square
							variant="ghost"
							onClick={openMoreMenu}
							icon={<MoreIcon size={16} data-flx="personas.persona-picker-popout.more-icon" />}
							aria-label={i18n._(MORE_ACTIONS_DESCRIPTOR)}
							data-flx="personas.persona-picker-popout.button.open-more-menu"
						></Button>
					</div>
				)}
			</FocusRingScope>
		</div>
	);
});
