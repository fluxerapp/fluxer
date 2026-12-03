import Accessibility from '@app/features/accessibility/state/Accessibility';
import buttonStyles from '@app/features/channel/components/textarea/TextareaButton.module.css';
import type {Channel} from '@app/features/channel/models/Channel';
import {ComponentBus} from '@app/features/platform/utils/ComponentBus';
import {Button} from '@app/features/ui/button/Button';
import * as PopoutCommands from '@app/features/ui/commands/PopoutCommands';
import {Avatar} from '@app/features/ui/components/Avatar';
import {openPopout} from '@app/features/ui/popover/PopoverPopout';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import Personas from '@app/features/user/state/Personas';
import Users from '@app/features/user/state/Users';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react';
import {UserSwitchIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {runInAction} from 'mobx';
import {observer} from 'mobx-react-lite';
import {useCallback, useEffect, useRef, useState} from 'react';
import * as PersonaCommands from '../commands/Personas';
import PersonaPickerMobile from '../state/PersonaPickerMobile';
import styles from './PersonaPickerComposerButton.module.css';
import {PersonaContextSelection, PersonaPickerPopout} from './popouts/PersonaPickerPopout';

const SELECT_PERSONA_DESCRIPTOR = msg({
	message: 'Select persona',
	comment: 'Tooltip for the persona selection button',
});

interface PersonaPickerComposerButtonProps {
	channel: Channel;
}

export const PersonaPickerComposerButton = observer<PersonaPickerComposerButtonProps>((props) => {
	const i18n = useLingui();
	const personaPickerRef = useRef<HTMLButtonElement | null>(null);
	const [personaPickerOpen, setPersonaPickerOpen] = useState(false);
	const getActivePersona = useCallback(
		() => Personas.getActivePersonaFromContext(props.channel.id, props.channel.guildId),
		[],
	);
	const [hasPersonas, setHasPersonas] = useState(() => !!Personas.getOwnPersonas().length);
	const [selectedPersona, setSelectedPersona] = useState(getActivePersona);
	const isMobile = MobileLayout.isEnabled();
	const hasChannelPersona = Personas.hasSpecificActivePersona(props.channel.id);
	const hasGuildPersona = props.channel.guildId && Personas.hasSpecificActivePersona(props.channel.guildId);

	useEffect(() => {
		void PersonaCommands.fetchUserPersonas().then((personas) => {
			runInAction(() => {
				Personas.cachePersonas(personas);
			});
			setHasPersonas(!!Personas.getOwnPersonas().length);
		});

		return Personas.subscribe(() => {
			setSelectedPersona(getActivePersona);
			setHasPersonas(!!Personas.getOwnPersonas().length);
		});
	}, [props.channel]);

	const updatePersona = useCallback(
		(persona_id: string | null, context: PersonaContextSelection) => {
			if (context === PersonaContextSelection.CHANNEL) {
				Personas.setSpecificActivePersona(props.channel.id, persona_id || '');
				return;
			} else if (context === PersonaContextSelection.GUILD) {
				if (!props.channel.guildId) return;
				Personas.setSpecificActivePersona(props.channel.guildId, persona_id || '');
				Personas.clearSpecificActivePersona(props.channel.id);
			} else if (context === PersonaContextSelection.GLOBAL || !context) {
				Personas.clearSpecificActivePersona(props.channel.id);
				if (props.channel.guildId) Personas.clearSpecificActivePersona(props.channel.guildId);
				Personas.setGlobalActivePersona(persona_id || '');
			}
		},
		[hasChannelPersona, hasGuildPersona, Personas, props.channel],
	);

	const popoutKey = 'PERSONA_PICKER';
	const openPersonaPicker = useCallback(() => {
		if (isMobile) {
			PersonaPickerMobile.open({
				channel: props.channel,
				onSelect: updatePersona,
			});
		} else {
			openPopout(
				personaPickerRef.current!,
				{
					position: 'top-start',
					render: () => (
						<PersonaPickerPopout
							channel={props.channel}
							onSelect={updatePersona}
							data-flx="personas.persona-picker-composer-button.persona-picker-popout.set-global-active-persona"
						/>
					),
					preventInvert: true,
					shouldAutoUpdate: false,
					onOpen: () => setPersonaPickerOpen(true),
					onClose: () => setPersonaPickerOpen(false),
				},
				popoutKey,
			);
		}
	}, [isMobile, setPersonaPickerOpen, props.channel, personaPickerRef.current, updatePersona]);

	useEffect(() => {
		const unsubscribe = ComponentBus.subscribe('PERSONA_PICKER_TOGGLE', (payload?: unknown) => {
			const data = payload as {channelId?: string} | undefined;
			if (data == null || data.channelId !== props.channel.id) {
				return;
			}
			if (personaPickerOpen) {
				PersonaPickerMobile.close();
				PopoutCommands.close(popoutKey);
			} else {
				openPersonaPicker();
			}
		});
		return unsubscribe;
	}, [props.channel.id, openPersonaPicker, personaPickerOpen]);

	return (
		hasPersonas &&
		Accessibility.showPersonaPickerButton && (
			<Tooltip text={i18n._(SELECT_PERSONA_DESCRIPTOR)} data-flx="personas.persona-picker-composer-button.tooltip">
				<Button
					ref={personaPickerRef}
					aria-label="Select persona"
					square
					compact
					variant="ghost"
					onClick={openPersonaPicker}
					className={clsx(
						buttonStyles.button,
						buttonStyles.buttonCompact,
						styles.personaAvatar,
						styles.buttonMarker,
						personaPickerOpen && styles.contextMenuHover,
					)}
					icon={
						<div
							className={clsx(styles.personaAvatar, personaPickerOpen && styles.contextMenuHover)}
							data-flx="personas.persona-picker-composer-button.persona-avatar--2"
						>
							{selectedPersona ? (
								<Avatar
									size={36}
									user={Users.currentUser!}
									personaId={selectedPersona?.id}
									personaAvatar={selectedPersona?.avatar || undefined}
									data-flx="personas.persona-picker-composer-button.avatar"
								/>
							) : (
								<UserSwitchIcon
									className={buttonStyles.icon}
									data-flx="personas.persona-picker-composer-button.user-switch-icon"
								/>
							)}
						</div>
					}
					data-flx="personas.persona-picker-composer-button.persona-avatar"
				/>
			</Tooltip>
		)
	);
});
