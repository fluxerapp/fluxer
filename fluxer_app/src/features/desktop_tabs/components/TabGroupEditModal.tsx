// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import {useFormSubmit} from '@app/features/app/hooks/useFormSubmit';
import colorStyles from '@app/features/desktop_tabs/components/TabGroupColors.module.css';
import styles from '@app/features/desktop_tabs/components/TabGroupEditModal.module.css';
import {TAB_GROUP_COLOR_DESCRIPTORS} from '@app/features/desktop_tabs/components/TabGroupMessages';
import {TAB_GROUP_COLORS, type TabGroupColor} from '@app/features/desktop_tabs/model/TabStripModel';
import LocationTabs from '@app/features/desktop_tabs/state/LocationTabs';
import {CANCEL_DESCRIPTOR, SAVE_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {Form} from '@app/features/ui/components/form/Form';
import {Input} from '@app/features/ui/components/form/FormInput';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {getNextTabIndex, getTabNavigationDirection} from '@app/features/ui/tabs/TabKeyboardNavigation';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {CheckIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useId, useRef, useState} from 'react';
import {useForm} from 'react-hook-form';

const MAX_GROUP_NAME_LENGTH = 50;

const EDIT_GROUP_DESCRIPTOR = msg({
	message: 'Edit group',
	comment: 'Desktop tabs. Title of the dialog that names a tab group and picks its colour.',
});
const GROUP_NAME_DESCRIPTOR = msg({
	message: 'Group name',
	comment: 'Desktop tabs. Label of the name field in the tab group dialog.',
});
const COLOR_DESCRIPTOR = msg({
	message: 'Color',
	comment: 'Desktop tabs. Label of the colour choices in the tab group dialog.',
});

interface FormInputs {
	name: string;
}

interface TabGroupEditModalProps {
	readonly groupId: string;
}

export const TabGroupEditModal = observer(function TabGroupEditModal({groupId}: TabGroupEditModalProps) {
	const {i18n} = useLingui();
	const group = LocationTabs.group(groupId);
	const [color, setColor] = useState<TabGroupColor>(group?.color ?? TAB_GROUP_COLORS[0]);
	const colorLabelId = useId();
	const swatchRefs = useRef<Array<HTMLButtonElement | null>>([]);
	const form = useForm<FormInputs>({defaultValues: {name: group?.name ?? ''}});
	const {handleSubmit} = useFormSubmit({
		form,
		onSubmit: async (data: FormInputs) => {
			LocationTabs.editGroup(groupId, {name: data.name, color});
			ModalCommands.pop();
		},
		defaultErrorField: 'name',
	});
	const handleSwatchKeyDown = (event: React.KeyboardEvent<HTMLButtonElement>, index: number) => {
		let direction = getTabNavigationDirection(event.key, 'both');
		if (direction == null) return;
		if (
			getComputedStyle(event.currentTarget).direction === 'rtl' &&
			(event.key === 'ArrowLeft' || event.key === 'ArrowRight')
		) {
			direction = direction === 'next' ? 'previous' : 'next';
		}
		const next = getNextTabIndex(index, TAB_GROUP_COLORS.length, direction);
		if (next == null) return;
		event.preventDefault();
		swatchRefs.current[next]?.focus();
		setColor(TAB_GROUP_COLORS[next]);
	};
	return (
		<Modal.Root size="small" centered data-flx="desktop-tabs.tab-group-edit-modal.root">
			<Form
				form={form}
				onSubmit={handleSubmit}
				aria-label={i18n._(EDIT_GROUP_DESCRIPTOR)}
				data-flx="desktop-tabs.tab-group-edit-modal.form"
			>
				<Modal.Header title={i18n._(EDIT_GROUP_DESCRIPTOR)} data-flx="desktop-tabs.tab-group-edit-modal.header" />
				<Modal.Content data-flx="desktop-tabs.tab-group-edit-modal.content">
					<Modal.ContentLayout data-flx="desktop-tabs.tab-group-edit-modal.content-layout">
						<Input
							{...form.register('name')}
							autoFocus={true}
							autoComplete="off"
							label={i18n._(GROUP_NAME_DESCRIPTOR)}
							maxLength={MAX_GROUP_NAME_LENGTH}
							data-flx="desktop-tabs.tab-group-edit-modal.name"
						/>
						<div className={styles.field} data-flx="desktop-tabs.tab-group-edit-modal.color-field">
							<span id={colorLabelId} className={styles.label} data-flx="desktop-tabs.tab-group-edit-modal.color-label">
								{i18n._(COLOR_DESCRIPTOR)}
							</span>
							<div
								role="radiogroup"
								aria-labelledby={colorLabelId}
								className={styles.swatches}
								data-flx="desktop-tabs.tab-group-edit-modal.swatches"
							>
								{TAB_GROUP_COLORS.map((choice, index) => {
									const selected = choice === color;
									return (
										<FocusRing key={choice} offset={2} data-flx="desktop-tabs.tab-group-edit-modal.swatch.focus-ring">
											<button
												ref={(node) => {
													swatchRefs.current[index] = node;
												}}
												type="button"
												role="radio"
												aria-checked={selected}
												aria-label={i18n._(TAB_GROUP_COLOR_DESCRIPTORS[choice])}
												tabIndex={selected ? 0 : -1}
												className={clsx(styles.swatch, colorStyles.color)}
												onClick={() => setColor(choice)}
												onKeyDown={(event) => handleSwatchKeyDown(event, index)}
												data-group-color={choice}
												data-flx="desktop-tabs.tab-group-edit-modal.swatch"
											>
												{selected && (
													<CheckIcon
														weight="bold"
														aria-hidden={true}
														data-flx="desktop-tabs.tab-group-edit-modal.swatch.check-icon"
													/>
												)}
											</button>
										</FocusRing>
									);
								})}
							</div>
						</div>
					</Modal.ContentLayout>
				</Modal.Content>
				<Modal.Footer data-flx="desktop-tabs.tab-group-edit-modal.footer">
					<Button onClick={ModalCommands.pop} variant="secondary" data-flx="desktop-tabs.tab-group-edit-modal.cancel">
						{i18n._(CANCEL_DESCRIPTOR)}
					</Button>
					<Button
						type="submit"
						submitting={form.formState.isSubmitting}
						data-flx="desktop-tabs.tab-group-edit-modal.save"
					>
						{i18n._(SAVE_DESCRIPTOR)}
					</Button>
				</Modal.Footer>
			</Form>
		</Modal.Root>
	);
});
