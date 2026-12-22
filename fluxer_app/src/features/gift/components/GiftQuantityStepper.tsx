// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/gift/components/GiftQuantityStepper.module.css';
import {Button} from '@app/features/ui/button/Button';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {MinusIcon, PlusIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {useRef, useState} from 'react';

const GIFT_QUANTITY_LABEL_DESCRIPTOR = msg({
	message: 'How many',
	comment: 'Accessible label of the control that sets how many gifts of the chosen length to buy or send at once.',
});
const DECREASE_GIFT_QUANTITY_DESCRIPTOR = msg({
	message: 'One gift fewer',
	comment: 'Accessible label of the button that lowers the number of gifts to buy or send by one.',
});
const INCREASE_GIFT_QUANTITY_DESCRIPTOR = msg({
	message: 'One gift more',
	comment: 'Accessible label of the button that raises the number of gifts to buy or send by one.',
});

interface GiftQuantityStepperProps {
	value: number;
	max: number;
	disabled?: boolean;
	onChange: (value: number) => void;
	className?: string;
}

export function GiftQuantityStepper({value, max, disabled = false, onChange, className}: GiftQuantityStepperProps) {
	const {i18n} = useLingui();
	const [draft, setDraft] = useState<string | null>(null);
	const decreaseRef = useRef<HTMLButtonElement | null>(null);
	const increaseRef = useRef<HTMLButtonElement | null>(null);
	const change = (next: number) => {
		const clamped = Math.min(max, Math.max(1, next));
		if (clamped === value) return;
		onChange(clamped);
		if (clamped <= 1) increaseRef.current?.focus();
		else if (clamped >= max) decreaseRef.current?.focus();
	};
	const type = (text: string) => {
		const digits = text.replace(/\D/g, '');
		if (digits === '') {
			setDraft('');
			return;
		}
		setDraft(null);
		onChange(Math.min(max, Math.max(1, Number.parseInt(digits, 10))));
	};
	return (
		<div
			className={clsx(styles.stepper, className)}
			role="group"
			aria-label={i18n._(GIFT_QUANTITY_LABEL_DESCRIPTOR)}
			data-flx="gift.gift-quantity-stepper.stepper"
		>
			<Button
				ref={decreaseRef}
				square
				compact
				variant="ghost"
				icon={<MinusIcon weight="bold" data-flx="gift.gift-quantity-stepper.minus-icon" />}
				aria-label={i18n._(DECREASE_GIFT_QUANTITY_DESCRIPTOR)}
				disabled={disabled || value <= 1}
				onClick={() => change(value - 1)}
				data-flx="gift.gift-quantity-stepper.button.decrease"
			/>
			<input
				className={styles.value}
				type="text"
				inputMode="numeric"
				maxLength={String(max).length}
				aria-label={i18n._(GIFT_QUANTITY_LABEL_DESCRIPTOR)}
				value={draft ?? String(value)}
				disabled={disabled}
				onChange={(event) => type(event.target.value)}
				onBlur={() => setDraft(null)}
				onKeyDown={(event) => {
					if (event.key === 'ArrowUp' || event.key === 'ArrowDown') {
						event.preventDefault();
						setDraft(null);
						change(value + (event.key === 'ArrowUp' ? 1 : -1));
					}
				}}
				data-flx="gift.gift-quantity-stepper.value"
			/>
			<Button
				ref={increaseRef}
				square
				compact
				variant="ghost"
				icon={<PlusIcon weight="bold" data-flx="gift.gift-quantity-stepper.plus-icon" />}
				aria-label={i18n._(INCREASE_GIFT_QUANTITY_DESCRIPTOR)}
				disabled={disabled || value >= max}
				onClick={() => change(value + 1)}
				data-flx="gift.gift-quantity-stepper.button.increase"
			/>
		</div>
	);
}
