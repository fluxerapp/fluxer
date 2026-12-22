// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/app/components/dialogs/shared/ClearableSearchInput.module.css';
import {CLEAR_SEARCH_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Input} from '@app/features/ui/components/form/FormInput';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {useLingui} from '@lingui/react/macro';
import {MagnifyingGlassIcon, XIcon} from '@phosphor-icons/react';
import {forwardRef, useImperativeHandle, useRef} from 'react';

function normaliseSearchText(value: string): string {
	return value
		.normalize('NFD')
		.replace(/\p{Diacritic}/gu, '')
		.toLocaleLowerCase();
}

export function matchesSearchQuery(query: string, ...values: Array<string | undefined>): boolean {
	const needle = normaliseSearchText(query.trim());
	if (needle === '') return true;
	return values.some((value) => value != null && normaliseSearchText(value).includes(needle));
}

interface ClearableSearchInputProps {
	readonly value: string;
	readonly onChange: (value: string) => void;
	readonly placeholder: string;
	readonly className?: string;
	readonly autoFocus?: boolean;
	readonly onKeyDown?: (event: React.KeyboardEvent<HTMLInputElement>) => void;
}

export const ClearableSearchInput = forwardRef<HTMLInputElement, ClearableSearchInputProps>(
	function ClearableSearchInput({value, onChange, placeholder, className, autoFocus, onKeyDown}, ref) {
		const {i18n} = useLingui();
		const inputRef = useRef<HTMLInputElement>(null);
		useImperativeHandle(ref, () => inputRef.current as HTMLInputElement);
		const clear = () => {
			onChange('');
			inputRef.current?.focus();
		};
		return (
			<Input
				ref={inputRef}
				type="text"
				value={value}
				onChange={(event) => onChange(event.target.value)}
				onKeyDown={(event) => {
					if (event.key === 'Escape' && value !== '') {
						event.preventDefault();
						event.stopPropagation();
						onChange('');
					}
					onKeyDown?.(event);
				}}
				placeholder={placeholder}
				aria-label={placeholder}
				autoFocus={autoFocus}
				spellCheck={false}
				autoComplete="off"
				className={className}
				leftIcon={
					<MagnifyingGlassIcon
						size={remFromPx(16)}
						weight="bold"
						data-flx="app.clearable-search-input.magnifying-glass-icon"
					/>
				}
				rightElement={
					value !== '' ? (
						<FocusRing offset={-2} data-flx="app.clearable-search-input.focus-ring">
							<button
								type="button"
								className={styles.clearButton}
								onClick={clear}
								aria-label={i18n._(CLEAR_SEARCH_DESCRIPTOR)}
								data-flx="app.clearable-search-input.clear-button"
							>
								<XIcon size={remFromPx(14)} weight="bold" data-flx="app.clearable-search-input.x-icon" />
							</button>
						</FocusRing>
					) : undefined
				}
				data-flx="app.clearable-search-input.input.change.text"
			/>
		);
	},
);
