// SPDX-License-Identifier: AGPL-3.0-or-later

import {COPIED_DESCRIPTOR, COPY_CODE_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Button} from '@app/features/ui/button/Button';
import * as TextCopyCommands from '@app/features/ui/commands/TextCopyCommands';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import styles from '@app/features/voice/components/VoiceCodeGrid.module.css';
import {voiceCodeAccessibleLabel, voiceCodeCells} from '@app/features/voice/utils/VoicePrivacyModel';
import {useLingui} from '@lingui/react/macro';
import {CheckIcon, CopyIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {useEffect, useRef, useState} from 'react';

const COPIED_FEEDBACK_MS = 2000;

interface VoiceCodeGridProps {
	code: string | null;
	groupCount: number;
	variant: 'large' | 'compact';
	pendingLabel: string;
	className?: string;
}

export function VoiceCodeGrid({code, groupCount, variant, pendingLabel, className}: VoiceCodeGridProps) {
	const {groups, pending} = voiceCodeCells(code, groupCount);
	return (
		<div
			role="group"
			dir="ltr"
			aria-label={pending ? pendingLabel : voiceCodeAccessibleLabel(groups)}
			aria-busy={pending}
			className={clsx(
				styles.grid,
				variant === 'large' ? styles.large : styles.compact,
				pending && styles.pending,
				className,
			)}
			data-flx={`voice.voice-code-grid.${variant}.${pending ? 'pending' : 'ready'}`}
		>
			{groups.map((group, index) => (
				<span key={index} aria-hidden className={styles.group} data-flx="voice.voice-code-grid.group">
					{group}
				</span>
			))}
		</div>
	);
}

interface VoiceCodeCopyButtonProps {
	code: string | null;
}

export function VoiceCodeCopyButton({code}: VoiceCodeCopyButtonProps) {
	const {i18n} = useLingui();
	const [copied, setCopied] = useState(false);
	const resetRef = useRef<number | null>(null);
	useEffect(
		() => () => {
			if (resetRef.current !== null) window.clearTimeout(resetRef.current);
		},
		[],
	);
	if (code === null) return null;
	const label = i18n._(copied ? COPIED_DESCRIPTOR : COPY_CODE_DESCRIPTOR);
	const handleCopy = () => {
		void TextCopyCommands.copy(i18n, code).then((copiedToClipboard) => {
			if (!copiedToClipboard) return;
			setCopied(true);
			if (resetRef.current !== null) window.clearTimeout(resetRef.current);
			resetRef.current = window.setTimeout(() => setCopied(false), COPIED_FEEDBACK_MS);
		});
	};
	const Icon = copied ? CheckIcon : CopyIcon;
	return (
		<Tooltip text={label} data-flx="voice.voice-code-grid.copy-tooltip">
			<Button
				variant="secondary"
				compact
				square
				icon={
					<Icon
						weight="bold"
						className={clsx(styles.copyIcon, copied && styles.copiedIcon)}
						data-flx="voice.voice-code-grid.copy-icon"
					/>
				}
				aria-label={label}
				onClick={handleCopy}
				data-flx="voice.voice-code-grid.button.copy"
			/>
		</Tooltip>
	);
}
