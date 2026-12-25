// SPDX-License-Identifier: AGPL-3.0-or-later

import {COPY_CODE_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {CopyButton} from '@app/features/ui/components/CopyButton';
import styles from '@app/features/voice/components/VoiceCodeGrid.module.css';
import {voiceCodeAccessibleLabel, voiceCodeCells} from '@app/features/voice/utils/VoicePrivacyModel';
import {clsx} from 'clsx';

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
	return (
		<CopyButton
			value={code ?? ''}
			label={COPY_CODE_DESCRIPTOR}
			disabled={code === null}
			className={styles.copy}
			buttonClassName={styles.copyButton}
			iconClassName={styles.copyIcon}
			data-flx="voice.voice-code-grid.voice-code-copy-button.copy"
		/>
	);
}
