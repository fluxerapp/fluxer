// SPDX-License-Identifier: AGPL-3.0-or-later

import authStepStyles from '@app/features/auth/flow/AuthStep.module.css';
import {QuietButton} from '@app/features/auth/flow/QuietButton';
import {formatCountdown} from '@app/features/auth/hooks/useResendCooldown';
import * as TextCopyCommands from '@app/features/ui/commands/TextCopyCommands';
import {Trans, useLingui} from '@lingui/react/macro';
import {CheckIcon, CopyIcon} from '@phosphor-icons/react';
import {type ReactNode, useCallback, useEffect, useState} from 'react';

interface HandoffCodeTileProps {
	readonly code: string | null;
	readonly remainingSeconds: number | null;
	readonly caption?: ReactNode;
}

export function HandoffCodeTile({code, remainingSeconds, caption = null}: HandoffCodeTileProps) {
	const {i18n} = useLingui();
	const [copied, setCopied] = useState(false);
	useEffect(() => {
		if (!copied) return;
		const timer = setTimeout(() => setCopied(false), 2000);
		return () => clearTimeout(timer);
	}, [copied]);
	const handleCopy = useCallback(async () => {
		if (code === null) return;
		await TextCopyCommands.copy(i18n, code);
		setCopied(true);
	}, [code, i18n]);
	const compact = code === null ? '' : code.replace(/-/g, '');
	const seconds = remainingSeconds ?? 0;
	const time = formatCountdown(seconds);
	return (
		<div className={authStepStyles.matchTile} data-flx="auth.flow.handoff-code-tile">
			{caption === null ? null : (
				<p className={authStepStyles.matchLabel} data-flx="auth.flow.handoff-code-tile.caption">
					{caption}
				</p>
			)}
			<div className={authStepStyles.codeTileRow} data-flx="auth.flow.handoff-code-tile.row">
				{code === null ? (
					<span className={authStepStyles.matchValue} data-flx="auth.flow.handoff-code-tile.pending">
						<span
							className={authStepStyles.liveSpinner}
							aria-hidden="true"
							data-flx="auth.flow.handoff-code-tile.spinner"
						/>
					</span>
				) : (
					<span className={authStepStyles.matchValue} data-flx="auth.flow.handoff-code-tile.code">
						<span data-flx="auth.flow.handoff-code-tile.code.start">{compact.slice(0, 6)}</span>
						<span
							className={authStepStyles.codeValueSeparator}
							aria-hidden="true"
							data-flx="auth.flow.handoff-code-tile.code.separator"
						>
							-
						</span>
						<span data-flx="auth.flow.handoff-code-tile.code.end">{compact.slice(6, 12)}</span>
					</span>
				)}
				<QuietButton
					disabled={code === null}
					onClick={() => void handleCopy()}
					data-flx="auth.flow.handoff-code-tile.button.copy"
				>
					<span className={authStepStyles.codeCopy} data-flx="auth.flow.handoff-code-tile.button.copy.content">
						{copied ? (
							<CheckIcon weight="bold" aria-hidden="true" data-flx="auth.flow.handoff-code-tile.copied-icon" />
						) : (
							<CopyIcon weight="bold" aria-hidden="true" data-flx="auth.flow.handoff-code-tile.copy-icon" />
						)}
						{copied ? <Trans>Copied</Trans> : <Trans>Copy</Trans>}
					</span>
				</QuietButton>
			</div>
			<div className={authStepStyles.matchFacts} data-flx="auth.flow.handoff-code-tile.meta">
				<div className={authStepStyles.codeMetaRow} data-flx="auth.flow.handoff-code-tile.meta.row">
					<span className={authStepStyles.liveLine} aria-live="polite" data-flx="auth.flow.handoff-code-tile.waiting">
						<span
							className={authStepStyles.liveSpinner}
							aria-hidden="true"
							data-flx="auth.flow.handoff-code-tile.waiting-spinner"
						/>
						<Trans>Waiting for approval</Trans>
					</span>
					{remainingSeconds === null ? null : (
						<span className={authStepStyles.codeTimer} data-flx="auth.flow.handoff-code-tile.timer">
							<Trans comment="Countdown next to a sign-in code on another device. time is minutes and seconds, such as 4:59.">
								Expires in {time}
							</Trans>
						</span>
					)}
				</div>
			</div>
		</div>
	);
}
