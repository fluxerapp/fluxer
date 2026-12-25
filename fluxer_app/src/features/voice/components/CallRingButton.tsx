// SPDX-License-Identifier: AGPL-3.0-or-later

import {RING_DESCRIPTOR, ringCallRecipient} from '@app/features/ui/action_menu/items/CallMenuItems';
import {Button} from '@app/features/ui/button/Button';
import {useLingui} from '@lingui/react/macro';
import {PhoneIcon} from '@phosphor-icons/react';
import type React from 'react';
import {useCallback, useState} from 'react';

interface CallRingButtonProps {
	channelId: string;
	userId: string;
	className?: string;
}

export function CallRingButton({channelId, userId, className}: CallRingButtonProps) {
	const {i18n} = useLingui();
	const [submitting, setSubmitting] = useState(false);
	const handleRing = useCallback(
		async (event: React.MouseEvent<HTMLButtonElement> | React.KeyboardEvent<HTMLButtonElement>) => {
			event.stopPropagation();
			setSubmitting(true);
			await ringCallRecipient(i18n, channelId, userId);
			setSubmitting(false);
		},
		[i18n, channelId, userId],
	);
	return (
		<Button
			small
			compact
			variant="secondary"
			className={className}
			submitting={submitting}
			leftIcon={<PhoneIcon weight="fill" data-flx="voice.call-ring-button.icon" />}
			onClick={handleRing}
			data-flx="voice.call-ring-button"
		>
			{i18n._(RING_DESCRIPTOR)}
		</Button>
	);
}
