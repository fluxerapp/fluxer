// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/app/components/layout/ChannelItem.module.css';
import {useMergeRefs} from '@app/features/app/hooks/useMergeRefs';
import {useTextOverflow} from '@app/features/ui/hooks/useTextOverflow';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useRef} from 'react';

interface ChannelItemContentProps {
	icon?: React.ReactNode;
	name: string;
	actions?: React.ReactNode;
	isCategory?: boolean;
	nameClassName?: string;
	subtitle?: string | null;
	subtitleRef?: React.Ref<HTMLSpanElement>;
}

export const ChannelItemContent: React.FC<ChannelItemContentProps> = observer(
	({icon, name, actions, isCategory = false, nameClassName, subtitle, subtitleRef}) => {
		const nameRef = useRef<HTMLSpanElement>(null);
		const isNameOverflowing = useTextOverflow(nameRef, {content: name});
		const ownSubtitleRef = useRef<HTMLSpanElement>(null);
		const mergedSubtitleRef = useMergeRefs([ownSubtitleRef, subtitleRef]);
		const isSubtitleOverflowing = useTextOverflow(ownSubtitleRef, {content: subtitle});
		if (isCategory) {
			return (
				<>
					<div
						className={styles.categoryContent}
						aria-hidden="true"
						data-flx="app.channel-item-content.category-content"
					>
						<Tooltip text={isNameOverflowing && name ? name : ''} data-flx="app.channel-item-content.tooltip">
							<span
								ref={nameRef}
								className={clsx(styles.categoryName, nameClassName)}
								data-flx="app.channel-item-content.category-name"
							>
								{name}
							</span>
						</Tooltip>
					</div>
					{actions && (
						<div className={styles.channelItemActions} data-flx="app.channel-item-content.channel-item-actions">
							{actions}
						</div>
					)}
				</>
			);
		}
		const nameNode = (
			<Tooltip text={isNameOverflowing && name ? name : ''} data-flx="app.channel-item-content.tooltip--3">
				<span
					ref={nameRef}
					className={clsx(styles.channelName, nameClassName)}
					aria-hidden="true"
					data-flx="app.channel-item-content.channel-name"
				>
					{name}
				</span>
			</Tooltip>
		);
		return (
			<>
				{icon && (
					<Tooltip text={name} data-flx="app.channel-item-content.tooltip--2">
						<div aria-hidden="true" data-flx="app.channel-item-content.div">
							{icon}
						</div>
					</Tooltip>
				)}
				{subtitle ? (
					<span className={styles.channelNameStack} data-flx="app.channel-item-content.channel-name-stack">
						{nameNode}
						<Tooltip text={isSubtitleOverflowing ? subtitle : ''} data-flx="app.channel-item-content.subtitle-tooltip">
							<span
								ref={mergedSubtitleRef}
								className={styles.channelSubtitle}
								data-flx="app.channel-item-content.subtitle"
							>
								{subtitle}
							</span>
						</Tooltip>
					</span>
				) : (
					nameNode
				)}
				{actions && (
					<div className={styles.channelItemActions} data-flx="app.channel-item-content.channel-item-actions--2">
						{actions}
					</div>
				)}
			</>
		);
	},
);
