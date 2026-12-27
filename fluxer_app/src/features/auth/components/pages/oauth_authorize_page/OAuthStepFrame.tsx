// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/auth/components/pages/OAuthAuthorizePage.module.css';
import {AuthStep} from '@app/features/auth/flow/AuthStep';
import type {ReactNode} from 'react';

interface OAuthStepFrameProps {
	readonly inPage: boolean;
	readonly title: ReactNode;
	readonly subtitle?: ReactNode;
	readonly chip?: ReactNode;
	readonly media?: ReactNode;
	readonly children?: ReactNode;
	readonly 'data-flx': string;
}

export function OAuthStepFrame({
	inPage,
	title,
	subtitle = null,
	chip = null,
	media = null,
	children,
	'data-flx': dataFlx,
}: OAuthStepFrameProps) {
	if (inPage) {
		return (
			<AuthStep media={media} single title={title} subtitle={subtitle} chip={chip} data-flx={dataFlx}>
				{children}
			</AuthStep>
		);
	}
	return (
		<div className={styles.page} data-flx={dataFlx}>
			<div className={styles.heroCard} data-flx={`${dataFlx}.hero-card`}>
				<div className={styles.heroCopy} data-flx={`${dataFlx}.hero-copy`}>
					<h1 className={styles.heroTitle} data-flx={`${dataFlx}.hero-title`}>
						{title}
					</h1>
					{subtitle === null ? null : (
						<p className={styles.heroDescription} data-flx={`${dataFlx}.hero-description`}>
							{subtitle}
						</p>
					)}
					{chip}
				</div>
			</div>
			{children}
		</div>
	);
}
