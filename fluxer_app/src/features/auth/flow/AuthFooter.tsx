// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import {ExternalLink} from '@app/features/app/components/shared/ExternalLink';
import type {RuntimeConfigSnapshot} from '@app/features/app/state/RuntimeConfigSnapshot';
import styles from '@app/features/auth/flow/AuthFooter.module.css';
import {authInstanceHost} from '@app/features/auth/flow/AuthInstanceHost';
import {getRegistrationLegalConsentConfig} from '@app/features/auth/flow/RegistrationLegalNotice';
import KeyboardMode from '@app/features/ui/state/KeyboardMode';
import {isMobileExperienceEnabled} from '@app/features/ui/utils/MobileExperience';
import {LanguageSelector} from '@app/features/user/components/modals/tabs/LanguageTab';
import * as LocaleUtils from '@app/features/user/utils/LocaleUtils';
import {flxElementClassName} from '@app/lib/react';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useMemo} from 'react';

const HELP_LINK_DESCRIPTOR = msg({
	message: 'Help',
	comment: 'Link in the footer of the sign-in screens to the help center.',
});
const PRIVACY_LINK_DESCRIPTOR = msg({
	message: 'Privacy',
	comment: 'Link in the footer of the sign-in screens to the privacy policy.',
});
const SERVER_DESCRIPTOR = msg({
	message: 'Server: {instanceHost}',
	comment:
		'Small text in the footer of the sign-in screens when signing in to a server other than the default one. instanceHost is its address, such as chat.example.com.',
});
const TERMS_LINK_DESCRIPTOR = msg({
	message: 'Terms',
	comment: 'Link in the footer of the sign-in screens to the terms of service.',
});

const LANGUAGE_MENU_MAX_HEIGHT = 320;
const LANGUAGE_MENU_MIN_WIDTH = 384;

export const AuthFooter = observer(function AuthFooter({
	snapshot,
	attached = false,
}: {
	readonly snapshot: RuntimeConfigSnapshot | null;
	readonly attached?: boolean;
}) {
	const {i18n} = useLingui();
	const legal = useMemo(() => (snapshot === null ? null : getRegistrationLegalConsentConfig(snapshot)), [snapshot]);
	const current = LocaleUtils.getCurrentOrDetectedLocale();
	const helpUrl = Routes.help();
	const instance = useMemo(() => (snapshot === null ? null : authInstanceHost(snapshot)), [snapshot]);
	const narrow = isMobileExperienceEnabled();
	return (
		<flx-auth-footer
			className={flxElementClassName(
				styles.footer,
				attached && styles.attached,
				KeyboardMode.keyboardModeEnabled && styles.keyboardMode,
			)}
			data-flx="auth.flow.auth-footer"
		>
			<div className={styles.start} data-flx="auth.flow.auth-footer.start">
				<div className={styles.language} data-flx="auth.flow.auth-footer.language">
					<LanguageSelector
						value={current}
						onChange={LocaleUtils.setLocalLocale}
						openMenuOnFocus={false}
						maxMenuHeight={LANGUAGE_MENU_MAX_HEIGHT}
						menuWidth={narrow ? 'trigger' : 'content'}
						menuMinWidth={narrow ? undefined : LANGUAGE_MENU_MIN_WIDTH}
						showFocusRing={false}
						className={styles.languageSelect}
						data-flx="auth.flow.auth-footer.language-select"
					/>
				</div>
				{instance === null || instance.official ? null : (
					<span className={styles.server} dir="auto" data-flx="auth.flow.auth-footer.server">
						{i18n._(SERVER_DESCRIPTOR, {instanceHost: instance.host})}
					</span>
				)}
			</div>
			<nav className={styles.links} data-flx="auth.flow.auth-footer.links">
				{helpUrl === null ? null : (
					<ExternalLink href={helpUrl} className={styles.link} data-flx="auth.flow.auth-footer.help">
						{i18n._(HELP_LINK_DESCRIPTOR)}
					</ExternalLink>
				)}
				{legal?.privacyUrl == null ? null : (
					<ExternalLink href={legal.privacyUrl} className={styles.link} data-flx="auth.flow.auth-footer.privacy">
						{i18n._(PRIVACY_LINK_DESCRIPTOR)}
					</ExternalLink>
				)}
				{legal?.termsUrl == null ? null : (
					<ExternalLink href={legal.termsUrl} className={styles.link} data-flx="auth.flow.auth-footer.terms">
						{i18n._(TERMS_LINK_DESCRIPTOR)}
					</ExternalLink>
				)}
			</nav>
		</flx-auth-footer>
	);
});
