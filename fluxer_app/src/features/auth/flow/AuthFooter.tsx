// SPDX-License-Identifier: AGPL-3.0-or-later

import {ExternalLink} from '@app/features/app/components/shared/ExternalLink';
import type {RuntimeConfigSnapshot} from '@app/features/app/state/RuntimeConfigSnapshot';
import styles from '@app/features/auth/flow/AuthFooter.module.css';
import {authInstanceHost} from '@app/features/auth/flow/AuthInstanceHost';
import {getRegistrationLegalConsentConfig} from '@app/features/auth/flow/RegistrationLegalNotice';
import DeveloperOptions from '@app/features/devtools/state/DeveloperOptions';
import {useAppZoomPositionerSpacing} from '@app/features/ui/hooks/useAppRemScale';
import {usePortalHost} from '@app/features/ui/overlay/PortalHostContext';
import KeyboardMode from '@app/features/ui/state/KeyboardMode';
import {SELECT_INTERFACE_LANGUAGE_DESCRIPTOR} from '@app/features/user/components/modals/tabs/LanguageTab';
import * as LocaleUtils from '@app/features/user/utils/LocaleUtils';
import {flxElementClassName} from '@app/lib/react';
import {Select} from '@base-ui/react/select';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {CaretDownIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import {useMemo, useRef} from 'react';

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

const LANGUAGE_MENU_SIDE_OFFSET_PX = 4;
const LANGUAGE_MENU_COLLISION_PADDING_PX = 12;

const AuthLanguagePicker = observer(function AuthLanguagePicker() {
	const {i18n} = useLingui();
	const current = LocaleUtils.getCurrentOrDetectedLocale();
	const locales = LocaleUtils.getSortedLocales();
	const items = useMemo(() => locales.map((locale) => ({value: locale.code, label: locale.nativeName})), [locales]);
	const popupRef = useRef<HTMLDivElement | null>(null);
	const portalHost = usePortalHost();
	const spacing = useAppZoomPositionerSpacing(
		LANGUAGE_MENU_SIDE_OFFSET_PX,
		LANGUAGE_MENU_COLLISION_PADDING_PX,
		portalHost?.ownerDocument,
	);
	return (
		<Select.Root
			items={items}
			value={current}
			onValueChange={(code) => {
				if (code !== null) LocaleUtils.setLocalLocale(code);
			}}
			onOpenChange={(open) => {
				if (!open) return;
				window.requestAnimationFrame(() => {
					popupRef.current?.querySelector<HTMLElement>('[data-selected]')?.scrollIntoView({block: 'center'});
				});
			}}
			modal={false}
			data-flx="auth.flow.auth-footer.auth-language-picker.select-root"
		>
			<Select.Trigger
				className={styles.languageTrigger}
				aria-label={i18n._(SELECT_INTERFACE_LANGUAGE_DESCRIPTOR)}
				data-flx="auth.flow.auth-footer.language-trigger"
			>
				<Select.Value className={styles.languageValue} data-flx="auth.flow.auth-footer.language-value" />
				<Select.Icon className={styles.languageCaret} data-flx="auth.flow.auth-footer.language-caret">
					<CaretDownIcon weight="fill" aria-hidden data-flx="auth.flow.auth-footer.language-caret-icon" />
				</Select.Icon>
			</Select.Trigger>
			<Select.Portal container={portalHost ?? undefined} data-flx="auth.flow.auth-footer.language-portal">
				<Select.Positioner
					className={styles.languagePositioner}
					alignItemWithTrigger={false}
					side="top"
					align="start"
					sideOffset={spacing.sideOffset}
					collisionPadding={spacing.collisionPadding}
					data-flx="auth.flow.auth-footer.language-positioner"
				>
					<Select.Popup ref={popupRef} className={styles.languagePopup} data-flx="auth.flow.auth-footer.language-popup">
						<Select.List className={styles.languageList} data-flx="auth.flow.auth-footer.language-list">
							{locales.map((locale) => (
								<Select.Item
									key={locale.code}
									value={locale.code}
									className={styles.languageOption}
									lang={locale.code}
									data-flx="auth.flow.auth-footer.language-option"
								>
									<Select.ItemText dir="auto" data-flx="auth.flow.auth-footer.language-option-text">
										{locale.nativeName}
									</Select.ItemText>
								</Select.Item>
							))}
						</Select.List>
					</Select.Popup>
				</Select.Positioner>
			</Select.Portal>
		</Select.Root>
	);
});

export const AuthFooter = observer(function AuthFooter({
	snapshot,
	attached = false,
}: {
	readonly snapshot: RuntimeConfigSnapshot | null;
	readonly attached?: boolean;
}) {
	const {i18n} = useLingui();
	const legal = useMemo(() => (snapshot === null ? null : getRegistrationLegalConsentConfig(snapshot)), [snapshot]);
	const helpUrl =
		snapshot === null || DeveloperOptions.selfHostedModeOverride || snapshot.features.self_hosted
			? null
			: `${snapshot.marketingEndpoint}/help`;
	const instance = useMemo(() => (snapshot === null ? null : authInstanceHost(snapshot)), [snapshot]);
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
					<AuthLanguagePicker data-flx="auth.flow.auth-footer.auth-language-picker" />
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
