// SPDX-License-Identifier: AGPL-3.0-or-later

import {getOAuth2ScopeDescription, getOAuth2ScopeTitle} from '@app/features/app/constants/AppConstants';
import styles from '@app/features/auth/components/pages/OAuthAuthorizePage.module.css';
import {OAuthAuthorizeActionSection} from '@app/features/auth/components/pages/oauth_authorize_page/OAuthAuthorizeActions';
import type {
	AuthorizeParams,
	PublicAppData,
} from '@app/features/auth/components/pages/oauth_authorize_page/OAuthAuthorizePageShared';
import {OAuthAuthorizingAccount} from '@app/features/auth/components/pages/oauth_authorize_page/OAuthAuthorizingAccount';
import {OAuthStepFrame} from '@app/features/auth/components/pages/oauth_authorize_page/OAuthStepFrame';
import identityStyles from '@app/features/auth/flow/AuthResourceIdentity.module.css';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {getUserAvatarURL} from '@app/features/user/utils/AvatarUtils';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import clsx from 'clsx';
import type React from 'react';

const BOT_INVITE_NO_EXTERNAL_REDIRECT_DESCRIPTOR = msg({
	message: 'Bot invite (no external redirect)',
	comment: 'Short label in the authentication OAUTH scopes step. Keep the tone plain and specific.',
});
const BOT_SCOPE_JOINS_DESCRIPTOR = msg({
	message: '{appName} joins the community you pick next.',
	comment: 'Description of the bot scope row on the app consent screen. appName is the app name.',
});
const REQUIRED_DESCRIPTOR = msg({
	message: 'Required',
	comment: 'Short label in the authentication OAUTH scopes step. Keep the tone plain and specific.',
});

function appInitials(name: string): string {
	const words = name
		.trim()
		.split(/\s+/u)
		.filter((word) => word.length > 0);
	return words
		.slice(0, 2)
		.map((word) => Array.from(word)[0]?.toUpperCase() ?? '')
		.join('');
}

export function AppTile({app, label}: {app: PublicAppData | null; label: string}) {
	const avatar = app?.bot?.avatar ?? null;
	return (
		<span
			className={clsx(identityStyles.tileApp, identityStyles.tileAppCompact)}
			aria-hidden="true"
			data-flx="auth.o-auth-authorize-page.app-tile"
		>
			{app?.bot != null && avatar !== null ? (
				<img
					src={getUserAvatarURL({id: app.bot.id, avatar}, false, 128)}
					alt=""
					className={identityStyles.tileAppImage}
					data-flx="auth.o-auth-authorize-page.app-tile.image"
				/>
			) : (
				appInitials(label)
			)}
		</span>
	);
}

interface OAuthScopesStepProps {
	authParams: AuthorizeParams;
	botInviteWithoutRedirect: boolean;
	cannotSubmit: boolean;
	clientLabel: string;
	hasNextStep: boolean;
	hasPreviousStep: boolean;
	onAuthorize: () => void;
	onBack: () => void;
	onCancel: () => void;
	onNext: () => void;
	onToggleScope: (scope: string) => void;
	publicApp: PublicAppData | null;
	redirectHostname: string | null;
	scopes: ReadonlyArray<string>;
	scopesAdjusted: boolean;
	selectedScopes: ReadonlySet<string>;
	showInlineActions?: boolean;
	showAccount: boolean;
	isScopeLocked: (scope: string) => boolean;
	submitting: 'approve' | 'deny' | null;
}

export const OAuthScopesStep: React.FC<OAuthScopesStepProps> = ({
	authParams,
	botInviteWithoutRedirect,
	cannotSubmit,
	clientLabel,
	hasNextStep,
	hasPreviousStep,
	onAuthorize,
	onBack,
	onCancel,
	onNext,
	onToggleScope,
	publicApp,
	redirectHostname,
	scopes,
	scopesAdjusted,
	selectedScopes,
	showInlineActions = true,
	showAccount,
	isScopeLocked,
	submitting,
}) => {
	const {i18n} = useLingui();
	const showRedirectNotice = Boolean(redirectHostname && !hasNextStep);
	return (
		<OAuthStepFrame
			inPage={showInlineActions}
			media={
				<AppTile app={publicApp} label={clientLabel} data-flx="auth.oauth-authorize-page.o-auth-scopes-step.app-tile" />
			}
			title={<Trans>{clientLabel} wants to connect</Trans>}
			subtitle={
				<>
					<Trans>Review what this app is asking for before you continue.</Trans>
					{botInviteWithoutRedirect || authParams.guildId || authParams.channelId ? (
						<p className={styles.sectionDescription} data-flx="auth.o-auth-authorize-page.request-summary">
							{botInviteWithoutRedirect
								? i18n._(BOT_INVITE_NO_EXTERNAL_REDIRECT_DESCRIPTOR)
								: authParams.channelId || authParams.guildId}
						</p>
					) : null}
				</>
			}
			chip={
				showAccount ? (
					<OAuthAuthorizingAccount data-flx="auth.o-auth-authorize-page.scopes-step.authorizing-account" />
				) : null
			}
			data-flx="auth.o-auth-authorize-page.page--3"
		>
			<div className={styles.cardGrid} data-flx="auth.o-auth-authorize-page.card-grid">
				<div className={styles.panel} data-flx="auth.o-auth-authorize-page.panel">
					<div className={styles.sectionHeader} data-flx="auth.o-auth-authorize-page.section-header">
						<h3 className={styles.sectionTitle} data-flx="auth.o-auth-authorize-page.section-title">
							<Trans comment="Heading above the list of permissions on the app consent screen. clientLabel is the app name. Each row title below completes it as a noun phrase, such as Your profile or Your email address.">
								{clientLabel} wants access to
							</Trans>
						</h3>
						{scopes.some((scope) => !isScopeLocked(scope)) ? (
							<p className={styles.sectionDescription} data-flx="auth.o-auth-authorize-page.section-description">
								<Trans>You can turn any of these off.</Trans>
							</p>
						) : null}
					</div>
					<div className={styles.scopeList} data-flx="auth.o-auth-authorize-page.scope-list">
						{scopes.length === 0 ? (
							<div className={styles.emptyState} data-flx="auth.o-auth-authorize-page.empty-state">
								<Trans>No specific scopes requested.</Trans>
							</div>
						) : (
							scopes.map((scope) => {
								const locked = isScopeLocked(scope);
								return (
									<div key={scope} className={styles.scopeRow} data-flx="auth.o-auth-authorize-page.scope-row">
										<Switch
											value={selectedScopes.has(scope)}
											onChange={() => onToggleScope(scope)}
											disabled={locked}
											compact
											label={
												<div className={styles.scopeHeading} data-flx="auth.o-auth-authorize-page.scope-heading">
													<span className={styles.scopeName} data-flx="auth.o-auth-authorize-page.scope-name">
														{getOAuth2ScopeTitle(i18n, scope)}
													</span>
													{locked && (
														<span className={styles.scopeChip} data-flx="auth.o-auth-authorize-page.scope-chip">
															{i18n._(REQUIRED_DESCRIPTOR)}
														</span>
													)}
												</div>
											}
											description={
												<span
													className={styles.scopeDescription}
													data-flx="auth.o-auth-authorize-page.scope-description"
												>
													{scope === 'bot'
														? i18n._(BOT_SCOPE_JOINS_DESCRIPTOR, {appName: clientLabel})
														: (getOAuth2ScopeDescription(i18n, scope) ?? scope)}
												</span>
											}
											data-flx="auth.o-auth-authorize-page.switch.toggle-scope"
										/>
									</div>
								);
							})
						)}
					</div>
					{scopes.length > 0 && selectedScopes.size === 0 ? (
						<div className={styles.caution} data-flx="auth.o-auth-authorize-page.caution--no-scopes">
							<Trans>Turn on at least one scope to authorize this app.</Trans>
						</div>
					) : (
						scopesAdjusted && (
							<div className={styles.caution} data-flx="auth.o-auth-authorize-page.caution--2">
								<Trans>Turning off scopes may prevent the app from working correctly.</Trans>
							</div>
						)
					)}
				</div>
			</div>
			<OAuthAuthorizeActionSection
				authParams={authParams}
				redirectHostname={redirectHostname}
				showInlineActions={showInlineActions}
				showRedirectNotice={showRedirectNotice}
				hasPreviousStep={hasPreviousStep}
				hasNextStep={hasNextStep}
				authorizeDisabled={cannotSubmit}
				onAuthorize={onAuthorize}
				onBack={onBack}
				onCancel={onCancel}
				onNext={onNext}
				submitting={submitting}
				dataFlxPrefix="auth.o-auth-authorize-page.scopes-step"
				dividerDataFlx="auth.o-auth-authorize-page.section-divider--9"
				sectionDataFlx="auth.o-auth-authorize-page.action-section--2"
				redirectDataFlx="auth.o-auth-authorize-page.footer-text--2"
				redirectTooltipDataFlx="auth.o-auth-authorize-page.tooltip--3"
				redirectHostnameDataFlx="auth.o-auth-authorize-page.redirect-hostname"
				data-flx="auth.oauth-authorize-page.o-auth-scopes-step.o-auth-authorize-action-section"
			/>
		</OAuthStepFrame>
	);
};
