// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import {usesUsernameSignIn} from '@app/features/app/utils/AccountIdentityFeatures';
import * as AccountEntryCommands from '@app/features/auth/commands/AccountEntryCommands';
import * as AuthenticationCommands from '@app/features/auth/commands/AuthenticationCommands';
import {AuthRegisterFormCore} from '@app/features/auth/flow/AuthRegisterFormCore';
import {inviteIdentity} from '@app/features/auth/flow/AuthResourceIdentity';
import {AuthRouterLink} from '@app/features/auth/flow/AuthRouterLink';
import {AuthRuntimeTargetGate} from '@app/features/auth/flow/AuthRuntimeTargetGate';
import {AuthSsoPanel, isSsoLoginEnforced, resolveAuthPanelSso} from '@app/features/auth/flow/AuthSsoPanel';
import {AuthStep, authStepStyles} from '@app/features/auth/flow/AuthStep';
import {
	InstantAccountForm,
	instantAccountErrors,
	NO_INSTANT_ACCOUNT_ERRORS,
} from '@app/features/auth/flow/InstantAccountForm';
import {offersInstantAccount} from '@app/features/auth/flow/identifier_first/IdentifierFirstState';
import {pendingApprovalMessage} from '@app/features/auth/flow/PendingApprovalMessage';
import {linkRegisterFields, readRegistrationUrlCode} from '@app/features/auth/flow/RegisterFormFields';
import {getRegistrationLegalConsentConfig} from '@app/features/auth/flow/RegistrationLegalNotice';
import {useAuthPresentation} from '@app/features/auth/flow/useAuthPresentation';
import {isAgeBlocked} from '@app/features/auth/state/AccountEntryStorage';
import {AuthCardVariant} from '@app/features/auth/state/AuthLayoutContext';
import {useAuthRuntimeTarget} from '@app/features/auth/state/AuthRuntimeTarget';
import {safeRedirectTarget} from '@app/features/auth/utils/SafeRedirect';
import {
	BACK_TO_SIGN_IN_DESCRIPTOR,
	CREATE_ACCOUNT_DESCRIPTOR,
	JOIN_COMMUNITY_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {
	InviteAuthPageState,
	InvitesPausedPanel,
	useInviteAuthPage,
} from '@app/features/invite/components/pages/InviteAuthPageState';
import {setPathQueryParams} from '@app/features/messaging/utils/MessagingUrlUtils';
import {useLocation, useParams} from '@app/features/platform/components/router/RouterReact';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useMemo, useState} from 'react';

interface InviteRegisterPageContentProps {
	readonly runtimeSnapshot: RuntimeConfigSnapshot;
}

interface InviteInstantAccountFormProps {
	readonly code: string;
	readonly registrationUrlCode: string | null;
	readonly runtimeSnapshot: RuntimeConfigSnapshot;
	readonly onAuthenticated: () => void;
}

function InviteInstantAccountForm({
	code,
	registrationUrlCode,
	runtimeSnapshot,
	onAuthenticated,
}: InviteInstantAccountFormProps) {
	const {i18n} = useLingui();
	const consentConfig = useMemo(() => getRegistrationLegalConsentConfig(runtimeSnapshot), [runtimeSnapshot]);
	const [submitting, setSubmitting] = useState(false);
	const [errors, setErrors] = useState(NO_INSTANT_ACCOUNT_ERRORS);
	const join = async (globalName: string) => {
		if (submitting) return;
		setSubmitting(true);
		setErrors(NO_INSTANT_ACCOUNT_ERRORS);
		try {
			const result = await AccountEntryCommands.createInstantAccount({
				globalName,
				consent: true,
				inviteCode: code,
				registrationUrlCode,
				snapshot: runtimeSnapshot,
			});
			if (result.type !== 'success') {
				setErrors({...NO_INSTANT_ACCOUNT_ERRORS, other: pendingApprovalMessage(i18n, runtimeSnapshot)});
				return;
			}
			await AuthenticationCommands.completeLogin(
				{...result.payload, runtimeSnapshot},
				{redirectPath: result.entry === null ? '/' : Routes.guildChannel(result.entry.guild_id)},
			);
			onAuthenticated();
		} catch (caught) {
			setErrors(instantAccountErrors(caught, i18n));
		} finally {
			setSubmitting(false);
		}
	};
	return (
		<InstantAccountForm
			initialName=""
			optionalName
			afterHeader
			consentConfig={consentConfig}
			submitting={submitting}
			errors={errors}
			submitLabel={i18n._(JOIN_COMMUNITY_DESCRIPTOR)}
			onEdit={() => setErrors(NO_INSTANT_ACCOUNT_ERRORS)}
			onSubmit={(globalName) => void join(globalName)}
			data-flx="invite.invite-register-page.instant-account-form"
		/>
	);
}

const InviteRegisterPageContent = observer(function InviteRegisterPageContent({
	runtimeSnapshot,
}: InviteRegisterPageContentProps) {
	const {i18n} = useLingui();
	const runtimeTarget = useAuthRuntimeTarget();
	const {code} = useParams() as {code: string};
	const location = useLocation();
	const params = useMemo(() => new URLSearchParams(location.search), [location.search]);
	const rawRedirect = params['get']('redirect_to');
	const safeRedirect = safeRedirectTarget(rawRedirect);
	const ssoRedirectPath = useMemo(() => {
		return setPathQueryParams(Routes.inviteRegister(code), {redirect_to: safeRedirect});
	}, [code, safeRedirect]);
	const loginPath = safeRedirect
		? setPathQueryParams(Routes.inviteLogin(code), {redirect_to: safeRedirect})
		: Routes.inviteLogin(code);

	useAuthPresentation({variant: AuthCardVariant.STANDARD});
	const {invite, loading, guildInvite, isGroupDM, isInvitesDisabled, isRaidDetected} = useInviteAuthPage(
		code,
		runtimeSnapshot,
	);
	if (!invite)
		return (
			<InviteAuthPageState
				loading={loading}
				prefix="invite.invite-register-page"
				data-flx="invite.invite-register-page.invite-register-page-content.invite-auth-page-state"
			/>
		);
	if (isInvitesDisabled && !isGroupDM)
		return (
			<InvitesPausedPanel
				code={code}
				guildInvite={guildInvite}
				isRaidDetected={isRaidDetected}
				prefix="invite.invite-register-page"
				data-flx="invite.invite-register-page.invite-register-page-content.invites-paused-panel"
			/>
		);

	const runtimeSso = resolveAuthPanelSso(runtimeSnapshot);
	if (isSsoLoginEnforced(runtimeSso)) {
		return (
			<AuthSsoPanel
				redirectPath={ssoRedirectPath}
				runtimeSnapshot={runtimeSnapshot}
				dataFlx="invite.invite-register-page.sso-panel"
				data-flx="invite.invite-register-page.auth-sso-panel"
			/>
		);
	}
	const identity = inviteIdentity(i18n, invite, code, false);
	const signInInstead = (
		<AuthRouterLink
			to={loginPath}
			className={authStepStyles.textButton}
			data-flx="invite.invite-register-page.sign-in-instead"
		>
			{i18n._(BACK_TO_SIGN_IN_DESCRIPTOR)}
		</AuthRouterLink>
	);
	const usernameSignIn = usesUsernameSignIn(runtimeSnapshot.features);
	const registrationUrlCode = readRegistrationUrlCode(params);
	const instantAccount =
		guildInvite !== null && offersInstantAccount(runtimeSnapshot.features, null) && !isAgeBlocked();
	if (instantAccount) {
		return (
			<AuthStep
				media={identity.media}
				eyebrow={identity.eyebrow}
				title={identity.title}
				subtitle={identity.meta}
				aside={identity.aside}
				foot={signInInstead}
				data-flx="invite.invite-register-page.instant-step"
			>
				<InviteInstantAccountForm
					code={code}
					registrationUrlCode={registrationUrlCode ?? null}
					runtimeSnapshot={runtimeSnapshot}
					onAuthenticated={runtimeTarget.reset}
					data-flx="invite.invite-register-page.invite-instant-account-form"
				/>
			</AuthStep>
		);
	}
	return (
		<AuthRegisterFormCore
			fields={linkRegisterFields(runtimeSnapshot, registrationUrlCode)}
			submitLabel={i18n._(CREATE_ACCOUNT_DESCRIPTOR)}
			redirectPath="/"
			offerRecoveryKit={usernameSignIn}
			inviteCode={code}
			runtimeSnapshot={runtimeSnapshot}
			onAuthenticated={runtimeTarget.reset}
			stepped
			identity={identity}
			firstStepSecondaryAction={signInInstead}
			data-flx="invite.invite-register-page.auth-minimal-register-form-core"
		/>
	);
});

const InviteRegisterPage = observer(() => (
	<AuthRuntimeTargetGate data-flx="invite.invite-register-page.runtime-target-gate">
		{(runtimeSnapshot) => (
			<InviteRegisterPageContent
				runtimeSnapshot={runtimeSnapshot}
				data-flx="invite.invite-register-page.invite-register-page-content"
			/>
		)}
	</AuthRuntimeTargetGate>
));

export default InviteRegisterPage;
