// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import {getActiveInstanceProductName} from '@app/features/app/state/ActiveInstanceProductName';
import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {CONTINUE_TO_APP_DESCRIPTOR} from '@app/features/auth/AuthMessageDescriptors';
import {AuthLoadingState} from '@app/features/auth/flow/AuthLoadingState';
import {guildInviteIdentity} from '@app/features/auth/flow/AuthResourceIdentity';
import {AuthResourceMissingStep} from '@app/features/auth/flow/AuthResourceMissingStep';
import {AuthActions, AuthCallout, AuthNote, AuthStep} from '@app/features/auth/flow/AuthStep';
import {useAuthLayoutContext} from '@app/features/auth/state/AuthLayoutContext';
import * as InviteCommands from '@app/features/invite/commands/InviteCommands';
import Invites from '@app/features/invite/state/Invites';
import {isGroupDmInvite, isGuildInvite} from '@app/features/invite/types/InviteTypes';
import {
	ACCEPT_INVITE_DESCRIPTOR,
	INVITE_NOT_FOUND_DESCRIPTION_DESCRIPTOR,
	INVITE_NOT_FOUND_TITLE_DESCRIPTOR,
	INVITES_PAUSED_ACCOUNT_ACTIONS_DESCRIPTOR,
	INVITES_PAUSED_DESCRIPTOR,
	RAID_INVITES_PAUSED_ACCOUNT_ACTIONS_DESCRIPTOR,
	RAID_INVITES_PAUSED_DESCRIPTOR,
} from '@app/features/invite/utils/InviteMessageDescriptors';
import {setPathQueryParams} from '@app/features/messaging/utils/MessagingUrlUtils';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import {instanceTargetFromSnapshot} from '@app/features/platform/transport/InstanceHTTP';
import {Button} from '@app/features/ui/button/Button';
import {getGuildSplashURL} from '@app/features/user/utils/AvatarUtils';
import {useFluxerDocumentTitle} from '@app/features/window/hooks/useFluxerDocumentTitle';
import {GuildFeatures, GuildSplashCardAlignment} from '@fluxer/constants/src/GuildConstants';
import type {GuildInvite} from '@fluxer/schema/src/domains/invite/InviteSchemas';
import {useLingui} from '@lingui/react/macro';
import {useEffect, useMemo} from 'react';

export function useInviteAuthPage(code: string, runtimeSnapshot: RuntimeConfigSnapshot) {
	const {i18n} = useLingui();
	const inviteTarget = useMemo(
		() => instanceTargetFromSnapshot(runtimeSnapshot),
		[runtimeSnapshot.apiCodeVersion, runtimeSnapshot.apiEndpoint],
	);
	useFluxerDocumentTitle(i18n._(ACCEPT_INVITE_DESCRIPTOR));
	const {setSplashUrl, setSplashCardAlignment} = useAuthLayoutContext();
	const inviteState = Invites.getInvite(code, inviteTarget);
	const inviteData = inviteState?.data ?? null;
	const guildInvite = inviteData && isGuildInvite(inviteData) ? inviteData : null;
	useEffect(() => {
		const currentInviteState = Invites.getInvite(code, inviteTarget);
		if (!currentInviteState && code) {
			void InviteCommands.fetchWithCoalescing(code, inviteTarget).catch(() => {});
		}
	}, [code, inviteTarget]);
	useEffect(() => {
		if (!guildInvite) {
			return;
		}
		const guild = guildInvite.guild;
		if (guild?.splash && guild.id) {
			const splashUrl = getGuildSplashURL({id: guild.id, splash: guild.splash}) ?? null;
			setSplashUrl(splashUrl);
		}
	}, [guildInvite?.guild?.splash, guildInvite?.guild?.id, setSplashUrl]);
	useEffect(() => {
		if (guildInvite) {
			setSplashCardAlignment(guildInvite.guild.splash_card_alignment ?? GuildSplashCardAlignment.CENTER);
		} else {
			setSplashCardAlignment(GuildSplashCardAlignment.CENTER);
		}
	}, [guildInvite?.guild?.splash_card_alignment, setSplashCardAlignment]);
	const isGroupDM = inviteData ? isGroupDmInvite(inviteData) : false;
	const guildFeatures = Array.from(guildInvite?.guild.features ?? []);
	const isInvitesDisabled = guildFeatures.includes(GuildFeatures.INVITES_DISABLED);
	const isRaidDetected = guildFeatures.includes(GuildFeatures.RAID_DETECTED);

	return {
		invite: inviteState?.error || inviteState?.loading ? null : inviteData,
		loading: !inviteState || inviteState.loading,
		guildInvite,
		isGroupDM,
		isInvitesDisabled,
		isRaidDetected,
	};
}
export function InviteAuthPageState({loading, prefix}: {loading: boolean; prefix: string}) {
	const {i18n} = useLingui();
	if (loading) return <AuthLoadingState data-flx={`${prefix}.auth-loading-state`} />;
	return (
		<AuthResourceMissingStep
			title={i18n._(INVITE_NOT_FOUND_TITLE_DESCRIPTOR)}
			text={i18n._(INVITE_NOT_FOUND_DESCRIPTION_DESCRIPTOR)}
			data-flx={`${prefix}.missing`}
		/>
	);
}
export function InvitesPausedPanel({
	code,
	guildInvite,
	isRaidDetected,
	preferLogin = false,
	prefix,
}: {
	code: string;
	guildInvite: GuildInvite | null;
	isRaidDetected: boolean;
	preferLogin?: boolean;
	prefix: string;
}) {
	const {i18n} = useLingui();
	const identity = guildInvite === null ? null : guildInviteIdentity(i18n, guildInvite, code, preferLogin);
	const pausedTitle = isRaidDetected
		? i18n._(RAID_INVITES_PAUSED_DESCRIPTOR, {productName: getActiveInstanceProductName()})
		: i18n._(INVITES_PAUSED_DESCRIPTOR);
	const pausedText = isRaidDetected
		? i18n._(RAID_INVITES_PAUSED_ACCOUNT_ACTIONS_DESCRIPTOR)
		: i18n._(INVITES_PAUSED_ACCOUNT_ACTIONS_DESCRIPTOR);
	return (
		<AuthStep
			media={identity?.media}
			eyebrow={identity?.eyebrow}
			title={identity?.title ?? pausedTitle}
			subtitle={identity?.meta}
			single
			data-flx={`${prefix}.paused`}
		>
			{identity === null ? (
				<AuthNote data-flx={`${prefix}.paused.text`}>{pausedText}</AuthNote>
			) : (
				<AuthCallout title={pausedTitle} data-flx={`${prefix}.paused.callout`}>
					{pausedText}
				</AuthCallout>
			)}
			<AuthActions
				primary={
					<Button
						onClick={() =>
							RouterUtils.transitionTo(setPathQueryParams(Routes.LOGIN, {redirect_to: Routes.inviteRegister(code)}))
						}
						data-flx={`${prefix}.paused.sign-in`}
					>
						{i18n._(CONTINUE_TO_APP_DESCRIPTOR, {productName: RuntimeConfig.productName})}
					</Button>
				}
				data-flx={`${prefix}.paused.actions`}
			/>
		</AuthStep>
	);
}
