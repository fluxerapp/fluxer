// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ApiContext} from '@app/api/ApiContext';
import type {SudoVerificationBody} from '@app/api/auth/services/SudoVerificationService';
import {requireSudoMode} from '@app/api/auth/services/SudoVerificationService';
import {
	createApplicationID,
	createChannelID,
	createGuildID,
	createRoleID,
	type GuildID,
	type UserID,
} from '@app/api/BrandedTypes';
import type {ChannelService} from '@app/api/channel/services/ChannelService';
import type {ThreadViewer} from '@app/api/experiment/ChannelThreadsGate';
import {selfAssignableRolesActive} from '@app/api/experiment/SelfAssignableRolesGate';
import type {GuildService} from '@app/api/guild/services/GuildService';
import {resolveProtectedBitActor, stripThreadPermissionBits} from '@app/api/guild/services/ThreadPermissionBits';
import {Logger} from '@app/api/Logger';
import type {RequestCache} from '@app/api/middleware/RequestCacheMiddleware';
import type {ApplicationService} from '@app/api/oauth/ApplicationService';
import type {BotAuthService} from '@app/api/oauth/BotAuthService';
import {
	findBotUser,
	mapApplicationToResponse,
	mapBotProfileToResponse,
	mapBotTokenResetResponse,
	mapBotUserToResponse,
} from '@app/api/oauth/OAuth2Mappers';
import {filterOAuth2Scopes, isOAuth2Scope, parseOAuth2Scope} from '@app/api/oauth/OAuth2ScopeUtils';
import type {OAuth2Service} from '@app/api/oauth/OAuth2Service';
import {accessTokenTtlSeconds} from '@app/api/oauth/OAuth2TokenConstants';
import type {ApplicationRepository} from '@app/api/oauth/repositories/ApplicationRepository';
import type {OAuth2TokenRepository} from '@app/api/oauth/repositories/OAuth2TokenRepository';
import {parseClientCredentials} from '@app/api/oauth/utils/ParseClientCredentials';
import {assertAccountNotLimited} from '@app/api/user/AccountLimit';
import {isSignInRefused} from '@app/api/user/UserHelpers';
import {mapUserToOAuthResponse, mapUserToPartialResponse} from '@app/api/user/UserMappers';
import {soundboardPermissionMask} from '@app/api/voice/soundboard/SoundboardSwitch';
import {canAuthorizeBotInvite, normalizeBotInvitePermissions} from '@fluxer/constants/src/BotPermissionUtils';
import {ALL_PERMISSIONS, Permissions} from '@fluxer/constants/src/ChannelConstants';
import {JoinSourceTypes} from '@fluxer/constants/src/GuildConstants';
import {THREAD_AWARE_ALL_PERMISSIONS, withImplicitThreadBits} from '@fluxer/constants/src/ThreadPermissionUtils';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {InvalidPermissionsIntegerError} from '@fluxer/errors/src/domains/core/InvalidPermissionsIntegerError';
import {InvalidPermissionsNegativeError} from '@fluxer/errors/src/domains/core/InvalidPermissionsNegativeError';
import {InvalidTokenError} from '@fluxer/errors/src/domains/core/InvalidTokenError';
import {MissingPermissionsError} from '@fluxer/errors/src/domains/core/MissingPermissionsError';
import {BannedFromGuildError} from '@fluxer/errors/src/domains/guild/BannedFromGuildError';
import {UnknownGuildMemberError} from '@fluxer/errors/src/domains/guild/UnknownGuildMemberError';
import {BotAlreadyInGuildError} from '@fluxer/errors/src/domains/oauth/BotAlreadyInGuildError';
import {BotUserNotFoundError} from '@fluxer/errors/src/domains/oauth/BotUserNotFoundError';
import {InvalidClientError} from '@fluxer/errors/src/domains/oauth/InvalidClientError';
import {InvalidGrantError} from '@fluxer/errors/src/domains/oauth/InvalidGrantError';
import {InvalidResponseTypeForNonBotError} from '@fluxer/errors/src/domains/oauth/InvalidResponseTypeForNonBotError';
import {InvalidScopeError} from '@fluxer/errors/src/domains/oauth/InvalidScopeError';
import {MissingClientSecretError} from '@fluxer/errors/src/domains/oauth/MissingClientSecretError';
import {NotABotApplicationError} from '@fluxer/errors/src/domains/oauth/NotABotApplicationError';
import {RedirectUriRequiredForNonBotError} from '@fluxer/errors/src/domains/oauth/RedirectUriRequiredForNonBotError';
import {UnknownApplicationError} from '@fluxer/errors/src/domains/oauth/UnknownApplicationError';
import type {
	ApplicationResponse,
	ApplicationsMeResponse,
	AuthorizeConsentRequest,
	BotTokenResetResponse,
	IntrospectRequestForm,
	OAuth2ConsentResponse,
	OAuth2IntrospectResponse,
	OAuth2MeResponse,
	OAuth2TokenResponse,
	OAuth2UserInfoResponse,
	RevokeRequestForm,
	TokenRequest,
} from '@fluxer/schema/src/domains/oauth/OAuthSchemas';
import type {Context} from 'hono';

const COMPAT_VERIFY_KEY_PLACEHOLDER = '0'.repeat(64);
const BOT_REINVITE_UNBAN_REASON = 'Re-added through bot authorization';

export class OAuth2RequestService {
	constructor(
		private readonly apiContext: ApiContext,
		private readonly oauth2Service: OAuth2Service,
		private readonly applicationRepository: ApplicationRepository,
		private readonly oauth2TokenRepository: OAuth2TokenRepository,
		private readonly botAuthService: BotAuthService,
		private readonly applicationService: ApplicationService,
		private readonly guildService: GuildService,
		private readonly channelService: ChannelService,
	) {}

	async tokenExchange(params: {form: TokenRequest; authorizationHeader?: string}): Promise<OAuth2TokenResponse> {
		try {
			const {form, authorizationHeader} = params;
			const hasAuthHeader = !!authorizationHeader;
			const isAuthorizationCodeRequest = form.grant_type === 'authorization_code';
			const isRefreshRequest = form.grant_type === 'refresh_token';
			Logger.debug(
				{
					grant_type: form.grant_type,
					client_id_present: form.client_id != null,
					redirect_uri_present: isAuthorizationCodeRequest ? form.redirect_uri != null : undefined,
					code_len: isAuthorizationCodeRequest ? form.code.length : undefined,
					refresh_token_len: isRefreshRequest ? form.refresh_token.length : undefined,
					auth_header_basic: hasAuthHeader && /^Basic\s+/i.test(authorizationHeader ?? ''),
				},
				'OAuth2 token request received',
			);
			if (form.grant_type === 'authorization_code') {
				const response = await this.oauth2Service.tokenExchange({
					headersAuthorization: authorizationHeader,
					grantType: 'authorization_code',
					code: form.code,
					redirectUri: form.redirect_uri,
					clientId: form.client_id ? form.client_id.toString() : undefined,
					clientSecret: form.client_secret,
					codeVerifier: form.code_verifier,
				});
				return this.requireTokenResponseFields(response);
			}
			const response = await this.oauth2Service.tokenExchange({
				headersAuthorization: authorizationHeader,
				grantType: 'refresh_token',
				refreshToken: form.refresh_token,
				clientId: form.client_id ? form.client_id.toString() : undefined,
				clientSecret: form.client_secret,
			});
			return this.requireTokenResponseFields(response);
		} catch (err: unknown) {
			if (err instanceof InvalidGrantError) {
				Logger.warn({error: (err as Error).message}, 'OAuth2 token request failed');
			}
			throw err;
		}
	}

	async userInfo(authorizationHeader: string | undefined): Promise<OAuth2UserInfoResponse> {
		const token = this.extractBearerToken(authorizationHeader ?? '');
		if (!token) {
			throw new InvalidTokenError();
		}
		return this.oauth2Service.userInfo(token);
	}

	private requireTokenResponseFields(response: {
		access_token: string;
		token_type: string;
		expires_in: number;
		scope?: string;
		refresh_token?: string;
	}): OAuth2TokenResponse {
		if (!response.scope) {
			throw new InvalidGrantError();
		}
		return {
			access_token: response.access_token,
			token_type: response.token_type,
			expires_in: response.expires_in,
			...(response.refresh_token ? {refresh_token: response.refresh_token} : {}),
			scope: response.scope,
		};
	}

	async revoke(params: {form: RevokeRequestForm; authorizationHeader?: string}): Promise<void> {
		const {clientId: clientIdStr, clientSecret: secret} = parseClientCredentials(
			params.authorizationHeader,
			params.form.client_id,
			params.form.client_secret,
		);
		if (!secret) {
			throw new MissingClientSecretError();
		}
		await this.oauth2Service.revoke(params.form.token, params.form.token_type_hint ?? undefined, {
			clientId: createApplicationID(BigInt(clientIdStr)),
			clientSecret: secret,
		});
	}

	async introspect(params: {
		form: IntrospectRequestForm;
		authorizationHeader?: string;
	}): Promise<OAuth2IntrospectResponse> {
		const {clientId: clientIdStr, clientSecret: secret} = parseClientCredentials(
			params.authorizationHeader,
			params.form.client_id,
			params.form.client_secret,
		);
		if (!secret) {
			throw new MissingClientSecretError();
		}
		const applicationId = createApplicationID(BigInt(clientIdStr));
		const application = await this.applicationRepository.getApplication(applicationId);
		if (!application) {
			throw new InvalidClientError();
		}
		if (!(await this.oauth2Service.clientSecretMatches(application, secret))) {
			throw new InvalidClientError();
		}
		return this.oauth2Service.introspect(params.form.token, applicationId);
	}

	async authorizeConsent(params: {
		body: AuthorizeConsentRequest;
		userId: UserID;
		clientFeatures: ReadonlySet<string>;
		viewer: ThreadViewer;
		requestCache: RequestCache;
	}): Promise<OAuth2ConsentResponse> {
		const scopeStr = params.body.scope;
		const scopeSet = new Set(parseOAuth2Scope(scopeStr));
		if (![...scopeSet].every(isOAuth2Scope)) {
			throw new InvalidScopeError();
		}
		const isBotOnly = scopeSet.size === 1 && scopeSet.has('bot');
		const responseType = params.body.response_type ?? (isBotOnly ? undefined : 'code');
		const guildId = params.body.guild_id ? createGuildID(params.body.guild_id) : null;
		const channelId = params.body.channel_id ? createChannelID(params.body.channel_id) : null;
		if (guildId && channelId) {
			throw InputValidationError.create('channel_id', 'channel_id cannot be used with guild_id');
		}
		if (scopeSet.has('bot') && (guildId || channelId)) {
			assertAccountNotLimited(await this.apiContext.services.users.findUniqueAssert(params.userId));
		}
		const botPermissionMask = guildId ? THREAD_AWARE_ALL_PERMISSIONS : ALL_PERMISSIONS;
		let requestedPermissions: bigint | null = null;
		if (params.body.permissions !== undefined) {
			try {
				requestedPermissions = BigInt(params.body.permissions);
			} catch {
				throw new InvalidPermissionsIntegerError();
			}
			if (requestedPermissions < 0) {
				throw new InvalidPermissionsNegativeError();
			}
			requestedPermissions = normalizeBotInvitePermissions(
				requestedPermissions,
				await soundboardPermissionMask(botPermissionMask),
			);
			if (guildId && botPermissionMask !== ALL_PERMISSIONS) {
				const actor = await resolveProtectedBitActor({
					guildId,
					userId: params.userId,
					clientFeatures: params.clientFeatures,
					viewer: params.viewer,
					isBot: async () => false,
				});
				if (!actor.threadBits?.writer) requestedPermissions = stripThreadPermissionBits(requestedPermissions);
			}
		}
		if (!isBotOnly && responseType !== 'code') {
			throw new InvalidResponseTypeForNonBotError();
		}
		if (!isBotOnly && !params.body.redirect_uri) {
			throw new RedirectUriRequiredForNonBotError();
		}
		const {redirectTo} = await this.oauth2Service.authorizeAndConsent({
			clientId: params.body.client_id.toString(),
			redirectUri: params.body.redirect_uri,
			scope: params.body.scope,
			state: params.body.state ?? undefined,
			codeChallenge: params.body.code_challenge,
			codeChallengeMethod: params.body.code_challenge_method,
			userId: params.userId,
		});
		const authCode = (() => {
			try {
				const url = new URL(redirectTo);
				return url.searchParams.get('code');
			} catch {
				return null;
			}
		})();
		if (scopeSet.has('bot') && (guildId || channelId)) {
			try {
				const applicationId = createApplicationID(BigInt(params.body.client_id));
				const application = await this.applicationRepository.getApplication(applicationId);
				if (!application?.botUserId) {
					throw new NotABotApplicationError();
				}
				const botUserId = application.botUserId;
				if (guildId) {
					const userPermissions = await this.apiContext.services.gateway.getUserPermissions({
						guildId,
						userId: params.userId,
					});
					if (
						!canAuthorizeBotInvite({
							userPermissions:
								botPermissionMask === ALL_PERMISSIONS ? userPermissions : withImplicitThreadBits(userPermissions),
							requestedPermissions,
							mask: botPermissionMask,
						})
					) {
						throw new MissingPermissionsError();
					}
					try {
						await this.guildService.members.getMember({
							userId: params.userId,
							targetId: botUserId,
							guildId,
							requestCache: params.requestCache,
						});
						throw new BotAlreadyInGuildError();
					} catch (err) {
						if (!(err instanceof UnknownGuildMemberError)) {
							throw err;
						}
					}
					const botRoleGuild =
						requestedPermissions && requestedPermissions > 0n
							? await this.guildService.roles.assertRoleCapacity({guildId, initiatorId: params.userId})
							: null;
					await this.guildService.roles.deleteManagedRolesForBot({guildId, botUserId, actorId: params.userId});
					await this.liftBotBanForInviter({guildId, botUserId, inviterId: params.userId, userPermissions});
					await this.guildService.members.addUserToGuild({
						userId: botUserId,
						guildId,
						skipGuildLimitCheck: true,
						skipAccountLimitCheck: true,
						joinSourceType: JoinSourceTypes.BOT_INVITE,
						inviterId: params.userId,
						requestCache: params.requestCache,
						initiatorId: params.userId,
					});
					if (botRoleGuild && requestedPermissions) {
						const managed = await selfAssignableRolesActive(
							await this.apiContext.services.users.findUniqueAssert(params.userId),
							botRoleGuild.features,
						);
						const role = await this.guildService.roles.systemCreateRole({
							initiatorId: params.userId,
							guildId,
							data: {
								name: application.name,
								color: 0,
								permissions: requestedPermissions,
							},
							managedBotId: managed ? botUserId : null,
						});
						await this.guildService.members.systemAddMemberRole({
							targetId: botUserId,
							guildId,
							roleId: createRoleID(BigInt(role.id)),
							initiatorId: params.userId,
							requestCache: params.requestCache,
							allowManaged: true,
						});
					}
				} else if (channelId) {
					await this.channelService.groupDms.addBotRecipientToChannel({
						userId: params.userId,
						channelId,
						botUserId,
						requestCache: params.requestCache,
					});
				}
			} catch (err) {
				if (authCode) {
					await this.oauth2TokenRepository.consumeAuthorizationCode(
						authCode,
						createApplicationID(BigInt(params.body.client_id)),
					);
				}
				throw err;
			}
		}
		Logger.info(
			{clientId: params.body.client_id.toString(), userId: params.userId.toString()},
			'OAuth2 consent: returning redirect URL',
		);
		return {redirect_to: redirectTo};
	}

	private async liftBotBanForInviter(params: {
		guildId: GuildID;
		botUserId: UserID;
		inviterId: UserID;
		userPermissions: bigint;
	}): Promise<void> {
		const {guildId, botUserId, inviterId, userPermissions} = params;
		if (!(await this.guildService.moderation.isUserBanned({guildId, userId: botUserId}))) return;
		if ((userPermissions & (Permissions.ADMINISTRATOR | Permissions.BAN_MEMBERS)) === 0n) {
			throw new BannedFromGuildError();
		}
		await this.guildService.moderation.unbanMember(
			{userId: inviterId, targetId: botUserId, guildId},
			BOT_REINVITE_UNBAN_REASON,
		);
	}

	async getMe(authorizationHeader: string | undefined): Promise<OAuth2MeResponse> {
		const token = this.extractBearerToken(authorizationHeader ?? '');
		if (!token) {
			throw new InvalidTokenError();
		}
		try {
			const tokenData = await this.oauth2TokenRepository.getAccessToken(token);
			if (!tokenData) {
				throw new InvalidTokenError();
			}
			const application = await this.applicationRepository.getApplication(tokenData.applicationId);
			if (!application) {
				throw new InvalidTokenError();
			}
			const scopes = filterOAuth2Scopes(tokenData.scope);
			const expiresAt = new Date(tokenData.createdAt.getTime() + accessTokenTtlSeconds(tokenData.applicationId) * 1000);
			const botUser = await findBotUser(this.apiContext.services.users, application);
			const bot = botUser ? mapBotProfileToResponse(botUser) : null;
			const response: OAuth2MeResponse = {
				application: {
					id: application.applicationId.toString(),
					name: application.name,
					icon: bot?.avatar ?? null,
					description: bot?.bio ?? null,
					bot_public: application.botIsPublic,
					bot_require_code_grant: application.botRequireCodeGrant,
				},
				scopes,
				expires: expiresAt.toISOString(),
			};
			const user = await this.apiContext.services.users.findUnique(tokenData.userId);
			if (user && isSignInRefused(user)) {
				throw new InvalidTokenError();
			}
			if (user && tokenData.scope.has('identify')) {
				response.user = mapUserToOAuthResponse(user, {includeEmail: tokenData.scope.has('email')});
			}
			return response;
		} catch (err) {
			if (err instanceof InvalidTokenError) {
				throw err;
			}
			throw new InvalidTokenError();
		}
	}

	async getApplicationPublic(applicationId: bigint, requestingUserId?: UserID) {
		const application = await this.applicationRepository.getApplication(createApplicationID(applicationId));
		if (!application) {
			throw new UnknownApplicationError();
		}
		const botUser = await findBotUser(this.apiContext.services.users, application);
		const requestingUser = requestingUserId ? await this.apiContext.services.users.findUnique(requestingUserId) : null;
		const scopes: Array<string> = [];
		if (application.botUserId !== null) {
			scopes.push('bot');
		}
		const isOwner = requestingUserId !== undefined && requestingUserId === application.ownerUserId;
		const bot = botUser ? mapBotProfileToResponse(botUser) : null;
		return {
			id: application.applicationId.toString(),
			name: application.name,
			icon: bot?.avatar ?? null,
			description: bot?.bio ?? null,
			redirect_uris: Array.from(application.oauth2RedirectUris),
			scopes,
			bot_public: application.botIsPublic || isOwner,
			bot,
			current_user: requestingUser ? mapUserToPartialResponse(requestingUser) : null,
		};
	}

	async getApplicationsMe(authorizationHeader: string | undefined): Promise<ApplicationsMeResponse> {
		const botToken = this.extractBotToken(authorizationHeader ?? '');
		if (!botToken) {
			throw new InvalidTokenError();
		}
		const botUserId = await this.botAuthService.validateBotToken(botToken);
		if (!botUserId) {
			throw new InvalidTokenError();
		}
		const [appIdStr] = botToken.split('.');
		if (!appIdStr) {
			throw new InvalidTokenError();
		}
		const application = await this.applicationRepository.getApplication(createApplicationID(BigInt(appIdStr)));
		if (!application) {
			throw new InvalidTokenError();
		}
		const owner = await this.apiContext.services.users.findUnique(application.ownerUserId);
		if (!owner) {
			throw new InvalidTokenError();
		}
		const botUser = await findBotUser(this.apiContext.services.users, application);
		const response: ApplicationsMeResponse = {
			id: application.applicationId.toString(),
			name: application.name,
			icon: botUser?.avatarHash ?? null,
			description: botUser?.bio ?? null,
			bot_public: application.botIsPublic,
			bot_require_code_grant: application.botRequireCodeGrant,
			verify_key: COMPAT_VERIFY_KEY_PLACEHOLDER,
			owner: mapUserToPartialResponse(owner),
			redirect_uris: Array.from(application.oauth2RedirectUris),
		};
		if (botUser) {
			response.bot = mapBotUserToResponse(botUser);
		}
		return response;
	}

	async resetBotToken(params: {
		ctx: Context;
		userId: UserID;
		body: SudoVerificationBody;
		applicationId: bigint;
	}): Promise<BotTokenResetResponse> {
		await requireSudoMode(params.ctx, params.ctx.get('user'), params.body);
		const {token} = await this.applicationService.rotateBotToken(
			params.userId,
			createApplicationID(params.applicationId),
		);
		const application = await this.applicationRepository.getApplication(createApplicationID(params.applicationId));
		if (!application?.botUserId) {
			throw new BotUserNotFoundError();
		}
		const botUser = await this.apiContext.services.users.findUnique(application.botUserId);
		if (!botUser) {
			throw new BotUserNotFoundError();
		}
		return mapBotTokenResetResponse(botUser, token);
	}

	async resetClientSecret(params: {
		ctx: Context;
		userId: UserID;
		body: SudoVerificationBody;
		applicationId: bigint;
	}): Promise<ApplicationResponse> {
		await requireSudoMode(params.ctx, params.ctx.get('user'), params.body);
		const {clientSecret} = await this.applicationService.rotateClientSecret(
			params.userId,
			createApplicationID(params.applicationId),
		);
		const application = await this.applicationRepository.getApplication(createApplicationID(params.applicationId));
		if (!application) {
			throw new UnknownApplicationError();
		}
		return mapApplicationToResponse(application, {clientSecret});
	}

	async listAuthorizations(userId: UserID) {
		const refreshTokens = await this.oauth2TokenRepository.listRefreshTokensForUser(userId);
		const appMap = new Map<
			string,
			{
				applicationId: string;
				scopes: Set<string>;
				createdAt: Date;
				application: {
					id: string;
					name: string;
					icon: string | null;
					description: string | null;
					bot_public: boolean;
				};
			}
		>();
		for (const token of refreshTokens) {
			const appIdStr = token.applicationId.toString();
			const existing = appMap.get(appIdStr);
			if (existing) {
				for (const scope of token.scope) {
					existing.scopes.add(scope);
				}
				if (token.createdAt < existing.createdAt) {
					existing.createdAt = token.createdAt;
				}
			} else {
				const application = await this.applicationRepository.getApplication(token.applicationId);
				if (application) {
					const nonBotScopes = new Set(filterOAuth2Scopes(token.scope).filter((s) => s !== 'bot'));
					if (nonBotScopes.size > 0) {
						const botUser = await findBotUser(this.apiContext.services.users, application);
						const bot = botUser ? mapBotProfileToResponse(botUser) : null;
						appMap.set(appIdStr, {
							applicationId: appIdStr,
							scopes: nonBotScopes,
							createdAt: token.createdAt,
							application: {
								id: application.applicationId.toString(),
								name: application.name,
								icon: bot?.avatar ?? null,
								description: bot?.bio ?? null,
								bot_public: application.botIsPublic,
							},
						});
					}
				}
			}
		}
		return Array.from(appMap.values()).map((entry) => ({
			application: entry.application,
			scopes: Array.from(entry.scopes),
			authorized_at: entry.createdAt.toISOString(),
		}));
	}

	async deleteAuthorization(userId: UserID, applicationId: bigint): Promise<void> {
		const application = await this.applicationRepository.getApplication(createApplicationID(applicationId));
		if (!application) {
			throw new UnknownApplicationError();
		}
		await this.oauth2TokenRepository.deleteAllTokensForUserAndApplication(userId, createApplicationID(applicationId));
	}

	async deleteAuthorizations(userId: UserID, applicationIds: Array<bigint>): Promise<void> {
		const uniqueApplicationIds = [...new Set(applicationIds.map((applicationId) => applicationId.toString()))].map(
			(id) => createApplicationID(BigInt(id)),
		);
		for (const applicationId of uniqueApplicationIds) {
			const application = await this.applicationRepository.getApplication(applicationId);
			if (!application) {
				throw new UnknownApplicationError();
			}
		}
		await Promise.all(
			uniqueApplicationIds.map((applicationId) =>
				this.oauth2TokenRepository.deleteAllTokensForUserAndApplication(userId, applicationId),
			),
		);
	}

	private extractBearerToken(authHeader: string): string | null {
		const match = /^Bearer\s+(.+)$/.exec(authHeader);
		return match ? match[1] : null;
	}

	private extractBotToken(authHeader: string): string | null {
		const match = /^Bot\s+(.+)$/i.exec(authHeader);
		return match ? match[1] : null;
	}
}
