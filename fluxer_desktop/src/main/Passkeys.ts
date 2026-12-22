// SPDX-License-Identifier: AGPL-3.0-or-later

import {createRequire} from 'node:module';
import {createChildLogger} from '@electron/common/Logger';
import {getDesktopLocalAppProtocol} from '@electron/main/LocalAppProtocol';
import {httpOriginSource} from '@electron/main/LocalAppRuntimePlans';
import {isLocalAppURL} from '@electron/main/LocalAppURL';
import {webAuthnErrorName} from '@electron/main/PasskeyNativeErrors';
import {isTabsModeActive, tabsBindingFor} from '@electron/main/TabsViewLookup';
import {isOfficialInstanceHost} from '@fluxer/instance_bootstrap/src/OfficialInstance';
import type {
	create as nativeCreateFn,
	get as nativeGetFn,
	isSupported as nativeIsSupportedFn,
	PublicKeyCredential,
	PublicKeyCredentialCreationOptions,
	PublicKeyCredentialDescriptor,
	PublicKeyCredentialRequestOptions,
	WebAuthnBackendInfo,
} from '@fluxer/webauthn';
import type {
	AuthenticationExtensionsClientOutputs,
	AuthenticationResponseJSON,
	AuthenticatorAssertionResponseJSON,
	AuthenticatorAttestationResponseJSON,
	PublicKeyCredentialCreationOptionsJSON,
	PublicKeyCredentialDescriptorJSON,
	PublicKeyCredentialRequestOptionsJSON,
	RegistrationResponseJSON,
} from '@simplewebauthn/browser';
import type {IpcMainInvokeEvent} from 'electron';
import {app, BrowserWindow, ipcMain} from 'electron';

const logger = createChildLogger('Passkeys');
const requireModule = createRequire(import.meta.url);
const emptyExtensions: AuthenticationExtensionsClientOutputs = {};
const base64UrlToBuffer = (value: string): Buffer => {
	const normalized = value.replace(/-/g, '+').replace(/_/g, '/');
	const padLength = (4 - (normalized.length % 4)) % 4;
	return Buffer.from(`${normalized}${'='.repeat(padLength)}`, 'base64');
};
const bufferToBase64Url = (value: Buffer): string =>
	value.toString('base64').replace(/\+/g, '-').replace(/\//g, '_').replace(/=+$/, '');

type NativeCreationOptionsWithoutOrigin = Omit<PublicKeyCredentialCreationOptions, 'origin'>;
type NativeRequestOptionsWithoutOrigin = Omit<PublicKeyCredentialRequestOptions, 'origin'>;

const convertDescriptorList = (
	list?: Array<PublicKeyCredentialDescriptorJSON>,
): Array<PublicKeyCredentialDescriptor> | undefined =>
	list?.map((descriptor) => ({
		id: base64UrlToBuffer(descriptor.id),
		type: 'public-key',
		transports: descriptor.transports,
	}));
const convertRequestOptions = (options: PublicKeyCredentialRequestOptionsJSON): NativeRequestOptionsWithoutOrigin => ({
	allowCredentials: convertDescriptorList(options.allowCredentials),
	challenge: base64UrlToBuffer(options.challenge),
	extensions: options.extensions,
	rpId: options.rpId,
	timeout: options.timeout,
	userVerification: options.userVerification,
});
const convertCreationOptions = (
	options: PublicKeyCredentialCreationOptionsJSON,
): NativeCreationOptionsWithoutOrigin => ({
	attestation: options.attestation,
	authenticatorSelection: options.authenticatorSelection,
	challenge: base64UrlToBuffer(options.challenge),
	excludeCredentials: convertDescriptorList(options.excludeCredentials),
	extensions: options.extensions,
	pubKeyCredParams: options.pubKeyCredParams,
	rp: options.rp,
	timeout: options.timeout,
	user: {...options.user, id: base64UrlToBuffer(options.user.id)},
});

function parseCredentialResponse<T>(credential: PublicKeyCredential): T {
	const payload = credential.response.toString('utf-8');
	if (!payload) {
		throw new Error('Passkey response payload is empty');
	}
	try {
		return JSON.parse(payload) as T;
	} catch (error) {
		throw new Error(
			`Failed to parse passkey response payload: ${error instanceof Error ? error.message : 'unknown error'}`,
		);
	}
}

const normalizeAuthenticatorAttachment = (
	attachment: string | null | undefined,
): AuthenticatorAttachment | undefined => (attachment == null ? undefined : (attachment as AuthenticatorAttachment));
const buildAuthenticationResponse = (credential: PublicKeyCredential): AuthenticationResponseJSON => ({
	id: bufferToBase64Url(credential.rawId),
	rawId: bufferToBase64Url(credential.rawId),
	response: parseCredentialResponse<AuthenticatorAssertionResponseJSON>(credential),
	clientExtensionResults: emptyExtensions,
	type: 'public-key',
	authenticatorAttachment: normalizeAuthenticatorAttachment(credential.authenticatorAttachment),
});
const buildRegistrationResponse = (credential: PublicKeyCredential): RegistrationResponseJSON => ({
	id: bufferToBase64Url(credential.rawId),
	rawId: bufferToBase64Url(credential.rawId),
	response: parseCredentialResponse<AuthenticatorAttestationResponseJSON>(credential),
	clientExtensionResults: emptyExtensions,
	type: 'public-key',
	authenticatorAttachment: normalizeAuthenticatorAttachment(credential.authenticatorAttachment),
});

interface PasskeyCeremonyContext {
	origin?: string;
	windowHandle?: Buffer;
	pin?: string;
}

interface PasskeyRequestContext {
	pin?: string;
	instanceKey?: string;
}

const MAX_PIN_LENGTH = 63;
const MAX_INSTANCE_KEY_LENGTH = 2048;

const sanitizeInstanceKey = (context: PasskeyRequestContext | undefined): string | null => {
	const instanceKey = context?.instanceKey;
	if (typeof instanceKey !== 'string' || instanceKey.length === 0 || instanceKey.length > MAX_INSTANCE_KEY_LENGTH) {
		return null;
	}
	return instanceKey;
};

const sanitizePin = (context: PasskeyRequestContext | undefined): string | undefined => {
	const pin = context?.pin;
	if (typeof pin !== 'string' || pin.length === 0 || Buffer.byteLength(pin, 'utf-8') > MAX_PIN_LENGTH) {
		return undefined;
	}
	return pin;
};

interface PasskeyProvider {
	isSupported: () => Promise<boolean>;
	supportsPhonePasskeys: () => boolean;
	cancel: () => void;
	authenticate: (
		options: PublicKeyCredentialRequestOptionsJSON,
		context: PasskeyCeremonyContext,
	) => Promise<AuthenticationResponseJSON>;
	register: (
		options: PublicKeyCredentialCreationOptionsJSON,
		context: PasskeyCeremonyContext,
	) => Promise<RegistrationResponseJSON>;
}

interface NativeWebAuthnAddon {
	cancel?: () => void;
	create: typeof nativeCreateFn;
	get: typeof nativeGetFn;
	getBackendInfo?: () => WebAuthnBackendInfo;
	isSupported: typeof nativeIsSupportedFn;
}

const WINDOWS_HYBRID_API_VERSION = 7;

const backendSupportsPhonePasskeys = (info: WebAuthnBackendInfo | undefined): boolean => {
	if (info?.backend === 'macos-authenticationservices') {
		return true;
	}
	return info?.backend === 'windows-webauthn' && info.apiVersion >= WINDOWS_HYBRID_API_VERSION;
};

class UntrustedPasskeyCeremonyOriginError extends Error {
	public constructor(webAppOrigin: string, apiOrigin: string) {
		super(`Instance web app origin ${webAppOrigin} is not served by its API origin ${apiOrigin}`);
		this.name = 'UntrustedPasskeyCeremonyOriginError';
	}
}

const requireOrigin = (origin: string | undefined): string => {
	if (!origin) {
		throw new Error('Passkey operation requires a browser frame origin.');
	}
	return origin;
};

const isRpIdAllowedForOrigin = (rpId: string, origin: string): boolean => {
	const hostname = new URL(origin).hostname.toLowerCase();
	const normalizedRpId = rpId.toLowerCase();
	if (hostname === normalizedRpId) {
		return true;
	}
	if (normalizedRpId.includes('.') && hostname.endsWith(`.${normalizedRpId}`)) {
		return true;
	}
	return isOfficialInstanceHost(origin) && isOfficialInstanceHost(`https://${normalizedRpId}`);
};

const requireOriginForRpId = (origin: string | undefined, rpId: string | undefined): string => {
	const ceremonyOrigin = requireOrigin(origin);
	if (rpId && !isRpIdAllowedForOrigin(rpId, ceremonyOrigin)) {
		throw new Error(`Relying party ID ${rpId} is not valid for origin ${ceremonyOrigin}`);
	}
	return ceremonyOrigin;
};

let backendInfo: WebAuthnBackendInfo | undefined;

function loadFluxerWebAuthnAddon(): NativeWebAuthnAddon | null {
	try {
		const addon = requireModule('@fluxer/webauthn') as NativeWebAuthnAddon;
		backendInfo = addon.getBackendInfo?.();
		logger.info('@fluxer/webauthn initialized', backendInfo);
		return addon;
	} catch (error) {
		logger.warn(`@fluxer/webauthn failed to initialize on ${process.platform}/${process.arch}.`, error);
		return null;
	}
}

function createFailedNativePasskeyProvider(): PasskeyProvider {
	const failed = (): never => {
		throw new Error(`Passkey native backend failed to initialize on ${process.platform}/${process.arch}.`);
	};
	return {
		isSupported: async () => false,
		supportsPhonePasskeys: () => false,
		cancel: () => {},
		authenticate: async () => failed(),
		register: async () => failed(),
	};
}

function createNativePasskeyProviderForAddon(addon: NativeWebAuthnAddon, includeOrigin = false): PasskeyProvider {
	return {
		isSupported: addon.isSupported,
		supportsPhonePasskeys: () => backendSupportsPhonePasskeys(backendInfo),
		cancel: () => addon.cancel?.(),
		authenticate: async (options, context) => {
			const requestOptions = convertRequestOptions(options);
			const credential = await addon.get({
				...requestOptions,
				origin: includeOrigin ? requireOriginForRpId(context.origin, options.rpId) : '',
				windowHandle: context.windowHandle,
				pin: context.pin,
			});
			return buildAuthenticationResponse(credential);
		},
		register: async (options, context) => {
			const creationOptions = convertCreationOptions(options);
			const credential = await addon.create({
				...creationOptions,
				origin: includeOrigin ? requireOriginForRpId(context.origin, options.rp?.id) : '',
				windowHandle: context.windowHandle,
				pin: context.pin,
			});
			return buildRegistrationResponse(credential);
		},
	};
}

function createNativePasskeyProvider(): PasskeyProvider {
	const fluxerAddon = loadFluxerWebAuthnAddon();
	if (!fluxerAddon) {
		return createFailedNativePasskeyProvider();
	}
	return createNativePasskeyProviderForAddon(fluxerAddon, true);
}

function createPasskeyProvider(): PasskeyProvider {
	return createNativePasskeyProvider();
}

let passkeyProvider: PasskeyProvider | null = null;

function getPasskeyProvider(): PasskeyProvider {
	passkeyProvider ??= createPasskeyProvider();
	return passkeyProvider;
}

const sharesInstanceSite = (webAppOrigin: string, apiOrigin: string): boolean => {
	if (new URL(webAppOrigin).hostname === new URL(apiOrigin).hostname) {
		return true;
	}
	return isOfficialInstanceHost(webAppOrigin) && isOfficialInstanceHost(apiOrigin);
};

class PasskeyInstanceBindingError extends Error {
	public constructor() {
		super('Passkey ceremonies are only allowed for the instance this view is bound to');
		this.name = 'PasskeyInstanceBindingError';
	}
}

const ceremonyInstanceKey = (event: IpcMainInvokeEvent, requested: string | null): string | null => {
	if (!isTabsModeActive()) {
		return requested;
	}
	const binding = tabsBindingFor(event.sender);
	if (binding === null || binding.instanceKey === null) {
		throw new PasskeyInstanceBindingError();
	}
	if (requested !== null && requested !== binding.instanceKey) {
		throw new PasskeyInstanceBindingError();
	}
	return binding.instanceKey;
};

const instanceWebAppOrigin = (instanceKey: string | null): string | null => {
	const protocol = getDesktopLocalAppProtocol();
	const plan = instanceKey == null ? protocol.getActivePlan() : protocol.findPlanForRoute(instanceKey);
	const endpoints = plan?.endpoints;
	if (endpoints == null) {
		return null;
	}
	const webAppOrigin = httpOriginSource(endpoints.webAppEndpoint);
	const apiOrigin = httpOriginSource(endpoints.apiEndpoint);
	if (webAppOrigin == null || apiOrigin == null) {
		return null;
	}
	if (!sharesInstanceSite(webAppOrigin, apiOrigin)) {
		throw new UntrustedPasskeyCeremonyOriginError(webAppOrigin, apiOrigin);
	}
	return webAppOrigin;
};

const eventOrigin = (event: IpcMainInvokeEvent, instanceKey: string | null): string | undefined => {
	const frameUrl = event.senderFrame?.url || event.sender.getURL();
	const origin = isLocalAppURL(frameUrl)
		? instanceWebAppOrigin(ceremonyInstanceKey(event, instanceKey))
		: httpOriginSource(frameUrl);
	return origin ?? undefined;
};

const eventWindowHandle = (event: IpcMainInvokeEvent): Buffer | undefined => {
	const window = BrowserWindow.fromWebContents(event.sender) ?? BrowserWindow.getFocusedWindow();
	try {
		return window?.getNativeWindowHandle();
	} catch {
		return undefined;
	}
};

const eventCeremonyContext = (
	event: IpcMainInvokeEvent,
	requestContext: PasskeyRequestContext | undefined,
): PasskeyCeremonyContext => ({
	origin: eventOrigin(event, sanitizeInstanceKey(requestContext)),
	windowHandle: eventWindowHandle(event),
	pin: sanitizePin(requestContext),
});

async function runPasskeyCeremony<T>(
	event: IpcMainInvokeEvent,
	kind: 'authenticate' | 'register',
	ceremony: () => Promise<T>,
): Promise<T> {
	const cancelOnDestroyed = (): void => getPasskeyProvider().cancel();
	event.sender.once('destroyed', cancelOnDestroyed);
	try {
		return await ceremony();
	} catch (error) {
		const name = error instanceof Error ? webAuthnErrorName(error.message) : null;
		if (name !== null) {
			(error as Error).name = name;
		}
		logger.warn(`Passkey ${kind} failed`, {
			name: error instanceof Error ? error.name : null,
			message: error instanceof Error ? error.message : String(error),
			backend: backendInfo?.backend,
			apiVersion: backendInfo?.apiVersion,
		});
		throw error;
	} finally {
		event.sender.removeListener('destroyed', cancelOnDestroyed);
	}
}

export function registerPasskeyHandlers(): void {
	ipcMain.handle('passkey-is-supported', (): Promise<boolean> => {
		return getPasskeyProvider().isSupported();
	});
	ipcMain.handle('passkey-supports-phone', (): boolean => {
		return getPasskeyProvider().supportsPhonePasskeys();
	});
	app.on('before-quit', () => passkeyProvider?.cancel());
	ipcMain.handle(
		'passkey-authenticate',
		async (
			event,
			options: PublicKeyCredentialRequestOptionsJSON,
			requestContext?: PasskeyRequestContext,
		): Promise<AuthenticationResponseJSON> => {
			return runPasskeyCeremony(event, 'authenticate', () =>
				getPasskeyProvider().authenticate(options, eventCeremonyContext(event, requestContext)),
			);
		},
	);
	ipcMain.handle(
		'passkey-register',
		async (
			event,
			options: PublicKeyCredentialCreationOptionsJSON,
			requestContext?: PasskeyRequestContext,
		): Promise<RegistrationResponseJSON> => {
			return runPasskeyCeremony(event, 'register', () =>
				getPasskeyProvider().register(options, eventCeremonyContext(event, requestContext)),
			);
		},
	);
}
