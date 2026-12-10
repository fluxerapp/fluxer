// SPDX-License-Identifier: AGPL-3.0-or-later

import {readPasskeyMigrationRpId} from '@app/features/app/domain_migration/DomainMigrationBrowser';
import {promptForSecurityKeyPin} from '@app/features/auth/components/modals/PasskeyPinModal';
import {writePasskeyLoginRoute} from '@app/features/auth/passkey_migration/PasskeyLoginRoute';
import {NATIVE_PASSKEY_ERROR_NAME, PasskeysUnsupportedError} from '@app/features/auth/utils/PasskeyErrorMessages';
import {parsePasskeyPinFailure} from '@app/features/auth/utils/PasskeyPinErrors';
import {Platform} from '@app/features/platform/types/Platform';
import {getElectronAPI} from '@app/features/ui/utils/NativeUtils';
import {
	type AuthenticationResponseJSON,
	browserSupportsWebAuthn,
	type PublicKeyCredentialCreationOptionsJSON,
	type PublicKeyCredentialRequestOptionsJSON,
	type RegistrationResponseJSON,
	startAuthentication,
	startRegistration,
} from '@simplewebauthn/browser';

interface NativeCeremonyRequestContext {
	pin?: string;
	instanceKey?: string;
}

const NATIVE_CEREMONY_ERROR_NAME =
	/\b(NotAllowedError|InvalidStateError|NoAuthenticatorError|NotSupportedError|PasskeyBusyError): /u;

function withNativeCeremonyErrorName(error: unknown): unknown {
	if (!(error instanceof Error) || parsePasskeyPinFailure(error) !== null) {
		return error;
	}
	error.name = NATIVE_CEREMONY_ERROR_NAME.exec(error.message)?.[1] ?? NATIVE_PASSKEY_ERROR_NAME;
	return error;
}

async function runNativeCeremonyWithPinSupport<T>(
	instanceKey: string | null,
	ceremony: (requestContext?: NativeCeremonyRequestContext) => Promise<T>,
): Promise<T> {
	const run = (requestContext?: NativeCeremonyRequestContext) =>
		ceremony(requestContext).catch((error: unknown) => {
			throw withNativeCeremonyErrorName(error);
		});
	const baseContext = instanceKey == null ? undefined : {instanceKey};
	try {
		return await run(baseContext);
	} catch (error) {
		if (parsePasskeyPinFailure(error)?.kind !== 'required') {
			throw error;
		}
	}
	return promptForSecurityKeyPin((pin) => run({...baseContext, pin}));
}

async function rememberMigratedPasskeyUse<T>(rpId: string | undefined, ceremony: Promise<T>): Promise<T> {
	const result = await ceremony;
	if (rpId !== undefined && rpId === readPasskeyMigrationRpId()) {
		writePasskeyLoginRoute('native');
	}
	return result;
}

export async function isWebAuthnSupported(): Promise<boolean> {
	if (Platform.isElectron) {
		const electronApi = getElectronAPI();
		return electronApi != null && (await electronApi.passkeyIsSupported?.()) === true;
	}
	return browserSupportsWebAuthn();
}

export async function supportsPhonePasskeys(): Promise<boolean> {
	if (!Platform.isElectron) {
		return true;
	}
	return (await getElectronAPI()?.passkeySupportsPhone?.()) !== false;
}

export async function assertWebAuthnSupported(): Promise<void> {
	if (!(await isWebAuthnSupported())) {
		throw new PasskeysUnsupportedError();
	}
}

export async function performRegistration(
	options: PublicKeyCredentialCreationOptionsJSON,
): Promise<RegistrationResponseJSON> {
	await assertWebAuthnSupported();
	if (Platform.isElectron) {
		const electronApi = getElectronAPI();
		const nativeSupported = electronApi && (await electronApi.passkeyIsSupported?.());
		const passkeyRegister = electronApi?.passkeyRegister;
		if (nativeSupported && passkeyRegister) {
			return rememberMigratedPasskeyUse(
				options.rp.id,
				runNativeCeremonyWithPinSupport(null, (requestContext) => passkeyRegister(options, requestContext)),
			);
		}
	}
	return rememberMigratedPasskeyUse(options.rp.id, startRegistration({optionsJSON: options}));
}

export async function performAuthentication(
	options: PublicKeyCredentialRequestOptionsJSON,
	instanceKey: string | null = null,
): Promise<AuthenticationResponseJSON> {
	await assertWebAuthnSupported();
	if (Platform.isElectron) {
		const electronApi = getElectronAPI();
		const nativeSupported = electronApi && (await electronApi.passkeyIsSupported?.());
		const passkeyAuthenticate = electronApi?.passkeyAuthenticate;
		if (nativeSupported && passkeyAuthenticate) {
			return rememberMigratedPasskeyUse(
				options.rpId,
				runNativeCeremonyWithPinSupport(instanceKey, (requestContext) => passkeyAuthenticate(options, requestContext)),
			);
		}
	}
	return rememberMigratedPasskeyUse(options.rpId, startAuthentication({optionsJSON: options}));
}
