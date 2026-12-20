// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/auth/flow/InstanceSelector.module.css';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button, ButtonVariant} from '@app/features/ui/button/Button';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import {flxElementClassName} from '@app/lib/react';
import {
	type DesktopInstanceCertificateProblem,
	DesktopInstanceCertificateProblemKind,
	isTrustableDesktopInstanceCertificateProblem,
} from '@fluxer/desktop_ipc/src/InstanceCertificateContract';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {WarningIcon, WarningOctagonIcon} from '@phosphor-icons/react';
import {Fragment} from 'react';

const CERTIFICATE_UNTRUSTED_DESCRIPTOR = msg({
	message:
		"{domain} uses a certificate this device doesn't trust, such as one the instance signed itself. Before you trust it, check that the SHA-256 fingerprint below matches the one the instance's admin gives you.",
	comment:
		'Instance selector message shown when the instance presents a certificate that no authority on this device vouches for, usually one the instance signed itself. The fingerprint and a button to trust the certificate follow. Domain is interpolated.',
});
const CERTIFICATE_CHANGED_DESCRIPTOR = msg({
	message:
		"The certificate for {domain} changed since you trusted it, so Fluxer stopped connecting. If the instance's admin replaced it, check the new SHA-256 fingerprint with them before you trust it. If they didn't, someone may be intercepting the connection.",
	comment:
		'Instance selector message shown when an instance whose certificate the person trusted now presents a different certificate. The new fingerprint and a button to trust it follow. Domain is interpolated.',
});
const CERTIFICATE_EXPIRED_DESCRIPTOR = msg({
	message:
		"The certificate for {domain} has expired or isn't valid yet, so Fluxer can't trust it. Check the date and time on this device, or ask the instance's admin to renew the certificate.",
	comment:
		'Instance selector message shown when the instance certificate is outside its validity period. There is no way to trust it. Domain is interpolated.',
});
const CERTIFICATE_NAME_MISMATCH_DESCRIPTOR = msg({
	message:
		"The certificate for {domain} was issued for a different address, so Fluxer can't trust it. Ask the instance's admin for a certificate that covers {domain}.",
	comment:
		'Instance selector message shown when the instance certificate does not list the address the person entered. There is no way to trust it. Domain is interpolated twice.',
});
const CERTIFICATE_REJECTED_DESCRIPTOR = msg({
	message: "The certificate for {domain} can't be trusted. Ask the instance's admin to check it.",
	comment:
		'Instance selector message shown when the instance certificate fails a check that cannot be overridden, such as a weak key. Domain is interpolated.',
});
const CERTIFICATE_TRUST_WARNING_DESCRIPTOR = msg({
	message:
		"Trusting it lets Fluxer connect to {domain} with this certificate. Fluxer won't trust it for any other address and tells you if it changes.",
	comment:
		'Note above the button that trusts an instance certificate, explaining what trusting it does. The certificate can be the instance certificate itself or the root certificate that signs it. Domain is interpolated.',
});
const TRUST_CERTIFICATE_DESCRIPTOR = msg({
	message: 'Trust this certificate',
	comment: 'Button in the instance selector that trusts the certificate shown above it for this instance only.',
});
const TRUST_NEW_CERTIFICATE_DESCRIPTOR = msg({
	message: 'Trust the new certificate',
	comment:
		'Button in the instance selector that trusts the replacement certificate shown above it, after the instance certificate changed.',
});
const CERTIFICATE_FINGERPRINT_DESCRIPTOR = msg({
	message: 'SHA-256 fingerprint',
	comment: 'Label for the SHA-256 fingerprint of an instance certificate. Keep SHA-256 as written.',
});
const CERTIFICATE_PREVIOUS_FINGERPRINT_DESCRIPTOR = msg({
	message: 'Previously trusted fingerprint',
	comment: 'Label for the SHA-256 fingerprint of the instance certificate the person trusted before it changed.',
});
const CERTIFICATE_SUBJECT_DESCRIPTOR = msg({
	message: 'Issued to',
	comment: 'Label for the subject of an instance certificate, the name the certificate was issued to.',
});
const CERTIFICATE_ISSUER_DESCRIPTOR = msg({
	message: 'Issued by',
	comment: 'Label for the issuer of an instance certificate, the name of whoever signed it.',
});
const CERTIFICATE_VALIDITY_DESCRIPTOR = msg({
	message: 'Valid',
	comment: 'Label for the validity period of an instance certificate. The value is a date range.',
});
const CERTIFICATE_VALIDITY_RANGE_DESCRIPTOR = msg({
	message: '{validFrom} to {validTo}',
	comment: 'Validity period of an instance certificate. Both values are formatted dates.',
});
const CERTIFICATE_RESTART_DESCRIPTOR = msg({
	message: 'Fluxer trusts the new certificate now. Restart Fluxer to finish connecting to {domain}.',
	comment:
		'Instance selector message shown after the person trusted a replacement certificate that parts of the app already refused. Domain is interpolated.',
});
const RESTART_NOW_DESCRIPTOR = msg({
	message: 'Restart now',
	comment: 'Button in the instance selector that restarts the desktop app after trusting a replacement certificate.',
});

function describeInstanceCertificateProblem(
	problem: DesktopInstanceCertificateProblem,
	domain: string,
	i18n: I18n,
): string {
	switch (problem.kind) {
		case DesktopInstanceCertificateProblemKind.UNTRUSTED:
			return i18n._(CERTIFICATE_UNTRUSTED_DESCRIPTOR, {domain});
		case DesktopInstanceCertificateProblemKind.CHANGED:
			return i18n._(CERTIFICATE_CHANGED_DESCRIPTOR, {domain});
		case DesktopInstanceCertificateProblemKind.EXPIRED:
			return i18n._(CERTIFICATE_EXPIRED_DESCRIPTOR, {domain});
		case DesktopInstanceCertificateProblemKind.NAME_MISMATCH:
			return i18n._(CERTIFICATE_NAME_MISMATCH_DESCRIPTOR, {domain});
		case DesktopInstanceCertificateProblemKind.REJECTED:
			return i18n._(CERTIFICATE_REJECTED_DESCRIPTOR, {domain});
	}
}

function CertificateFingerprint({value}: {readonly value: string}) {
	const pairs = value.split(':');
	return pairs.map((pair, index) => {
		const last = index === pairs.length - 1;
		return (
			<Fragment key={`${index.toString()}-${pair}`}>
				<span data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-fingerprint.span">
					{last ? pair : `${pair}:`}
				</span>
				{last ? null : (
					<wbr data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-fingerprint.wbr" />
				)}
			</Fragment>
		);
	});
}

function formatCertificateName(name: string): string {
	return name
		.split('\n')
		.map((part) => part.trim().replace(/^CN=/u, ''))
		.filter((part) => part.length > 0)
		.join(', ');
}

function formatCertificateDate(value: number): string {
	return new Intl.DateTimeFormat(getFormattingLocale(), {dateStyle: 'medium'}).format(new Date(value));
}

interface InstanceCertificateNoticeProps {
	readonly problem: DesktopInstanceCertificateProblem;
	readonly domain: string;
	readonly busy: boolean;
	readonly restartRequired: boolean;
	readonly onTrust: () => void;
	readonly onRestart: () => void;
}

function InstanceCertificateActions({
	problem,
	domain,
	busy,
	restartRequired,
	onTrust,
	onRestart,
}: InstanceCertificateNoticeProps) {
	const {i18n} = useLingui();
	if (restartRequired) {
		return (
			<flx-auth-instance-certificate-actions
				className={flxElementClassName(styles.certificateActions)}
				data-flx="auth.flow.instance-selector.instance-certificate-notice.instance-certificate-actions.certificate-actions"
			>
				<p
					className={styles.certificateNote}
					data-flx="auth.flow.instance-selector.instance-certificate-notice.instance-certificate-actions.certificate-note"
				>
					{i18n._(CERTIFICATE_RESTART_DESCRIPTOR, {domain})}
				</p>
				<Button
					type="button"
					variant={ButtonVariant.PRIMARY}
					onClick={onRestart}
					data-flx="auth.flow.instance-selector.instance-certificate-notice.instance-certificate-actions.button.restart"
				>
					{i18n._(RESTART_NOW_DESCRIPTOR)}
				</Button>
			</flx-auth-instance-certificate-actions>
		);
	}
	if (!isTrustableDesktopInstanceCertificateProblem(problem)) {
		return null;
	}
	const changed = problem.kind === DesktopInstanceCertificateProblemKind.CHANGED;
	return (
		<flx-auth-instance-certificate-actions
			className={flxElementClassName(styles.certificateActions)}
			data-flx="auth.flow.instance-selector.instance-certificate-notice.instance-certificate-actions.certificate-actions--2"
		>
			<p
				className={styles.certificateNote}
				data-flx="auth.flow.instance-selector.instance-certificate-notice.instance-certificate-actions.certificate-note--2"
			>
				{i18n._(CERTIFICATE_TRUST_WARNING_DESCRIPTOR, {domain})}
			</p>
			<Button
				type="button"
				variant={ButtonVariant.SECONDARY}
				submitting={busy}
				onClick={onTrust}
				data-flx="auth.flow.instance-selector.instance-certificate-notice.instance-certificate-actions.button.trust"
			>
				{i18n._(changed ? TRUST_NEW_CERTIFICATE_DESCRIPTOR : TRUST_CERTIFICATE_DESCRIPTOR)}
			</Button>
		</flx-auth-instance-certificate-actions>
	);
}

export function InstanceCertificateNotice({
	problem,
	domain,
	busy,
	restartRequired,
	onTrust,
	onRestart,
}: InstanceCertificateNoticeProps) {
	const {i18n} = useLingui();
	const changed = problem.kind === DesktopInstanceCertificateProblemKind.CHANGED;
	const trustable = isTrustableDesktopInstanceCertificateProblem(problem);
	const certificate = problem.certificate;
	const subject = formatCertificateName(certificate.subject);
	const MessageIcon = trustable ? WarningIcon : WarningOctagonIcon;
	return (
		<flx-auth-instance-certificate-notice
			className={flxElementClassName(styles.certificateNotice)}
			data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-notice"
		>
			<flx-auth-instance-certificate-message
				className={flxElementClassName(styles.certificateMessage, !trustable && styles.certificateMessageRefused)}
				role={trustable ? 'status' : 'alert'}
				data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-message"
			>
				<MessageIcon
					className={styles.certificateMessageIcon}
					size={remFromPx(16)}
					weight="fill"
					aria-hidden="true"
					data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-message-icon"
				/>
				<span
					className={styles.certificateMessageText}
					data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-message-text"
				>
					{describeInstanceCertificateProblem(problem, domain, i18n)}
				</span>
			</flx-auth-instance-certificate-message>
			<dl
				className={styles.certificateDetails}
				data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-details"
			>
				<dt
					className={styles.certificateLabel}
					data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-label"
				>
					{i18n._(CERTIFICATE_FINGERPRINT_DESCRIPTOR)}
				</dt>
				<dd
					className={styles.certificateFingerprint}
					data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-fingerprint"
				>
					<CertificateFingerprint
						value={certificate.fingerprint256}
						data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-fingerprint"
					/>
				</dd>
				{changed && problem.trustedFingerprint256 != null ? (
					<>
						<dt
							className={styles.certificateLabel}
							data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-label--2"
						>
							{i18n._(CERTIFICATE_PREVIOUS_FINGERPRINT_DESCRIPTOR)}
						</dt>
						<dd
							className={styles.certificateFingerprint}
							data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-fingerprint--2"
						>
							<CertificateFingerprint
								value={problem.trustedFingerprint256}
								data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-fingerprint--2"
							/>
						</dd>
					</>
				) : null}
				{subject.length > 0 ? (
					<>
						<dt
							className={styles.certificateLabel}
							data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-label--3"
						>
							{i18n._(CERTIFICATE_SUBJECT_DESCRIPTOR)}
						</dt>
						<dd
							className={styles.certificateValue}
							data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-value"
						>
							{subject}
						</dd>
					</>
				) : null}
				<dt
					className={styles.certificateLabel}
					data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-label--4"
				>
					{i18n._(CERTIFICATE_ISSUER_DESCRIPTOR)}
				</dt>
				<dd
					className={styles.certificateValue}
					data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-value--2"
				>
					{formatCertificateName(certificate.issuer)}
				</dd>
				<dt
					className={styles.certificateLabel}
					data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-label--5"
				>
					{i18n._(CERTIFICATE_VALIDITY_DESCRIPTOR)}
				</dt>
				<dd
					className={styles.certificateValue}
					data-flx="auth.flow.instance-selector.instance-certificate-notice.certificate-value--3"
				>
					{i18n._(CERTIFICATE_VALIDITY_RANGE_DESCRIPTOR, {
						validFrom: formatCertificateDate(certificate.validFrom),
						validTo: formatCertificateDate(certificate.validTo),
					})}
				</dd>
			</dl>
			<InstanceCertificateActions
				problem={problem}
				domain={domain}
				busy={busy}
				restartRequired={restartRequired}
				onTrust={onTrust}
				onRestart={onRestart}
				data-flx="auth.flow.instance-selector.instance-certificate-notice.instance-certificate-actions"
			/>
		</flx-auth-instance-certificate-notice>
	);
}
