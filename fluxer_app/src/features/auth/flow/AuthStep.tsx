// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/auth/flow/AuthStep.module.css';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {flxElementClassName} from '@app/lib/react';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {CaretDownIcon, CaretRightIcon, CheckIcon} from '@phosphor-icons/react';
import clsx from 'clsx';
import {
	cloneElement,
	createContext,
	type ReactElement,
	type ReactNode,
	useContext,
	useEffect,
	useLayoutEffect,
	useRef,
	useState,
} from 'react';

const STEP_PROGRESS_DESCRIPTOR = msg({
	message: 'Step {current} of {total}',
	comment: 'Small caption next to the progress bar on sign-up steps, such as Step 2 of 4.',
});
const CHANGE_EMAIL_FOR_DESCRIPTOR = msg({
	message: 'Change email: {email}',
	comment: 'Accessible name of the email chip on sign-in steps. Pressing it goes back to the email field.',
});

const CURRENT_METHOD_DESCRIPTOR = msg({
	message: 'Current',
	comment: 'Tag at the end of the row for the method that is in use now, on a screen that lists ways to sign in.',
});

export const AuthBrandMarkContext = createContext<ReactNode>(null);
export const AuthStepExitContext = createContext<ReactNode>(null);

export const AuthStepDirection = Object.freeze({
	FORWARD: 'forward',
	BACK: 'back',
} as const);

export type AuthStepDirection = (typeof AuthStepDirection)[keyof typeof AuthStepDirection];

const AuthStepLayout = Object.freeze({
	SPLIT: 'split',
	SINGLE: 'single',
} as const);

type AuthStepLayout = (typeof AuthStepLayout)[keyof typeof AuthStepLayout];

const SPLIT_CONTENT_SELECTOR = [
	'fieldset',
	'input:not([type="hidden"]):not([aria-hidden="true"]):not([tabindex="-1"])',
	'select',
	'textarea',
	'ul',
	'dl',
	'[role="switch"]',
	'[role="radio"]',
	'[role="checkbox"]',
	'[role="combobox"]',
	`.${styles.matchTile}`,
].join(', ');

function StepMeter({current, total}: {readonly current: number; readonly total: number}) {
	const {i18n} = useLingui();
	return (
		<flx-auth-step-meter className={flxElementClassName(styles.meter)} data-flx="auth.flow.auth-step.meter">
			<span className={styles.meterTrack} aria-hidden="true" data-flx="auth.flow.auth-step.meter.track">
				{Array.from({length: total}, (_, index) => (
					<span
						key={index}
						className={clsx(styles.meterSegment, index < current && styles.meterSegmentFilled)}
						data-flx="auth.flow.auth-step.meter.segment"
					/>
				))}
			</span>
			<span className={styles.visuallyHidden} data-flx="auth.flow.auth-step.meter.label">
				{i18n._(STEP_PROGRESS_DESCRIPTOR, {current, total})}
			</span>
		</flx-auth-step-meter>
	);
}

export interface AuthStepIdentity {
	readonly media: ReactNode;
	readonly eyebrow: ReactNode;
	readonly title: ReactNode;
	readonly meta: ReactNode;
	readonly aside: ReactNode;
}

interface AuthStepProps {
	readonly media?: ReactNode;
	readonly eyebrow?: ReactNode;
	readonly progress?: {readonly current: number; readonly total: number} | null;
	readonly title: ReactNode;
	readonly showTitle?: boolean;
	readonly subtitle?: ReactNode;
	readonly subtitleRole?: 'status' | 'alert';
	readonly chip?: ReactNode;
	readonly aside?: ReactNode;
	readonly foot?: ReactNode;
	readonly children?: ReactNode;
	readonly focusHeading?: boolean;
	readonly direction?: AuthStepDirection;
	readonly single?: boolean;
	readonly 'data-flx': string;
}

const FIRST_FIELD_SELECTOR =
	'[data-step-focus="true"]:not(:disabled), input:not([type="hidden"]):not([tabindex="-1"]):not(:disabled):not([readonly])';

export function hasFinePointer(): boolean {
	return window.matchMedia('(pointer: fine)').matches;
}

function focusIsLost(): boolean {
	const active = document.activeElement;
	return active === null || active === document.body || !active.isConnected;
}

const SPLIT_MIN_CONTENT = 2;

function countSplitContent(body: HTMLElement): number {
	let count = 0;
	for (const element of body.querySelectorAll(SPLIT_CONTENT_SELECTOR)) {
		if (element.closest('[aria-hidden="true"]') !== null) continue;
		if (element.parentElement?.closest(SPLIT_CONTENT_SELECTOR) == null) count += 1;
	}
	return count;
}

function useStepLayout(
	bodyRef: {readonly current: HTMLElement | null},
	hasMedia: boolean,
	single: boolean,
): AuthStepLayout {
	const [layout, setLayout] = useState<AuthStepLayout>(
		hasMedia && !single ? AuthStepLayout.SPLIT : AuthStepLayout.SINGLE,
	);
	useLayoutEffect(() => {
		const body = bodyRef.current;
		if (body === null) return;
		if (single) {
			setLayout(AuthStepLayout.SINGLE);
			return;
		}
		const measure = () =>
			setLayout(
				hasMedia || countSplitContent(body) >= SPLIT_MIN_CONTENT ? AuthStepLayout.SPLIT : AuthStepLayout.SINGLE,
			);
		measure();
		const observer = new MutationObserver(measure);
		observer.observe(body, {childList: true, subtree: true});
		return () => observer.disconnect();
	}, [bodyRef, hasMedia, single]);
	return layout;
}

export function AuthStep({
	media = null,
	eyebrow = null,
	progress = null,
	title,
	showTitle = true,
	subtitle = null,
	subtitleRole,
	chip = null,
	aside = null,
	foot = null,
	children,
	focusHeading = false,
	direction = AuthStepDirection.FORWARD,
	single = false,
	'data-flx': dataFlx,
}: AuthStepProps) {
	const brandMark = useContext(AuthBrandMarkContext);
	const exit = useContext(AuthStepExitContext);
	const headingRef = useRef<HTMLHeadingElement | null>(null);
	const bodyRef = useRef<HTMLElement | null>(null);
	const layout = useStepLayout(bodyRef, media !== null, single);
	useEffect(() => {
		if (focusHeading) headingRef.current?.focus({preventScroll: true});
		const restore = () => {
			if (!focusIsLost()) return;
			const field =
				focusHeading || !hasFinePointer() ? null : bodyRef.current?.querySelector<HTMLElement>(FIRST_FIELD_SELECTOR);
			(field ?? headingRef.current)?.focus({preventScroll: true});
		};
		const frame = window.requestAnimationFrame(restore);
		const settle = window.setTimeout(restore, 320);
		return () => {
			window.cancelAnimationFrame(frame);
			window.clearTimeout(settle);
		};
	}, [focusHeading, dataFlx]);
	const mark = media ?? brandMark;
	const hasSlot = mark !== null || progress !== null;
	return (
		<flx-auth-step
			className={flxElementClassName(styles.step, direction === AuthStepDirection.BACK && styles.stepBack)}
			data-auth-step={layout}
			data-flx={dataFlx}
		>
			<flx-auth-step-head className={flxElementClassName(styles.head)} data-flx={`${dataFlx}.head`}>
				{hasSlot ? (
					<flx-auth-step-slot className={flxElementClassName(styles.slot)} data-flx={`${dataFlx}.slot`}>
						{mark === null ? null : (
							<flx-auth-step-mark
								className={flxElementClassName(styles.mark, media !== null && styles.media)}
								data-flx={`${dataFlx}.mark`}
							>
								{mark}
							</flx-auth-step-mark>
						)}
						{progress === null ? null : (
							<StepMeter current={progress.current} total={progress.total} data-flx={`${dataFlx}.meter`} />
						)}
					</flx-auth-step-slot>
				) : null}
				{eyebrow === null ? null : (
					<p className={styles.eyebrow} dir="auto" data-flx={`${dataFlx}.eyebrow`}>
						{eyebrow}
					</p>
				)}
				{showTitle ? (
					<h1 ref={headingRef} className={styles.title} tabIndex={-1} dir="auto" data-flx={`${dataFlx}.heading`}>
						{title}
					</h1>
				) : null}
				{subtitle === null ? null : (
					<div className={styles.subtitle} role={subtitleRole} dir="auto" data-flx={`${dataFlx}.subtitle`}>
						{subtitle}
					</div>
				)}
				{chip}
				{layout === AuthStepLayout.SPLIT && aside !== null ? (
					<div className={styles.headAside} data-flx={`${dataFlx}.head-aside`}>
						{aside}
					</div>
				) : null}
			</flx-auth-step-head>
			<flx-auth-step-body ref={bodyRef} className={flxElementClassName(styles.body)} data-flx={`${dataFlx}.body`}>
				{children}
				{layout === AuthStepLayout.SPLIT ? null : aside}
			</flx-auth-step-body>
			{foot === null && exit === null ? null : (
				<flx-auth-step-foot className={flxElementClassName(styles.foot)} data-flx={`${dataFlx}.foot`}>
					{foot}
					{exit === null ? null : (
						<span className={styles.footExit} data-flx={`${dataFlx}.foot.exit`}>
							{exit}
						</span>
					)}
				</flx-auth-step-foot>
			)}
		</flx-auth-step>
	);
}

export function AuthLiveLine({
	children,
	'data-flx': dataFlx,
}: {
	readonly children: ReactNode;
	readonly 'data-flx': string;
}) {
	return (
		<p className={styles.liveLine} role="status" aria-live="polite" data-flx={dataFlx}>
			<span className={styles.liveSpinner} aria-hidden="true" data-flx={`${dataFlx}.spinner`} />
			{children}
		</p>
	);
}

export function AuthProgressText({
	children,
	'data-flx': dataFlx,
}: {
	readonly children: ReactNode;
	readonly 'data-flx': string;
}) {
	return (
		<span className={styles.progressText} data-flx={dataFlx}>
			<span className={styles.liveSpinner} aria-hidden="true" data-flx={`${dataFlx}.spinner`} />
			{children}
		</span>
	);
}

export function AuthActions({
	primary = null,
	secondary = null,
	'data-flx': dataFlx,
}: {
	readonly primary?: ReactNode;
	readonly secondary?: ReactNode;
	readonly 'data-flx': string;
}) {
	return (
		<flx-auth-actions
			className={flxElementClassName(
				styles.actions,
				primary === null && styles.actionsSecondaryOnly,
				secondary === null && styles.actionsPrimaryOnly,
			)}
			data-flx={dataFlx}
		>
			{primary === null ? null : (
				<flx-auth-actions-primary className={flxElementClassName(styles.primary)} data-flx={`${dataFlx}.primary`}>
					{primary}
				</flx-auth-actions-primary>
			)}
			{secondary === null ? null : (
				<flx-auth-actions-secondary className={flxElementClassName(styles.secondary)} data-flx={`${dataFlx}.secondary`}>
					{secondary}
				</flx-auth-actions-secondary>
			)}
		</flx-auth-actions>
	);
}

export function AccountChip({
	email,
	onChange,
	changeLabel,
	'data-flx': dataFlx,
}: {
	readonly email: string;
	readonly onChange: (() => void) | null;
	readonly changeLabel?: string;
	readonly 'data-flx': string;
}) {
	const {i18n} = useLingui();
	const initial = email.trim().charAt(0).toUpperCase() || '?';
	const content = (
		<>
			<span className={styles.chipAvatar} aria-hidden="true" data-flx={`${dataFlx}.avatar`}>
				{initial}
			</span>
			<bdi className={styles.chipEmail} data-flx={`${dataFlx}.email`}>
				{email}
			</bdi>
			{onChange === null ? null : (
				<CaretDownIcon weight="bold" className={styles.chipIcon} aria-hidden="true" data-flx={`${dataFlx}.icon`} />
			)}
		</>
	);
	if (onChange === null) {
		return (
			<flx-auth-chip className={flxElementClassName(styles.chip, styles.chipStatic)} data-flx={dataFlx}>
				{content}
			</flx-auth-chip>
		);
	}
	return (
		<FocusRing offset={-2} data-flx={`${dataFlx}.focus-ring`}>
			<button
				type="button"
				className={styles.chip}
				aria-label={changeLabel ?? i18n._(CHANGE_EMAIL_FOR_DESCRIPTOR, {email})}
				onClick={onChange}
				data-flx={dataFlx}
			>
				{content}
			</button>
		</FocusRing>
	);
}

interface AuthOptionRowProps {
	readonly icon: ReactNode;
	readonly label: ReactNode;
	readonly description?: ReactNode;
	readonly current?: boolean;
	readonly disabled?: boolean;
	readonly onClick?: () => void;
	readonly link?: ReactElement<Record<string, unknown>>;
	readonly 'data-flx': string;
}

export function AuthOptionRow({
	icon,
	label,
	description,
	current = false,
	disabled,
	onClick,
	link,
	'data-flx': dataFlx,
}: AuthOptionRowProps) {
	const {i18n} = useLingui();
	const content = (
		<>
			<span className={styles.optionIcon} aria-hidden="true" data-flx={`${dataFlx}.icon`}>
				{icon}
			</span>
			<span className={styles.optionText} data-flx={`${dataFlx}.text`}>
				<span className={styles.optionLabel} data-flx={`${dataFlx}.label`}>
					{label}
				</span>
				{description == null ? null : (
					<span className={styles.optionDescription} data-flx={`${dataFlx}.description`}>
						{description}
					</span>
				)}
			</span>
			{current ? (
				<span className={styles.optionCurrent} data-flx={`${dataFlx}.current`}>
					<CheckIcon weight="bold" aria-hidden="true" data-flx={`${dataFlx}.current.icon`} />
					<span data-flx={`${dataFlx}.current.label`}>{i18n._(CURRENT_METHOD_DESCRIPTOR)}</span>
				</span>
			) : (
				<CaretRightIcon
					weight="bold"
					className={styles.optionChevron}
					aria-hidden="true"
					data-flx={`${dataFlx}.chevron`}
				/>
			)}
		</>
	);
	if (link !== undefined) {
		return (
			<li className={styles.optionItem} data-flx={`${dataFlx}.item`}>
				{cloneElement(link, {className: styles.option, children: content})}
			</li>
		);
	}
	return (
		<li className={styles.optionItem} data-flx={`${dataFlx}.item`}>
			<FocusRing offset={-2} data-flx={`${dataFlx}.focus-ring`}>
				<button
					type="button"
					className={styles.option}
					disabled={disabled}
					aria-current={current ? 'true' : undefined}
					onClick={onClick}
					data-flx={dataFlx}
				>
					{content}
				</button>
			</FocusRing>
		</li>
	);
}

export function AuthOptionList({
	children,
	'data-flx': dataFlx,
}: {
	readonly children: ReactNode;
	readonly 'data-flx': string;
}) {
	return (
		<ul className={styles.optionList} data-flx={dataFlx}>
			{children}
		</ul>
	);
}

export function AuthCallout({
	title,
	children,
	'data-flx': dataFlx,
}: {
	readonly title: ReactNode;
	readonly children?: ReactNode;
	readonly 'data-flx': string;
}) {
	return (
		<div className={styles.callout} role="status" data-flx={dataFlx}>
			<p className={styles.calloutTitle} dir="auto" data-flx={`${dataFlx}.title`}>
				{title}
			</p>
			{children == null ? null : (
				<p className={styles.calloutText} dir="auto" data-flx={`${dataFlx}.text`}>
					{children}
				</p>
			)}
		</div>
	);
}

export function AuthNote({
	children,
	tone,
	id,
	role,
	'data-flx': dataFlx,
}: {
	readonly children: ReactNode;
	readonly tone?: 'small' | 'reserved' | 'placeholder';
	readonly id?: string;
	readonly role?: 'status' | 'alert';
	readonly 'data-flx': string;
}) {
	return (
		<p
			id={id}
			role={role}
			className={clsx(
				styles.note,
				tone === 'small' && styles.noteSmall,
				(tone === 'reserved' || tone === 'placeholder') && styles.noteReserved,
				tone === 'placeholder' && styles.notePlaceholder,
			)}
			dir="auto"
			data-flx={dataFlx}
		>
			{children}
		</p>
	);
}

export {styles as authStepStyles};
