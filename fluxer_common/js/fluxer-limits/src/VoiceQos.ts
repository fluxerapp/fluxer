// SPDX-License-Identifier: AGPL-3.0-or-later

import {resolveVoiceChannelBitrate} from '@fluxer/constants/src/GuildConstants';
import type {LimitKey} from '@fluxer/constants/src/LimitConfigMetadata';
import {
	MAX_CAMERA_BITRATE,
	MAX_CAMERA_BITRATE_CEILING,
	MAX_CAMERA_FRAME_RATE,
	MAX_CAMERA_FRAME_RATE_CEILING,
	MAX_CAMERA_RESOLUTION,
	MAX_CAMERA_RESOLUTION_CEILING,
	MAX_SCREEN_SHARE_AUDIO_BITRATE,
	MAX_SCREEN_SHARE_AUDIO_BITRATE_CEILING,
	MAX_SCREEN_SHARE_BITRATE,
	MAX_SCREEN_SHARE_BITRATE_CEILING,
	MAX_SCREEN_SHARE_FRAME_RATE,
	MAX_SCREEN_SHARE_FRAME_RATE_CEILING,
	MAX_SCREEN_SHARE_RESOLUTION,
	MAX_SCREEN_SHARE_RESOLUTION_CEILING,
	VOICE_CHANNEL_BITRATE_DEFAULT,
	VOICE_QOS_CLASS_LIMIT_DEFAULT,
} from '@fluxer/constants/src/LimitConstants';
import {
	VOICE_QOS_CLAIM_BYTES_MAX,
	VOICE_QOS_CLAIM_VERSION,
	VOICE_QOS_CLASS_MAX,
	VOICE_QOS_CLASS_MIN,
	VOICE_QOS_DENY_BITS,
	VOICE_QOS_FIELD_SOURCE,
	VOICE_QOS_LABELS_MAX,
	VOICE_QOS_LAYERS_HARD_MAX,
	VOICE_QOS_MODE_DEFAULT,
	VOICE_QOS_MODES,
	VOICE_QOS_RESOLUTION_TRUST_DEFAULT,
	VOICE_QOS_RESOLUTION_TRUSTS,
	VOICE_QOS_ROOM_FIELDS,
	VOICE_QOS_SESSION_NUMERIC_FIELDS,
	VOICE_QOS_SOURCES,
	VOICE_QOS_STEPS_MAX,
	type VoiceQosAudioField,
	type VoiceQosCapClass,
	type VoiceQosExemptableCapClass,
	type VoiceQosMode,
	type VoiceQosPublicReason,
	type VoiceQosResolutionTrust,
	type VoiceQosRoomField,
	type VoiceQosRuleEffect,
	type VoiceQosRuleMode,
	type VoiceQosRuleScopeKind,
	type VoiceQosRuleSubjectKind,
	type VoiceQosSessionNumericField,
	type VoiceQosSource,
	type VoiceQosTier,
	type VoiceQosVideoSource,
} from '@fluxer/constants/src/VoiceQosConstants';
import {resolveLimitsTraced} from '@fluxer/limits/src/LimitResolver';
import type {LimitConfigSnapshot, LimitKeyTrace, LimitMatchContext} from '@fluxer/limits/src/LimitTypes';

export type VoiceQosLimitResolver = (key: LimitKey, fallback: number) => number;

export type VoiceQosClassField = 'class';
export type VoiceQosNumericField = VoiceQosSessionNumericField | VoiceQosClassField;
export type VoiceQosBoundedField = VoiceQosNumericField | VoiceQosRoomField;

export interface VoiceQosRuleFields extends Partial<Record<VoiceQosBoundedField, number>> {
	resolution_trust?: VoiceQosResolutionTrust;
	mode?: VoiceQosMode;
	deny?: ReadonlyArray<VoiceQosSource>;
}

export interface VoiceQosRuleTarget {
	kind: VoiceQosRuleSubjectKind | VoiceQosRuleScopeKind;
	id: string | null;
}

export interface VoiceQosPolicyRule {
	rule_id: string;
	subject: {kind: VoiceQosRuleSubjectKind; id: string | null};
	scope: {kind: VoiceQosRuleScopeKind; id: string | null};
	effect: VoiceQosRuleEffect;
	fields: VoiceQosRuleFields;
	cap_class: VoiceQosCapClass | null;
	exempt_caps: ReadonlyArray<VoiceQosExemptableCapClass>;
	bypass_community: ReadonlyArray<VoiceQosAudioField>;
	mode: VoiceQosRuleMode;
	public_reason: VoiceQosPublicReason;
	expires_at: number | null;
}

export interface VoiceQosSessionContext {
	user_id: string;
	guild_id: string | null;
	channel_id: string;
}

export interface VoiceQosProfilePolicy {
	mode: VoiceQosMode;
	trait_classes: Readonly<Record<string, number>>;
	defaults: {
		screen_max_layers: number;
		camera_max_layers: number;
		resolution_trust: VoiceQosResolutionTrust;
		egress_max_bps: number | null;
	};
}

export interface VoiceQosEntitlementInput {
	resolve: VoiceQosLimitResolver;
	trace?: Partial<Record<LimitKey, LimitKeyTrace>>;
	withoutTraits?: ReadonlySet<string>;
}

export interface VoiceQosInput {
	now: number;
	session: VoiceQosSessionContext;
	entitlement: VoiceQosEntitlementInput;
	entitlementWithoutPremium?: VoiceQosEntitlementInput;
	premiumAccessEndsAt?: number | null;
	channelBitrate?: number | null;
	guildFeatures?: Iterable<string> | null;
	traits?: Iterable<string>;
	rules?: ReadonlyArray<VoiceQosPolicyRule>;
	profile?: VoiceQosProfilePolicy;
	nodeBounds?: Partial<Record<VoiceQosBoundedField, number>>;
	ceilingMode?: VoiceQosMode;
}

export interface VoiceQosVideoLimits {
	max_bitrate_bps: number;
	max_framerate: number;
	max_height: number;
	max_pixels: number;
	max_long_edge: number;
	max_layers: number;
}

export interface VoiceQosAudioLimits {
	mic_max_bitrate_bps: number;
	screen_audio_max_bitrate_bps: number;
}

export interface VoiceQosRoomPolicy {
	video_ceiling_bps: number | null;
	egress_budget_bps: number | null;
	ingress_budget_bps: number | null;
}

export type VoiceQosWinnerKind = 'deny' | 'cap' | 'community' | 'raise' | 'entitlement' | 'node' | 'none';

export interface VoiceQosRuleContribution {
	rule_id: string;
	value: number;
	mode: VoiceQosRuleMode;
	cap_class?: VoiceQosCapClass;
	exempted?: boolean;
	bypass_community?: boolean;
}

export interface VoiceQosFieldExplain {
	entitlement: number | null;
	entitlement_source: {limit_key: LimitKey | null; rule_id: string | null; matched_on: string} | null;
	raises: Array<VoiceQosRuleContribution>;
	caps: Array<VoiceQosRuleContribution>;
	community: number | null;
	node: number | null;
	denied: boolean;
	raise_lifted: boolean;
	value_before_deny: number | null;
	value: number | null;
	winner: {kind: VoiceQosWinnerKind; rule_id: string | null; value: number | null};
	observe_value?: number | null;
}

export interface VoiceQosExplain {
	matched_rule_ids: Array<string>;
	observe_rule_ids: Array<string>;
	exemptions: Array<VoiceQosExemptableCapClass>;
	fields: Record<VoiceQosBoundedField, VoiceQosFieldExplain>;
	trust: {value: VoiceQosResolutionTrust; rule_ids: Array<string>};
	mode: {ceiling: VoiceQosMode; default: VoiceQosMode; source_rule_id: string | null; value: VoiceQosMode};
	deny: {mask: number; rule_ids: Array<string>};
	tier: {value: VoiceQosTier; limit_key: LimitKey | null; rule_id: string | null};
}

export interface VoiceQosClaimVideo {
	b?: number;
	f?: number;
	p?: number;
	e?: number;
	l?: number;
}

export interface VoiceQosClaimAudio {
	m?: number;
	s?: number;
}

export interface VoiceQosClaimBody {
	c: number;
	m: string;
	t: string;
	s: VoiceQosClaimVideo;
	k: VoiceQosClaimVideo;
	a: VoiceQosClaimAudio;
	x: number;
	r: string;
}

export interface VoiceQosClaimDiff {
	c?: number;
	m?: string;
	t?: string;
	s?: VoiceQosClaimVideo;
	k?: VoiceQosClaimVideo;
	a?: VoiceQosClaimAudio;
	x?: number;
	r?: string;
}

export interface VoiceQosClaimRoomSeed {
	rv: [number, number];
	vc?: number;
	eb?: number;
	ib?: number;
	m?: string;
}

export interface VoiceQosStep {
	at: number;
	diff: VoiceQosClaimDiff;
}

export interface VoiceQosResolution {
	class: number;
	screen: VoiceQosVideoLimits;
	camera: VoiceQosVideoLimits;
	audio: VoiceQosAudioLimits;
	limits_before_deny: {screen: VoiceQosVideoLimits; camera: VoiceQosVideoLimits; audio: VoiceQosAudioLimits};
	egress_max_bps: number | null;
	room: VoiceQosRoomPolicy;
	resolution_trust: VoiceQosResolutionTrust;
	deny: number;
	mode: VoiceQosMode;
	tier: VoiceQosTier;
	labels: Array<string>;
	reasons: Partial<Record<VoiceQosSource, VoiceQosPublicReason>>;
	valid_until: number | null;
	steps: Array<VoiceQosStep>;
	explain: VoiceQosExplain;
}

export const VOICE_QOS_DEFAULT_PROFILE_POLICY: VoiceQosProfilePolicy = {
	mode: VOICE_QOS_MODE_DEFAULT,
	trait_classes: {},
	defaults: {
		screen_max_layers: VOICE_QOS_LAYERS_HARD_MAX,
		camera_max_layers: VOICE_QOS_LAYERS_HARD_MAX,
		resolution_trust: VOICE_QOS_RESOLUTION_TRUST_DEFAULT,
		egress_max_bps: null,
	},
};

const BOUNDED_FIELDS: ReadonlyArray<VoiceQosBoundedField> = [
	...VOICE_QOS_SESSION_NUMERIC_FIELDS,
	'class',
	...VOICE_QOS_ROOM_FIELDS,
];

const VIDEO_LIMIT_KEYS: ReadonlyArray<LimitKey> = [
	'feature_higher_video_quality',
	'max_screen_share_bitrate',
	'max_screen_share_frame_rate',
	'max_screen_share_resolution',
	'max_camera_bitrate',
	'max_camera_frame_rate',
	'max_camera_resolution',
];

const FIELD_LIMIT_KEYS: Partial<Record<VoiceQosBoundedField, LimitKey>> = {
	screen_max_bitrate_bps: 'max_screen_share_bitrate',
	screen_max_framerate: 'max_screen_share_frame_rate',
	screen_max_pixels: 'max_screen_share_resolution',
	screen_max_long_edge: 'max_screen_share_resolution',
	camera_max_bitrate_bps: 'max_camera_bitrate',
	camera_max_framerate: 'max_camera_frame_rate',
	camera_max_pixels: 'max_camera_resolution',
	camera_max_long_edge: 'max_camera_resolution',
	screen_audio_max_bitrate_bps: 'max_screen_share_audio_bitrate',
	class: 'voice_qos_class',
};

const SUBJECT_RANK: Record<VoiceQosRuleSubjectKind, number> = {everyone: 0, guild: 1, channel: 2, user: 3};
const SCOPE_RANK: Record<VoiceQosRuleScopeKind, number> = {global: 0, guild: 1, channel: 2};

const MODE_CODES: Record<VoiceQosMode, string> = {off: 'n', observe: 'o', hint: 'h', enforce: 'e'};
const TIER_CODES: Record<VoiceQosTier, string> = {standard: 's', premium: 'p', guild_perk: 'g', staff: 't'};
const TRUST_CODES: Record<VoiceQosResolutionTrust, string> = {declared_ok: 'd', attested: 'a', verified_required: 'v'};

export function voiceQosPixelsForHeight(height: number): number {
	return Math.floor((height * height * 16) / 9);
}

export function voiceQosLongEdgeForHeight(height: number): number {
	return Math.floor((height * 16) / 9);
}

function largestHeightWithin(limit: number, forward: (height: number) => number, estimate: number): number {
	if (limit <= 0 || forward(1) > limit) return 0;
	let height = Math.max(0, Math.floor(estimate));
	while (forward(height + 1) <= limit) height += 1;
	while (height > 0 && forward(height) > limit) height -= 1;
	return height;
}

export function voiceQosHeightForPixels(pixels: number): number {
	return largestHeightWithin(pixels, voiceQosPixelsForHeight, Math.sqrt((pixels * 9) / 16));
}

export function voiceQosHeightForLongEdge(longEdge: number): number {
	return largestHeightWithin(longEdge, voiceQosLongEdgeForHeight, (longEdge * 9) / 16);
}

export function voiceQosModeRank(mode: VoiceQosMode): number {
	return VOICE_QOS_MODES.indexOf(mode);
}

function minMode(left: VoiceQosMode, right: VoiceQosMode): VoiceQosMode {
	return voiceQosModeRank(left) <= voiceQosModeRank(right) ? left : right;
}

function strictestTrust(left: VoiceQosResolutionTrust, right: VoiceQosResolutionTrust): VoiceQosResolutionTrust {
	return VOICE_QOS_RESOLUTION_TRUSTS.indexOf(left) >= VOICE_QOS_RESOLUTION_TRUSTS.indexOf(right) ? left : right;
}

function minOrNull(left: number | null, right: number | null): number | null {
	if (left === null) return right;
	if (right === null) return left;
	return Math.min(left, right);
}

function maxOrNull(left: number | null, right: number | null): number | null {
	if (left === null) return right;
	if (right === null) return left;
	return Math.max(left, right);
}

export function voiceQosRuleMatches(
	rule: Pick<VoiceQosPolicyRule, 'subject' | 'scope'>,
	session: VoiceQosSessionContext,
): boolean {
	return voiceQosTargetMatches(rule.subject, session) && voiceQosTargetMatches(rule.scope, session);
}

function voiceQosTargetMatches(target: VoiceQosRuleTarget, session: VoiceQosSessionContext): boolean {
	switch (target.kind) {
		case 'everyone':
		case 'global':
			return true;
		case 'user':
			return target.id === session.user_id;
		case 'guild':
			return session.guild_id !== null && target.id === session.guild_id;
		case 'channel':
			return target.id === session.channel_id;
	}
}

export function voiceQosRuleActiveAt(rule: Pick<VoiceQosPolicyRule, 'expires_at'>, at: number): boolean {
	return rule.expires_at === null || rule.expires_at > at;
}

function ruleSpecificity(rule: VoiceQosPolicyRule): [number, number] {
	return [SUBJECT_RANK[rule.subject.kind], SCOPE_RANK[rule.scope.kind]];
}

function compareCodeUnits(left: string, right: string): number {
	if (left === right) return 0;
	return left < right ? -1 : 1;
}

function compareRuleIds(left: string, right: string): number {
	if (left.length !== right.length) return left.length - right.length;
	return compareCodeUnits(left, right);
}

export interface VoiceQosEntitlementOptions {
	withoutTraits?: Iterable<string>;
}

export function voiceQosEntitlementFromLimits(
	snapshot: LimitConfigSnapshot | null | undefined,
	ctx: LimitMatchContext,
	options?: VoiceQosEntitlementOptions,
): VoiceQosEntitlementInput {
	if (!snapshot) return {resolve: (_key, fallback) => fallback};
	const removed = new Set(Array.from(options?.withoutTraits ?? [], (trait) => trait.toLowerCase()));
	const traits =
		removed.size === 0
			? ctx.traits
			: new Set(Array.from(ctx.traits).filter((trait) => !removed.has(trait.toLowerCase())));
	const traced = resolveLimitsTraced(snapshot, {traits, guildFeatures: ctx.guildFeatures});
	return {
		resolve: (key, fallback) => {
			const value = traced.limits[key];
			return Number.isFinite(value) && value >= 0 ? value : fallback;
		},
		trace: traced.trace,
		withoutTraits: removed,
	};
}

interface Entitlement {
	values: Record<VoiceQosBoundedField, number | null>;
}

function resolveEntitlement(input: VoiceQosInput, entitlement: VoiceQosEntitlementInput): Entitlement {
	const resolve = entitlement.resolve;
	const profile = input.profile ?? VOICE_QOS_DEFAULT_PROFILE_POLICY;
	const higher = resolve('feature_higher_video_quality', 0) > 0;
	const screenHeight = higher
		? MAX_SCREEN_SHARE_RESOLUTION_CEILING
		: resolve('max_screen_share_resolution', MAX_SCREEN_SHARE_RESOLUTION);
	const cameraHeight = higher ? MAX_CAMERA_RESOLUTION_CEILING : resolve('max_camera_resolution', MAX_CAMERA_RESOLUTION);
	const mic =
		input.session.guild_id === null
			? VOICE_CHANNEL_BITRATE_DEFAULT
			: resolveVoiceChannelBitrate(input.channelBitrate, input.guildFeatures);
	let traitClass: number = Math.min(
		Math.max(resolve('voice_qos_class', VOICE_QOS_CLASS_LIMIT_DEFAULT), VOICE_QOS_CLASS_MIN),
		VOICE_QOS_CLASS_MAX,
	);
	for (const trait of input.traits ?? []) {
		if (entitlement.withoutTraits?.has(trait.toLowerCase())) continue;
		const name = trait.toLowerCase();
		if (!Object.hasOwn(profile.trait_classes, name)) continue;
		const mapped = profile.trait_classes[name];
		if (mapped !== undefined) traitClass = Math.max(traitClass, Math.min(mapped, VOICE_QOS_CLASS_MAX));
	}
	const values: Record<VoiceQosBoundedField, number | null> = {
		screen_max_bitrate_bps: higher
			? MAX_SCREEN_SHARE_BITRATE_CEILING
			: Math.min(resolve('max_screen_share_bitrate', MAX_SCREEN_SHARE_BITRATE), MAX_SCREEN_SHARE_BITRATE_CEILING),
		screen_max_framerate: higher
			? MAX_SCREEN_SHARE_FRAME_RATE_CEILING
			: resolve('max_screen_share_frame_rate', MAX_SCREEN_SHARE_FRAME_RATE),
		screen_max_pixels: voiceQosPixelsForHeight(screenHeight),
		screen_max_long_edge: voiceQosLongEdgeForHeight(screenHeight),
		screen_max_layers: profile.defaults.screen_max_layers,
		camera_max_bitrate_bps: higher
			? MAX_CAMERA_BITRATE_CEILING
			: Math.min(resolve('max_camera_bitrate', MAX_CAMERA_BITRATE), MAX_CAMERA_BITRATE_CEILING),
		camera_max_framerate: higher
			? MAX_CAMERA_FRAME_RATE_CEILING
			: resolve('max_camera_frame_rate', MAX_CAMERA_FRAME_RATE),
		camera_max_pixels: voiceQosPixelsForHeight(cameraHeight),
		camera_max_long_edge: voiceQosLongEdgeForHeight(cameraHeight),
		camera_max_layers: profile.defaults.camera_max_layers,
		mic_max_bitrate_bps: mic,
		screen_audio_max_bitrate_bps: Math.min(
			resolve('max_screen_share_audio_bitrate', MAX_SCREEN_SHARE_AUDIO_BITRATE),
			MAX_SCREEN_SHARE_AUDIO_BITRATE_CEILING,
		),
		egress_max_bps: profile.defaults.egress_max_bps,
		class: traitClass,
		room_video_ceiling_bps: null,
		room_egress_budget_bps: null,
		room_ingress_budget_bps: null,
	};
	return {values};
}

interface CoreRules {
	enforcing: Array<VoiceQosPolicyRule>;
	observing: Array<VoiceQosPolicyRule>;
}

function matchedRules(input: VoiceQosInput, at: number): CoreRules {
	const enforcing: Array<VoiceQosPolicyRule> = [];
	const observing: Array<VoiceQosPolicyRule> = [];
	for (const rule of input.rules ?? []) {
		if (!voiceQosRuleActiveAt(rule, at) || !voiceQosRuleMatches(rule, input.session)) continue;
		(rule.mode === 'enforce' ? enforcing : observing).push(rule);
	}
	enforcing.sort((left, right) => compareRuleIds(left.rule_id, right.rule_id));
	observing.sort((left, right) => compareRuleIds(left.rule_id, right.rule_id));
	return {enforcing, observing};
}

interface CoreField {
	value: number | null;
	explain: VoiceQosFieldExplain;
}

interface Core {
	fields: Record<VoiceQosBoundedField, CoreField>;
	deny: number;
	denyRuleIds: Array<string>;
	trust: VoiceQosResolutionTrust;
	trustRuleIds: Array<string>;
	defaultMode: VoiceQosMode;
	modeRuleId: string | null;
	exemptions: Array<VoiceQosExemptableCapClass>;
}

function exemptionsOf(rules: ReadonlyArray<VoiceQosPolicyRule>): Set<VoiceQosExemptableCapClass> {
	const exemptions = new Set<VoiceQosExemptableCapClass>();
	for (const rule of rules) {
		if (rule.effect !== 'raise' || rule.subject.kind !== 'user') continue;
		for (const exempt of rule.exempt_caps) exemptions.add(exempt);
	}
	return exemptions;
}

function isExempted(rule: VoiceQosPolicyRule, exemptions: ReadonlySet<VoiceQosExemptableCapClass>): boolean {
	return (rule.cap_class === 'load' || rule.cap_class === 'room') && exemptions.has(rule.cap_class);
}

function entitlementSource(
	field: VoiceQosBoundedField,
	entitlement: VoiceQosEntitlementInput,
	higher: boolean,
): VoiceQosFieldExplain['entitlement_source'] {
	if (field === 'mic_max_bitrate_bps') return {limit_key: null, rule_id: null, matched_on: 'channel_bitrate'};
	const source = VOICE_QOS_FIELD_SOURCE[field as VoiceQosSessionNumericField];
	const video = source === 'screen' || source === 'camera';
	const key = higher && video ? 'feature_higher_video_quality' : FIELD_LIMIT_KEYS[field];
	if (key === undefined) return null;
	const trace = entitlement.trace?.[key];
	return {limit_key: key, rule_id: trace?.ruleId ?? null, matched_on: trace?.matchedOn ?? 'default'};
}

function computeCore(
	input: VoiceQosInput,
	entitlement: Entitlement,
	entitlementInput: VoiceQosEntitlementInput,
	rules: ReadonlyArray<VoiceQosPolicyRule>,
): Core {
	const profile = input.profile ?? VOICE_QOS_DEFAULT_PROFILE_POLICY;
	const exemptions = exemptionsOf(rules);
	let deny = 0;
	const denyRuleIds: Array<string> = [];
	const denyBySource = new Map<VoiceQosSource, string>();
	for (const rule of rules) {
		if (rule.effect !== 'cap' || !rule.fields.deny?.length || isExempted(rule, exemptions)) continue;
		for (const source of rule.fields.deny) {
			deny |= VOICE_QOS_DENY_BITS[source];
			if (!denyBySource.has(source)) denyBySource.set(source, rule.rule_id);
		}
		denyRuleIds.push(rule.rule_id);
	}
	const higher = entitlementInput.resolve('feature_higher_video_quality', 0) > 0;
	const fields = {} as Record<VoiceQosBoundedField, CoreField>;
	for (const field of BOUNDED_FIELDS) {
		fields[field] = computeField(field, input, entitlement, entitlementInput, rules, exemptions, denyBySource, higher);
	}
	let trust = profile.defaults.resolution_trust;
	const trustRuleIds: Array<string> = [];
	for (const rule of rules) {
		if (rule.fields.resolution_trust === undefined) continue;
		trust = strictestTrust(trust, rule.fields.resolution_trust);
		trustRuleIds.push(rule.rule_id);
	}
	let defaultMode = profile.mode;
	let modeRule: VoiceQosPolicyRule | null = null;
	for (const rule of rules) {
		if (rule.fields.mode === undefined) continue;
		if (modeRule === null) {
			modeRule = rule;
			continue;
		}
		const [subject, scope] = ruleSpecificity(rule);
		const [bestSubject, bestScope] = ruleSpecificity(modeRule);
		const more = subject > bestSubject || (subject === bestSubject && scope > bestScope);
		const tie = subject === bestSubject && scope === bestScope;
		if (more || (tie && voiceQosModeRank(rule.fields.mode) < voiceQosModeRank(modeRule.fields.mode ?? 'enforce'))) {
			modeRule = rule;
		}
	}
	if (modeRule?.fields.mode !== undefined) defaultMode = modeRule.fields.mode;
	return {
		fields,
		deny,
		denyRuleIds,
		trust,
		trustRuleIds,
		defaultMode,
		modeRuleId: modeRule?.rule_id ?? null,
		exemptions: [...exemptions].sort(),
	};
}

function computeField(
	field: VoiceQosBoundedField,
	input: VoiceQosInput,
	entitlement: Entitlement,
	entitlementInput: VoiceQosEntitlementInput,
	rules: ReadonlyArray<VoiceQosPolicyRule>,
	exemptions: ReadonlySet<VoiceQosExemptableCapClass>,
	denyBySource: ReadonlyMap<VoiceQosSource, string>,
	higher: boolean,
): CoreField {
	const isRoom = (VOICE_QOS_ROOM_FIELDS as ReadonlyArray<string>).includes(field);
	const entitled = entitlement.values[field];
	const raises: Array<VoiceQosRuleContribution> = [];
	const caps: Array<VoiceQosRuleContribution> = [];
	let raised: number | null = null;
	let capped: number | null = null;
	for (const rule of rules) {
		const value = rule.fields[field];
		if (value === undefined) continue;
		if (rule.effect === 'raise' && !isRoom) {
			raises.push({
				rule_id: rule.rule_id,
				value,
				mode: rule.mode,
				...(rule.bypass_community.includes(field as VoiceQosAudioField) ? {bypass_community: true} : {}),
			});
			raised = maxOrNull(raised, value);
			continue;
		}
		const exempted = !isRoom && isExempted(rule, exemptions);
		caps.push({
			rule_id: rule.rule_id,
			value,
			mode: rule.mode,
			...(rule.cap_class === null ? {} : {cap_class: rule.cap_class}),
			...(exempted ? {exempted: true} : {}),
		});
		if (!exempted) capped = minOrNull(capped, value);
	}
	const unboundedEntitlement = entitled === null && !isRoom;
	const base = unboundedEntitlement ? null : maxOrNull(entitled, raised);
	const raiseWins = base !== null && base !== entitled;
	const bypass = raiseWins && raises.some((raise) => raise.value === raised && raise.bypass_community === true);
	const community = field === 'mic_max_bitrate_bps' && !bypass ? entitlement.values.mic_max_bitrate_bps : null;
	const classBound = field === 'class' ? VOICE_QOS_CLASS_MAX : null;
	const node = minOrNull(input.nodeBounds?.[field] ?? null, classBound);
	const policy = minOrNull(minOrNull(base, capped), community);
	let value = policy === null && field !== 'class' ? null : minOrNull(policy, node);
	if (field === 'class' && value !== null) value = Math.max(value, VOICE_QOS_CLASS_MIN);
	const source = VOICE_QOS_FIELD_SOURCE[field as VoiceQosSessionNumericField];
	const denyRuleId = source === undefined ? null : (denyBySource.get(source) ?? null);
	const denied = denyRuleId !== null;
	const valueBeforeDeny = value;
	if (denied) value = 0;
	let winner: VoiceQosFieldExplain['winner'];
	if (denied) {
		winner = {kind: 'deny', rule_id: denyRuleId, value: 0};
	} else if (value === null) {
		winner = {kind: 'none', rule_id: null, value: null};
	} else if (capped !== null && capped === value) {
		const cap = caps.find((entry) => entry.exempted !== true && entry.value === value);
		winner = {kind: 'cap', rule_id: cap?.rule_id ?? null, value};
	} else if (community !== null && community === value) {
		winner = {kind: 'community', rule_id: null, value};
	} else if (raiseWins && base === value) {
		winner = {kind: 'raise', rule_id: raises.find((entry) => entry.value === value)?.rule_id ?? null, value};
	} else if (entitled !== null && entitled === value) {
		winner = {kind: 'entitlement', rule_id: null, value};
	} else {
		winner = {kind: 'node', rule_id: null, value};
	}
	return {
		value,
		explain: {
			entitlement: entitled,
			entitlement_source: entitlementSource(field, entitlementInput, higher),
			raises,
			caps,
			community,
			node,
			denied,
			raise_lifted: raiseWins,
			value_before_deny: valueBeforeDeny,
			value,
			winner,
		},
	};
}

function deriveHeight(pixels: number, longEdge: number): number {
	return Math.min(voiceQosHeightForPixels(pixels), voiceQosHeightForLongEdge(longEdge));
}

function videoLimits(core: Core, source: VoiceQosVideoSource, beforeDeny = false): VoiceQosVideoLimits {
	const read = (suffix: string): number => {
		const field = core.fields[`${source}_${suffix}` as VoiceQosBoundedField];
		return (beforeDeny ? field.explain.value_before_deny : field.value) ?? 0;
	};
	const pixels = read('max_pixels');
	const longEdge = read('max_long_edge');
	return {
		max_bitrate_bps: read('max_bitrate_bps'),
		max_framerate: read('max_framerate'),
		max_height: deriveHeight(pixels, longEdge),
		max_pixels: pixels,
		max_long_edge: longEdge,
		max_layers: read('max_layers'),
	};
}

function resolveTier(entitlement: VoiceQosEntitlementInput, core: Core): VoiceQosExplain['tier'] {
	for (const field of BOUNDED_FIELDS) {
		const source = VOICE_QOS_FIELD_SOURCE[field as VoiceQosSessionNumericField];
		if (source !== 'screen' && source !== 'camera') continue;
		const explain = core.fields[field].explain;
		if (!explain.raise_lifted) continue;
		const top = explain.raises
			.filter((raise) => raise.mode === 'enforce')
			.reduce((best, raise) => (raise.value > best.value ? raise : best));
		return {value: 'staff', limit_key: null, rule_id: top.rule_id};
	}
	let guildPerk: VoiceQosExplain['tier'] | null = null;
	for (const key of VIDEO_LIMIT_KEYS) {
		const trace = entitlement.trace?.[key];
		if (!trace || trace.value <= trace.baseline || trace.ruleId === null) continue;
		if (trace.matchedOn === 'trait' || trace.matchedOn === 'trait_and_guild_feature') {
			return {value: 'premium', limit_key: key, rule_id: trace.ruleId};
		}
		if (trace.matchedOn === 'guild_feature' && guildPerk === null) {
			guildPerk = {value: 'guild_perk', limit_key: key, rule_id: trace.ruleId};
		}
	}
	return guildPerk ?? {value: 'standard', limit_key: null, rule_id: null};
}

function reasonFor(field: CoreField, rules: ReadonlyArray<VoiceQosPolicyRule>): VoiceQosPublicReason | null {
	const winner = field.explain.winner;
	const ruleById = (id: string | null) => rules.find((rule) => rule.rule_id === id);
	switch (winner.kind) {
		case 'deny':
		case 'cap':
			return ruleById(winner.rule_id)?.public_reason ?? 'staff';
		case 'community':
			return 'channel';
		default:
			return null;
	}
}

function resolveReasons(core: Core, rules: ReadonlyArray<VoiceQosPolicyRule>): VoiceQosResolution['reasons'] {
	const reasons: VoiceQosResolution['reasons'] = {};
	for (const source of VOICE_QOS_SOURCES) {
		let reason: VoiceQosPublicReason = 'entitlement';
		for (const field of VOICE_QOS_SESSION_NUMERIC_FIELDS) {
			if (VOICE_QOS_FIELD_SOURCE[field] !== source) continue;
			const found = reasonFor(core.fields[field], rules);
			if (found !== null) {
				reason = found;
				break;
			}
		}
		reasons[source] = reason;
	}
	return reasons;
}

function resolveLabels(
	core: Core,
	tier: VoiceQosTier,
	rules: ReadonlyArray<VoiceQosPolicyRule>,
	validUntil: number | null,
): Array<string> {
	const labels: Array<string> = [];
	const add = (label: string) => {
		if (!labels.includes(label)) labels.push(label);
	};
	if (tier !== 'standard') add(tier);
	if (core.deny !== 0) add('deny');
	for (const field of BOUNDED_FIELDS) {
		const winner = core.fields[field].explain.winner;
		if (winner.kind === 'raise') add('staff_raise');
		if (winner.kind === 'community') add('channel');
		if (winner.kind === 'cap') {
			const capClass = rules.find((rule) => rule.rule_id === winner.rule_id)?.cap_class;
			add(`${capClass ?? 'staff'}_cap`);
		}
	}
	if (core.exemptions.length > 0) add('exempt');
	if (core.fields.mic_max_bitrate_bps.explain.raises.some((raise) => raise.bypass_community === true)) {
		if (core.fields.mic_max_bitrate_bps.explain.winner.kind === 'raise') add('bypass_community');
	}
	if (core.modeRuleId !== null) add('mode_rule');
	if (validUntil !== null) add('expiring');
	return labels.slice(0, VOICE_QOS_LABELS_MAX);
}

interface ResolvedAt {
	resolution: Omit<VoiceQosResolution, 'steps' | 'valid_until' | 'labels'>;
	rules: CoreRules;
	core: Core;
}

function resolveAt(input: VoiceQosInput, at: number): ResolvedAt {
	const premiumLapsed =
		input.premiumAccessEndsAt !== undefined &&
		input.premiumAccessEndsAt !== null &&
		input.premiumAccessEndsAt <= at &&
		input.entitlementWithoutPremium !== undefined;
	const entitlementInput = premiumLapsed ? input.entitlementWithoutPremium! : input.entitlement;
	const entitlement = resolveEntitlement(input, entitlementInput);
	const rules = matchedRules(input, at);
	const core = computeCore(input, entitlement, entitlementInput, rules.enforcing);
	if (rules.observing.length > 0) {
		const shadow = computeCore(input, entitlement, entitlementInput, [...rules.enforcing, ...rules.observing]);
		for (const field of BOUNDED_FIELDS) {
			core.fields[field].explain.observe_value = shadow.fields[field].value;
			for (const observed of shadow.fields[field].explain.raises) {
				if (observed.mode === 'observe') core.fields[field].explain.raises.push(observed);
			}
			for (const observed of shadow.fields[field].explain.caps) {
				if (observed.mode === 'observe') core.fields[field].explain.caps.push(observed);
			}
		}
	}
	const ceiling = input.ceilingMode ?? 'enforce';
	const tier = resolveTier(entitlementInput, core);
	const value = (field: VoiceQosBoundedField): number | null => core.fields[field].value;
	return {
		rules,
		core,
		resolution: {
			class: value('class') ?? VOICE_QOS_CLASS_LIMIT_DEFAULT,
			screen: videoLimits(core, 'screen'),
			camera: videoLimits(core, 'camera'),
			limits_before_deny: {
				screen: videoLimits(core, 'screen', true),
				camera: videoLimits(core, 'camera', true),
				audio: {
					mic_max_bitrate_bps: core.fields.mic_max_bitrate_bps.explain.value_before_deny ?? 0,
					screen_audio_max_bitrate_bps: core.fields.screen_audio_max_bitrate_bps.explain.value_before_deny ?? 0,
				},
			},
			audio: {
				mic_max_bitrate_bps: value('mic_max_bitrate_bps') ?? 0,
				screen_audio_max_bitrate_bps: value('screen_audio_max_bitrate_bps') ?? 0,
			},
			egress_max_bps: value('egress_max_bps'),
			room: {
				video_ceiling_bps: value('room_video_ceiling_bps'),
				egress_budget_bps: value('room_egress_budget_bps'),
				ingress_budget_bps: value('room_ingress_budget_bps'),
			},
			resolution_trust: core.trust,
			deny: core.deny,
			mode: minMode(ceiling, core.defaultMode),
			tier: tier.value,
			reasons: resolveReasons(core, rules.enforcing),
			explain: {
				matched_rule_ids: rules.enforcing.map((rule) => rule.rule_id),
				observe_rule_ids: rules.observing.map((rule) => rule.rule_id),
				exemptions: core.exemptions,
				fields: Object.fromEntries(BOUNDED_FIELDS.map((field) => [field, core.fields[field].explain])) as Record<
					VoiceQosBoundedField,
					VoiceQosFieldExplain
				>,
				trust: {value: core.trust, rule_ids: core.trustRuleIds},
				mode: {
					ceiling,
					default: core.defaultMode,
					source_rule_id: core.modeRuleId,
					value: minMode(ceiling, core.defaultMode),
				},
				deny: {mask: core.deny, rule_ids: core.denyRuleIds},
				tier,
			},
		},
	};
}

function changeTimes(input: VoiceQosInput, rules: CoreRules): Array<number> {
	const times = new Set<number>();
	if (
		input.premiumAccessEndsAt !== undefined &&
		input.premiumAccessEndsAt !== null &&
		input.premiumAccessEndsAt > input.now
	) {
		times.add(input.premiumAccessEndsAt);
	}
	for (const rule of rules.enforcing) {
		if (rule.expires_at !== null && rule.expires_at > input.now) times.add(rule.expires_at);
	}
	return [...times].sort((left, right) => left - right);
}

export function resolveVoiceQos(input: VoiceQosInput): VoiceQosResolution {
	const current = resolveAt(input, input.now);
	const times = changeTimes(input, current.rules);
	const validUntil = times[0] ?? null;
	const steps: Array<VoiceQosStep> = [];
	let previous = projectVoiceQosClaimBody(current.resolution);
	for (const at of times) {
		if (steps.length >= VOICE_QOS_STEPS_MAX) break;
		const next = projectVoiceQosClaimBody(resolveAt(input, at).resolution);
		const diff = diffVoiceQosClaimBody(previous, next);
		if (Object.keys(diff).length === 0) continue;
		steps.push({at, diff});
		previous = next;
	}
	return {
		...current.resolution,
		labels: resolveLabels(current.core, current.resolution.tier, current.rules.enforcing, validUntil),
		valid_until: validUntil,
		steps,
	};
}

function positive(value: number): number | undefined {
	return value > 0 ? value : undefined;
}

function claimVideo(limits: VoiceQosVideoLimits): VoiceQosClaimVideo {
	return withoutUndefined({
		b: positive(limits.max_bitrate_bps),
		f: positive(limits.max_framerate),
		p: positive(limits.max_pixels),
		e: positive(limits.max_long_edge),
		l: positive(limits.max_layers),
	});
}

function withoutUndefined<T extends object>(value: T): T {
	return Object.fromEntries(Object.entries(value).filter(([, entry]) => entry !== undefined)) as T;
}

export function projectVoiceQosClaimBody(
	resolution: Pick<VoiceQosResolution, 'class' | 'mode' | 'tier' | 'limits_before_deny' | 'deny' | 'resolution_trust'>,
): VoiceQosClaimBody {
	const limits = resolution.limits_before_deny;
	return {
		c: resolution.class,
		m: MODE_CODES[resolution.mode],
		t: TIER_CODES[resolution.tier],
		s: claimVideo(limits.screen),
		k: claimVideo(limits.camera),
		a: withoutUndefined({
			m: positive(limits.audio.mic_max_bitrate_bps),
			s: positive(limits.audio.screen_audio_max_bitrate_bps),
		}),
		x: resolution.deny,
		r: TRUST_CODES[resolution.resolution_trust],
	};
}

function diffLeaves<T extends object>(previous: T, next: T): T | undefined {
	const diff: Record<string, unknown> = {};
	for (const [key, value] of Object.entries(next)) {
		if (value !== undefined && (previous as Record<string, unknown>)[key] !== value) diff[key] = value;
	}
	return Object.keys(diff).length === 0 ? undefined : (diff as T);
}

export function diffVoiceQosClaimBody(previous: VoiceQosClaimBody, next: VoiceQosClaimBody): VoiceQosClaimDiff {
	return withoutUndefined({
		c: previous.c === next.c ? undefined : next.c,
		m: previous.m === next.m ? undefined : next.m,
		t: previous.t === next.t ? undefined : next.t,
		s: diffLeaves(previous.s, next.s),
		k: diffLeaves(previous.k, next.k),
		a: diffLeaves(previous.a, next.a),
		x: previous.x === next.x ? undefined : next.x,
		r: previous.r === next.r ? undefined : next.r,
	});
}

export function canonicalVoiceQosJson(value: unknown): string {
	if (Array.isArray(value)) return `[${value.map(canonicalVoiceQosJson).join(',')}]`;
	if (value !== null && typeof value === 'object') {
		const entries = Object.entries(value as Record<string, unknown>)
			.filter(([, entry]) => entry !== undefined)
			.sort(([left], [right]) => compareCodeUnits(left, right));
		return `{${entries.map(([key, entry]) => `${canonicalVoiceQosString(key)}:${canonicalVoiceQosJson(entry)}`).join(',')}}`;
	}
	if (typeof value === 'number' && !Number.isSafeInteger(value)) {
		throw new Error('Voice quality claims have integers only');
	}
	if (typeof value === 'string') return canonicalVoiceQosString(value);
	return JSON.stringify(value);
}

function canonicalVoiceQosString(value: string): string {
	for (let index = 0; index < value.length; index += 1) {
		if (value.charCodeAt(index) > 0x7f) throw new Error('Voice quality claims have ASCII strings only');
	}
	return JSON.stringify(value);
}

export interface VoiceQosClaimContent extends VoiceQosClaimBody {
	v: number;
	u: number;
	st: Array<{at: number; d: VoiceQosClaimDiff}>;
}

export interface VoiceQosClaim extends VoiceQosClaimContent {
	ver: [number, number];
	dg: string;
	rm?: VoiceQosClaimRoomSeed;
}

export function projectVoiceQosClaimContent(
	resolution: VoiceQosResolution,
	stepLimit: number = VOICE_QOS_STEPS_MAX,
): VoiceQosClaimContent {
	const steps = resolution.steps.slice(0, stepLimit);
	return {
		v: VOICE_QOS_CLAIM_VERSION,
		...projectVoiceQosClaimBody(resolution),
		u: steps[0]?.at ?? 0,
		st: steps.map((step) => ({at: step.at, d: step.diff})),
	};
}

export interface VoiceQosRoomSeedInput {
	rv: [number, number];
	mode?: VoiceQosMode | null;
}

export function projectVoiceQosRoomSeed(room: VoiceQosRoomPolicy, seed: VoiceQosRoomSeedInput): VoiceQosClaimRoomSeed {
	return withoutUndefined({
		rv: seed.rv,
		vc: room.video_ceiling_bps ?? undefined,
		eb: room.egress_budget_bps ?? undefined,
		ib: room.ingress_budget_bps ?? undefined,
		m: seed.mode ? MODE_CODES[seed.mode] : undefined,
	});
}

export function projectVoiceQosClaim(
	resolution: VoiceQosResolution,
	ver: [number, number],
	digest: (content: VoiceQosClaimContent) => string,
	roomSeed?: VoiceQosRoomSeedInput,
): VoiceQosClaim {
	for (let stepLimit = Math.min(resolution.steps.length, VOICE_QOS_STEPS_MAX); ; stepLimit -= 1) {
		const content = projectVoiceQosClaimContent(resolution, stepLimit);
		const claim: VoiceQosClaim = {
			...content,
			ver,
			dg: digest(content),
			...(roomSeed === undefined ? {} : {rm: projectVoiceQosRoomSeed(resolution.room, roomSeed)}),
		};
		if (stepLimit === 0 || canonicalVoiceQosJson(claim).length <= VOICE_QOS_CLAIM_BYTES_MAX) return claim;
	}
}

export interface VoiceMediaCapsProjection {
	screen_max_bitrate_bps: number;
	screen_max_framerate: number;
	screen_max_height: number;
	camera_max_framerate: number;
	camera_max_height: number;
}

export function projectVoiceMediaCaps(
	resolution: Pick<VoiceQosResolution, 'screen' | 'camera'>,
): VoiceMediaCapsProjection {
	return {
		screen_max_bitrate_bps: resolution.screen.max_bitrate_bps,
		screen_max_framerate: resolution.screen.max_framerate,
		screen_max_height: resolution.screen.max_height,
		camera_max_framerate: resolution.camera.max_framerate,
		camera_max_height: resolution.camera.max_height,
	};
}
