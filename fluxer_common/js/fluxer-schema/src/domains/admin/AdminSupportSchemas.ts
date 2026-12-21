// SPDX-License-Identifier: AGPL-3.0-or-later

import {isCountryCode} from '@fluxer/constants/src/CountryCodes';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {LocaleSchema} from '@fluxer/schema/src/primitives/LocaleSchema';
import {
	createNamedStringLiteralUnion,
	SnowflakeStringType,
	SnowflakeType,
} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {z} from 'zod';

export const SUPPORT_TOPICS = [
	'suicide_self_harm',
	'mental_health',
	'eating_disorders',
	'abuse',
	'child_exploitation',
	'substance_use',
] as const;

export type SupportTopic = (typeof SUPPORT_TOPICS)[number];

export const SupportTopicSchema = createNamedStringLiteralUnion<SupportTopic>(
	[
		['suicide_self_harm', 'SUICIDE_SELF_HARM', 'Suicide and self-harm'],
		['mental_health', 'MENTAL_HEALTH', 'Mental health in general'],
		['eating_disorders', 'EATING_DISORDERS', 'Eating disorders'],
		['abuse', 'ABUSE', 'Abuse and domestic violence'],
		['child_exploitation', 'CHILD_EXPLOITATION', 'Sexual exploitation of a young person, for the young person'],
		['substance_use', 'SUBSTANCE_USE', 'Drugs and alcohol'],
	],
	'The situation the support resources are for',
);

export const SupportResourcesReasonSchema = createNamedStringLiteralUnion<SupportResourcesReason>(
	[
		[
			'concern',
			'CONCERN',
			'Someone was worried about the person, said when the message closes a report or starts from a reported message',
		],
		['check_in', 'CHECK_IN', 'The team checks in without saying anyone was worried'],
	],
	'How the message opens',
);

export type SupportResourcesReason = 'concern' | 'check_in';

export const SupportCountrySourceSchema = createNamedStringLiteralUnion(
	[
		['last_sign_in_ip', 'LAST_SIGN_IN_IP', 'The location of the address the account was last active from'],
		['session_ip', 'SESSION_IP', 'The location of the newest signed-in session that has one'],
		['language', 'LANGUAGE', 'The region of the account language'],
		['unknown', 'UNKNOWN', 'No country could be worked out'],
		['staff', 'STAFF', 'Chosen by the staff member'],
	],
	'Where the country came from',
);

export type SupportCountrySource = z.infer<typeof SupportCountrySourceSchema>;

export const SupportResourcesBlockedReasonSchema = createNamedStringLiteralUnion(
	[
		['system_dms_hidden', 'SYSTEM_DMS_HIDDEN', 'The instance has direct messages turned off'],
		['user_deleted', 'USER_DELETED', 'The account is deleted'],
		['bot', 'BOT', 'The account is a bot'],
		['system_user', 'SYSTEM_USER', 'The account is a system account'],
		['no_helplines', 'NO_HELPLINES', 'No helpline is picked for the message'],
	],
	'Why the support message cannot be sent',
);

export type SupportResourcesBlockedReason = z.infer<typeof SupportResourcesBlockedReasonSchema>;

const SupportCountryCode = z
	.string()
	.regex(/^[A-Z]{2}$/u)
	.refine(isCountryCode)
	.describe('ISO 3166-1 alpha-2 country code');

const SupportHelplineIdType = z.string().regex(/^[a-z0-9_]{1,64}$/u);

const HelplineIdListQuery = z
	.string()
	.max(2048)
	.transform((value, ctx) => {
		const ids = [...new Set(value.split(',').map((part) => part.trim()))].filter((part) => part.length > 0);
		if (ids.some((id) => !SupportHelplineIdType.safeParse(id).success)) {
			ctx.addIssue({code: 'custom', message: ValidationErrorCodes.SUPPORT_RESOURCES_HELPLINE_INVALID});
			return z.NEVER;
		}
		return ids;
	});

export const SupportResourcesQuery = z.object({
	topic: SupportTopicSchema.default('suicide_self_harm'),
	reason: SupportResourcesReasonSchema.default('check_in'),
	country: z
		.union([SupportCountryCode, z.literal('unknown')])
		.optional()
		.describe('Use this country instead of the detected one, or unknown for none'),
	language: LocaleSchema.optional().describe('The language of the message, by default the account language'),
	helpline_ids: HelplineIdListQuery.nullable()
		.optional()
		.describe('Comma list of the helplines to put in the message, by default every one that fits. Empty for none'),
});

export type SupportResourcesQuery = z.infer<typeof SupportResourcesQuery>;

const SupportHelplineResponse = z.object({
	id: z.string().describe('Stable ID of the helpline'),
	name: z.string().describe('The service name in its own language'),
	languages: z.array(z.string()).describe('Languages the service works in'),
	phone: z.string().nullable().describe('Phone number as the service shows it to local callers'),
	sms: z
		.object({
			number: z.string().describe('Number to text'),
			keyword: z.string().nullable().describe('Word to text, if the service needs one'),
		})
		.nullable()
		.describe('How to text the service'),
	chat_url: z.string().nullable().describe('Web chat address'),
	web_url: z.string().describe('Website address'),
	open: z
		.enum(['always', 'scheduled'])
		.nullable()
		.describe('always when open 24 hours, scheduled when open at set times, null for a website'),
	hours: z.string().nullable().describe('Opening times in English, when open is scheduled'),
	audience: z.enum(['everyone', 'young_people']).describe('Who the service is for'),
	fallback: z
		.boolean()
		.describe('Whether this is a general crisis line listed because the country has no line for the topic'),
});

const SupportOpenReportResponse = z.object({
	report_id: SnowflakeStringType,
	reason: z.string().nullable().describe('The report reason key'),
	reason_label: z.string().nullable().describe('The report reason label'),
	reported_at: z.iso.datetime(),
	wellbeing: z.boolean().describe('Whether the reporter was worried about the person'),
});

export const SupportResourcesResponse = z.object({
	user: z.object({
		id: SnowflakeStringType,
		username: z.string(),
		locale: z.string().nullable(),
		deleted: z.boolean(),
		bot: z.boolean(),
	}),
	detected_country: z.object({
		country: z.string().nullable().describe('The detected country code, or null'),
		source: SupportCountrySourceSchema,
	}),
	country: z.string().nullable().describe('The country the helplines are for, or null for none'),
	topic: SupportTopicSchema,
	reason: SupportResourcesReasonSchema,
	language: LocaleSchema,
	helplines: z.array(SupportHelplineResponse).describe('Every helpline that fits, national lines first'),
	selected_helpline_ids: z.array(z.string()).describe('The helplines in the message'),
	listed_countries: z.array(z.string()).describe('Countries with national helplines in the directory'),
	emergency_number: z.string().nullable().describe('The emergency number for the country and topic, or null'),
	content: z.string().describe('The message in the chosen language'),
	content_en: z.string().nullable().describe('The message in English, or null when it is already in English'),
	can_send: z.boolean(),
	blocked_reason: SupportResourcesBlockedReasonSchema.nullable(),
	last_sent_at: z.iso
		.datetime()
		.nullable()
		.describe('When a support message last went to the account in the last 24 hours, or null'),
	open_reports: z
		.array(SupportOpenReportResponse)
		.nullable()
		.describe(
			'Open reports about the account and its messages that can close as support offered, newest first. Null without report:view',
		),
});

export type SupportResourcesResponse = z.infer<typeof SupportResourcesResponse>;

export const SendSupportResourcesRequest = z.object({
	topic: SupportTopicSchema,
	reason: SupportResourcesReasonSchema,
	country: SupportCountryCode.nullable().describe('The country the helplines are for, or null for none'),
	language: LocaleSchema,
	helpline_ids: z.array(SupportHelplineIdType).max(50).describe('The helplines in the message, at least one'),
	content: z
		.string()
		.min(1)
		.max(4000)
		.describe('The message to send. It counts as edited when it differs from the message these options build'),
	message_id: SnowflakeType.optional().describe('The reported message the staff member started from'),
	resolve_report_ids: z
		.array(SnowflakeType)
		.max(25)
		.default([])
		.describe('Open reports about the account to close as support offered'),
});

export type SendSupportResourcesRequest = z.infer<typeof SendSupportResourcesRequest>;

export const SendSupportResourcesResponse = z.object({
	sent: z.literal(true),
	resolved_report_ids: z.array(SnowflakeStringType),
	failed_report_ids: z.array(SnowflakeStringType),
});

export type SendSupportResourcesResponse = z.infer<typeof SendSupportResourcesResponse>;
