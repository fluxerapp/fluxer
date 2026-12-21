// SPDX-License-Identifier: AGPL-3.0-or-later

import {isCountryCode} from '@fluxer/constants/src/CountryCodes';
import {SUPPORT_TOPICS, type SupportTopic} from '@fluxer/schema/src/domains/admin/AdminSupportSchemas';

export const INTERNATIONAL = 'INTL';

export const WEEKDAYS = ['mon', 'tue', 'wed', 'thu', 'fri', 'sat', 'sun'] as const;

export type Weekday = (typeof WEEKDAYS)[number];

export interface OpeningSlot {
	days: ReadonlyArray<Weekday>;
	opens: string;
	closes: string;
}

export type HelplineHours = 'always' | {slots: ReadonlyArray<OpeningSlot>; time_zone: string | null};

export type SupportRecipient = 'adult' | 'young_person';

export interface Helpline {
	id: string;
	name: string;
	countries: ReadonlyArray<string>;
	topics: ReadonlyArray<SupportTopic>;
	languages: ReadonlyArray<string>;
	phone: string | null;
	sms: {number: string; keyword: string | null} | null;
	chat_url: string | null;
	web_url: string;
	hours: HelplineHours | null;
	audience: 'everyone' | 'young_people';
	source_url: string;
	verified_at: string;
}

export interface HelplineMatch extends Helpline {
	fallback: boolean;
}

const GENERAL_TOPICS: ReadonlyArray<SupportTopic> = ['suicide_self_harm', 'mental_health'];

export const SUPPORT_DIRECTORY: ReadonlyArray<Helpline> = [
	{
		id: 'intl_find_a_helpline',
		name: 'Find A Helpline',
		countries: [INTERNATIONAL],
		topics: SUPPORT_TOPICS,
		languages: ['en'],
		phone: null,
		sms: null,
		chat_url: null,
		web_url: 'https://findahelpline.com',
		hours: null,
		audience: 'everyone',
		source_url: 'https://findahelpline.com',
		verified_at: '2026-12-21',
	},
	{
		id: 'intl_child_helpline_international',
		name: 'Child Helpline International',
		countries: [INTERNATIONAL],
		topics: ['child_exploitation'],
		languages: ['en'],
		phone: null,
		sms: null,
		chat_url: null,
		web_url: 'https://childhelplineinternational.org/helplines/',
		hours: null,
		audience: 'young_people',
		source_url: 'https://childhelplineinternational.org/helplines/',
		verified_at: '2026-12-21',
	},
	{
		id: 'us_988_lifeline',
		name: '988 Suicide & Crisis Lifeline',
		countries: ['US'],
		topics: GENERAL_TOPICS,
		languages: ['en', 'es'],
		phone: '988',
		sms: {number: '988', keyword: null},
		chat_url: 'https://chat.988lifeline.org/',
		web_url: 'https://988lifeline.org',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://988lifeline.org/',
		verified_at: '2026-12-21',
	},
	{
		id: 'us_domestic_violence_hotline',
		name: 'National Domestic Violence Hotline',
		countries: ['US'],
		topics: ['abuse'],
		languages: ['en', 'es'],
		phone: '1-800-799-7233',
		sms: {number: '88788', keyword: 'START'},
		chat_url: null,
		web_url: 'https://www.thehotline.org',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://www.thehotline.org/',
		verified_at: '2026-12-21',
	},
	{
		id: 'us_childhelp',
		name: 'Childhelp National Child Abuse Hotline',
		countries: ['US'],
		topics: ['abuse', 'child_exploitation'],
		languages: ['en', 'es'],
		phone: '1-800-422-4453',
		sms: {number: '1-800-422-4453', keyword: 'GO'},
		chat_url: null,
		web_url: 'https://www.childhelphotline.org',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://www.childhelphotline.org/',
		verified_at: '2026-12-21',
	},
	{
		id: 'us_samhsa_helpline',
		name: 'SAMHSA National Helpline',
		countries: ['US'],
		topics: ['substance_use', 'mental_health'],
		languages: ['en', 'es'],
		phone: '1-800-662-4357',
		sms: null,
		chat_url: null,
		web_url: 'https://www.samhsa.gov/find-help/helplines/national-helpline',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://www.samhsa.gov/find-help/helplines/national-helpline',
		verified_at: '2026-12-21',
	},
	{
		id: 'gb_samaritans',
		name: 'Samaritans',
		countries: ['GB', 'IE'],
		topics: GENERAL_TOPICS,
		languages: ['en', 'cy'],
		phone: '116 123',
		sms: null,
		chat_url: null,
		web_url: 'https://www.samaritans.org',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://www.samaritans.org/how-we-can-help/contact-samaritan/',
		verified_at: '2026-12-21',
	},
	{
		id: 'gb_shout',
		name: 'Shout',
		countries: ['GB'],
		topics: GENERAL_TOPICS,
		languages: ['en'],
		phone: null,
		sms: {number: '85258', keyword: 'SHOUT'},
		chat_url: null,
		web_url: 'https://giveusashout.org',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://giveusashout.org/get-help/',
		verified_at: '2026-12-21',
	},
	{
		id: 'gb_childline',
		name: 'Childline',
		countries: ['GB'],
		topics: ['abuse', 'child_exploitation'],
		languages: ['en', 'cy'],
		phone: '0800 1111',
		sms: null,
		chat_url: null,
		web_url: 'https://www.childline.org.uk',
		hours: 'always',
		audience: 'young_people',
		source_url: 'https://www.childline.org.uk/get-support/contacting-childline/',
		verified_at: '2026-12-21',
	},
	{
		id: 'gb_beat',
		name: 'Beat',
		countries: ['GB'],
		topics: ['eating_disorders'],
		languages: ['en'],
		phone: '0808 801 0677',
		sms: null,
		chat_url:
			'https://www.beateatingdisorders.org.uk/get-information-and-support/get-help-for-myself/support-now/one-to-one-web-chat/',
		web_url: 'https://www.beateatingdisorders.org.uk',
		hours: {slots: [{days: WEEKDAYS.slice(0, 5), opens: '15:00', closes: '20:00'}], time_zone: null},
		audience: 'everyone',
		source_url:
			'https://www.beateatingdisorders.org.uk/get-information-and-support/get-help-for-myself/i-need-support-now/helplines/',
		verified_at: '2026-12-21',
	},
	{
		id: 'gb_domestic_abuse_helpline',
		name: 'National Domestic Abuse Helpline',
		countries: ['GB'],
		topics: ['abuse'],
		languages: ['en'],
		phone: '0808 2000 247',
		sms: null,
		chat_url: null,
		web_url: 'https://www.nationaldahelpline.org.uk',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://www.nationaldahelpline.org.uk/',
		verified_at: '2026-12-21',
	},
	{
		id: 'gb_frank',
		name: 'FRANK',
		countries: ['GB'],
		topics: ['substance_use'],
		languages: ['en'],
		phone: '0300 123 6600',
		sms: {number: '82111', keyword: null},
		chat_url: null,
		web_url: 'https://www.talktofrank.com',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://www.talktofrank.com/contact-frank',
		verified_at: '2026-12-21',
	},
	{
		id: 'ie_childline',
		name: 'Childline',
		countries: ['IE'],
		topics: ['abuse', 'child_exploitation'],
		languages: ['en'],
		phone: '1800 66 66 66',
		sms: null,
		chat_url: null,
		web_url: 'https://www.childline.ie',
		hours: 'always',
		audience: 'young_people',
		source_url: 'https://www.childline.ie/',
		verified_at: '2026-12-21',
	},
	{
		id: 'ie_womens_aid',
		name: "Women's Aid",
		countries: ['IE'],
		topics: ['abuse'],
		languages: ['en'],
		phone: '1800 341 900',
		sms: null,
		chat_url: null,
		web_url: 'https://www.womensaid.ie',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://www.womensaid.ie/',
		verified_at: '2026-12-21',
	},
	{
		id: 'ie_bodywhys',
		name: 'Bodywhys',
		countries: ['IE'],
		topics: ['eating_disorders'],
		languages: ['en'],
		phone: '01 2107906',
		sms: null,
		chat_url: null,
		web_url: 'https://www.bodywhys.ie',
		hours: {
			slots: [
				{days: ['mon', 'wed', 'sun'], opens: '19:30', closes: '21:30'},
				{days: ['tue', 'thu', 'fri', 'sat'], opens: '10:30', closes: '12:30'},
			],
			time_zone: null,
		},
		audience: 'everyone',
		source_url: 'https://www.bodywhys.ie/supports-services/helpline/',
		verified_at: '2026-12-21',
	},
	{
		id: 'se_mind_sjalvmordslinjen',
		name: 'Mind Självmordslinjen',
		countries: ['SE'],
		topics: GENERAL_TOPICS,
		languages: ['sv'],
		phone: '90101',
		sms: null,
		chat_url: null,
		web_url: 'https://mind.se',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://mind.se/en/are-you-experiencing-suicidal-thoughts/',
		verified_at: '2026-12-21',
	},
	{
		id: 'se_bris',
		name: 'Bris',
		countries: ['SE'],
		topics: ['abuse', 'child_exploitation'],
		languages: ['sv'],
		phone: '116 111',
		sms: {number: '116 111', keyword: null},
		chat_url: null,
		web_url: 'https://www.bris.se',
		hours: 'always',
		audience: 'young_people',
		source_url: 'https://www.bris.se/for-barn-och-unga/',
		verified_at: '2026-12-21',
	},
	{
		id: 'se_kvinnofridslinjen',
		name: 'Kvinnofridslinjen',
		countries: ['SE'],
		topics: ['abuse'],
		languages: ['sv'],
		phone: '116 016',
		sms: null,
		chat_url: null,
		web_url: 'https://kvinnofridslinjen.se',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://kvinnofridslinjen.se/',
		verified_at: '2026-12-21',
	},
	{
		id: 'se_alkoholhjalpen',
		name: 'Alkoholhjälpen',
		countries: ['SE'],
		topics: ['substance_use'],
		languages: ['sv'],
		phone: '020-84 44 48',
		sms: null,
		chat_url: null,
		web_url: 'https://alkoholhjalpen.se',
		hours: {
			slots: [
				{days: WEEKDAYS.slice(0, 4), opens: '11:00', closes: '19:00'},
				{days: ['fri'], opens: '11:00', closes: '16:00'},
			],
			time_zone: null,
		},
		audience: 'everyone',
		source_url: 'https://alkoholhjalpen.se/',
		verified_at: '2026-12-21',
	},
	{
		id: 'de_telefonseelsorge',
		name: 'TelefonSeelsorge',
		countries: ['DE'],
		topics: GENERAL_TOPICS,
		languages: ['de'],
		phone: '0800 1110111',
		sms: null,
		chat_url: 'https://www.telefonseelsorge.de/chat/',
		web_url: 'https://www.telefonseelsorge.de',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://www.telefonseelsorge.de/',
		verified_at: '2026-12-21',
	},
	{
		id: 'de_nummer_gegen_kummer',
		name: 'Nummer gegen Kummer',
		countries: ['DE'],
		topics: ['abuse', 'child_exploitation'],
		languages: ['de'],
		phone: '116 111',
		sms: null,
		chat_url: null,
		web_url: 'https://www.nummergegenkummer.de',
		hours: {slots: [{days: WEEKDAYS.slice(0, 6), opens: '14:00', closes: '20:00'}], time_zone: null},
		audience: 'young_people',
		source_url: 'https://www.nummergegenkummer.de/',
		verified_at: '2026-12-21',
	},
	{
		id: 'de_hilfetelefon_gewalt_gegen_frauen',
		name: 'Hilfetelefon Gewalt gegen Frauen',
		countries: ['DE'],
		topics: ['abuse'],
		languages: ['de'],
		phone: '116 016',
		sms: null,
		chat_url: null,
		web_url: 'https://www.hilfetelefon.de',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://www.hilfetelefon.de/',
		verified_at: '2026-12-21',
	},
	{
		id: 'de_hilfe_telefon_sexueller_missbrauch',
		name: 'Hilfe-Telefon Sexueller Missbrauch',
		countries: ['DE'],
		topics: ['abuse', 'child_exploitation'],
		languages: ['de'],
		phone: '0800 22 55 530',
		sms: null,
		chat_url: null,
		web_url: 'https://www.hilfe-portal-missbrauch.de',
		hours: {
			slots: [
				{days: ['mon', 'wed', 'fri'], opens: '09:00', closes: '14:00'},
				{days: ['tue', 'thu'], opens: '15:00', closes: '20:00'},
			],
			time_zone: null,
		},
		audience: 'everyone',
		source_url: 'https://www.hilfe-portal-missbrauch.de/hilfe-telefon',
		verified_at: '2026-12-21',
	},
	{
		id: 'fr_3114',
		name: '3114',
		countries: ['FR'],
		topics: ['suicide_self_harm'],
		languages: ['fr'],
		phone: '3114',
		sms: null,
		chat_url: null,
		web_url: 'https://3114.fr',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://3114.fr/',
		verified_at: '2026-12-21',
	},
	{
		id: 'fr_sos_amitie',
		name: 'SOS Amitié',
		countries: ['FR'],
		topics: GENERAL_TOPICS,
		languages: ['fr'],
		phone: '09 72 39 40 50',
		sms: null,
		chat_url: null,
		web_url: 'https://www.sosamitie.org',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://sante.gouv.fr/que-faire-et-qui-sadresser-face-une-crise-suicidaire',
		verified_at: '2026-12-21',
	},
	{
		id: 'fr_3919',
		name: '3919 Violences Femmes Info',
		countries: ['FR'],
		topics: ['abuse'],
		languages: ['fr'],
		phone: '3919',
		sms: null,
		chat_url: null,
		web_url: 'https://arretonslesviolences.gouv.fr',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://arretonslesviolences.gouv.fr/besoin-d-aide/violences-au-sein-du-couple',
		verified_at: '2026-12-21',
	},
	{
		id: 'fr_119',
		name: '119 Allô Enfance en Danger',
		countries: ['FR'],
		topics: ['abuse', 'child_exploitation'],
		languages: ['fr'],
		phone: '119',
		sms: null,
		chat_url: null,
		web_url: 'https://www.allo119.gouv.fr',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://www.allo119.gouv.fr/',
		verified_at: '2026-12-21',
	},
	{
		id: 'fr_3018',
		name: '3018',
		countries: ['FR'],
		topics: ['child_exploitation'],
		languages: ['fr'],
		phone: '3018',
		sms: null,
		chat_url: null,
		web_url: 'https://www.e-enfance.org/numero-3018/',
		hours: {slots: [{days: WEEKDAYS, opens: '09:00', closes: '23:00'}], time_zone: null},
		audience: 'young_people',
		source_url: 'https://www.e-enfance.org/numero-3018/',
		verified_at: '2026-12-21',
	},
	{
		id: 'fr_drogues_info_service',
		name: 'Drogues Info Service',
		countries: ['FR'],
		topics: ['substance_use'],
		languages: ['fr'],
		phone: '0 800 23 13 13',
		sms: null,
		chat_url: null,
		web_url: 'https://www.drogues-info-service.fr',
		hours: {slots: [{days: WEEKDAYS, opens: '08:00', closes: '02:00'}], time_zone: null},
		audience: 'everyone',
		source_url: 'https://drogues-info-service.fr/Vos-Questions-Nos-Reponses/Appel-telephonique2',
		verified_at: '2026-12-21',
	},
	{
		id: 'au_lifeline',
		name: 'Lifeline',
		countries: ['AU'],
		topics: GENERAL_TOPICS,
		languages: ['en'],
		phone: '13 11 14',
		sms: {number: '0477 13 11 14', keyword: null},
		chat_url: null,
		web_url: 'https://www.lifeline.org.au',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://www.lifeline.org.au/',
		verified_at: '2026-12-21',
	},
	{
		id: 'au_beyond_blue',
		name: 'Beyond Blue',
		countries: ['AU'],
		topics: ['mental_health'],
		languages: ['en'],
		phone: '1300 22 4636',
		sms: null,
		chat_url: null,
		web_url: 'https://www.beyondblue.org.au',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://www.beyondblue.org.au/get-support/talk-to-a-counsellor',
		verified_at: '2026-12-21',
	},
	{
		id: 'au_kids_helpline',
		name: 'Kids Helpline',
		countries: ['AU'],
		topics: ['abuse', 'child_exploitation'],
		languages: ['en'],
		phone: '1800 55 1800',
		sms: null,
		chat_url: null,
		web_url: 'https://kidshelpline.com.au',
		hours: 'always',
		audience: 'young_people',
		source_url: 'https://kidshelpline.com.au/',
		verified_at: '2026-12-21',
	},
	{
		id: 'au_1800respect',
		name: '1800RESPECT',
		countries: ['AU'],
		topics: ['abuse'],
		languages: ['en'],
		phone: '1800 737 732',
		sms: {number: '0458 737 732', keyword: null},
		chat_url: null,
		web_url: 'https://www.1800respect.org.au',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://www.1800respect.org.au/',
		verified_at: '2026-12-21',
	},
	{
		id: 'au_butterfly',
		name: 'Butterfly National Helpline',
		countries: ['AU'],
		topics: ['eating_disorders'],
		languages: ['en'],
		phone: '1800 33 4673',
		sms: null,
		chat_url: null,
		web_url: 'https://butterfly.org.au',
		hours: {slots: [{days: WEEKDAYS, opens: '08:00', closes: '00:00'}], time_zone: 'Australia/Sydney'},
		audience: 'everyone',
		source_url: 'https://butterfly.org.au/',
		verified_at: '2026-12-21',
	},
	{
		id: 'au_alcohol_drug_hotline',
		name: 'National Alcohol and Other Drug Hotline',
		countries: ['AU'],
		topics: ['substance_use'],
		languages: ['en'],
		phone: '1800 250 015',
		sms: null,
		chat_url: null,
		web_url: 'https://www.health.gov.au/contacts/national-alcohol-and-other-drug-hotline',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://www.health.gov.au/contacts/national-alcohol-and-other-drug-hotline',
		verified_at: '2026-12-21',
	},
	{
		id: 'ca_988',
		name: '9-8-8 Suicide Crisis Helpline',
		countries: ['CA'],
		topics: GENERAL_TOPICS,
		languages: ['en', 'fr'],
		phone: '9-8-8',
		sms: {number: '9-8-8', keyword: null},
		chat_url: null,
		web_url: 'https://988.ca',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://988.ca/',
		verified_at: '2026-12-21',
	},
	{
		id: 'ca_kids_help_phone',
		name: 'Kids Help Phone',
		countries: ['CA'],
		topics: ['abuse', 'child_exploitation'],
		languages: ['en', 'fr'],
		phone: '1-800-668-6868',
		sms: {number: '686868', keyword: 'CONNECT'},
		chat_url: null,
		web_url: 'https://kidshelpphone.ca',
		hours: 'always',
		audience: 'young_people',
		source_url: 'https://kidshelpphone.ca/',
		verified_at: '2026-12-21',
	},
	{
		id: 'br_cvv',
		name: 'CVV',
		countries: ['BR'],
		topics: GENERAL_TOPICS,
		languages: ['pt'],
		phone: '188',
		sms: null,
		chat_url: 'https://cvv.org.br/chat/',
		web_url: 'https://cvv.org.br',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://cvv.org.br/',
		verified_at: '2026-12-21',
	},
	{
		id: 'br_ligue_180',
		name: 'Ligue 180',
		countries: ['BR'],
		topics: ['abuse'],
		languages: ['pt', 'en', 'es'],
		phone: '180',
		sms: null,
		chat_url: null,
		web_url: 'https://www.gov.br/mulheres/pt-br/ligue180',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://www.gov.br/mulheres/pt-br/ligue180',
		verified_at: '2026-12-21',
	},
	{
		id: 'br_disque_100',
		name: 'Disque 100',
		countries: ['BR'],
		topics: ['abuse', 'child_exploitation'],
		languages: ['pt'],
		phone: '100',
		sms: null,
		chat_url: null,
		web_url: 'https://www.gov.br/mdh/pt-br/ondh',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://www.gov.br/mdh/pt-br/ondh',
		verified_at: '2026-12-21',
	},
	{
		id: 'mx_linea_de_la_vida',
		name: 'Línea de la Vida',
		countries: ['MX'],
		topics: ['suicide_self_harm', 'mental_health', 'substance_use'],
		languages: ['es'],
		phone: '800 911 2000',
		sms: null,
		chat_url: null,
		web_url: 'https://www.gob.mx/conasama/articulos/linea-de-la-vida-800-911-2000',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://www.gob.mx/conasama/articulos/linea-de-la-vida-800-911-2000',
		verified_at: '2026-12-21',
	},
	{
		id: 'in_tele_manas',
		name: 'Tele-MANAS',
		countries: ['IN'],
		topics: GENERAL_TOPICS,
		languages: ['hi', 'en', 'bn', 'ta', 'te', 'mr', 'gu', 'kn', 'ml', 'pa', 'or', 'as'],
		phone: '14416',
		sms: null,
		chat_url: null,
		web_url: 'https://telemanas.mohfw.gov.in',
		hours: 'always',
		audience: 'everyone',
		source_url: 'https://dghs.mohfw.gov.in/national-mental-health-programme.php',
		verified_at: '2026-12-21',
	},
];

export interface EmergencyNumber {
	number: string;
	topics: ReadonlyArray<SupportTopic>;
	source_url: string;
	verified_at: string;
}

const DANGER_FROM_A_PERSON: ReadonlyArray<SupportTopic> = ['abuse', 'child_exploitation'];

const EU_112: ReadonlyArray<EmergencyNumber> = [
	{
		number: '112',
		topics: SUPPORT_TOPICS,
		source_url: 'https://digital-strategy.ec.europa.eu/en/policies/112',
		verified_at: '2026-12-21',
	},
];

export const EMERGENCY_NUMBERS: Readonly<Record<string, ReadonlyArray<EmergencyNumber>>> = {
	AU: [
		{
			number: '000',
			topics: SUPPORT_TOPICS,
			source_url: 'https://www.infrastructure.gov.au/media-communications/phone/triple-zero',
			verified_at: '2026-12-21',
		},
	],
	BR: [
		{
			number: '190',
			topics: DANGER_FROM_A_PERSON,
			source_url: 'https://www.gov.br/mulheres/pt-br/ligue180',
			verified_at: '2026-12-21',
		},
		{
			number: '192',
			topics: SUPPORT_TOPICS.filter((topic) => !DANGER_FROM_A_PERSON.includes(topic)),
			source_url: 'https://www.gov.br/saude/pt-br/composicao/saes/samu-192',
			verified_at: '2026-12-21',
		},
	],
	CA: [
		{
			number: '911',
			topics: SUPPORT_TOPICS,
			source_url: 'https://crtc.gc.ca/eng/phone/911/',
			verified_at: '2026-12-21',
		},
	],
	DE: EU_112,
	FR: EU_112,
	GB: [
		{
			number: '999',
			topics: SUPPORT_TOPICS,
			source_url: 'https://www.gov.uk/contact-police',
			verified_at: '2026-12-21',
		},
	],
	IE: EU_112,
	IN: [
		{
			number: '112',
			topics: SUPPORT_TOPICS,
			source_url: 'https://112.gov.in/about',
			verified_at: '2026-12-21',
		},
	],
	MX: [
		{
			number: '911',
			topics: SUPPORT_TOPICS,
			source_url: 'https://www.gob.mx/911',
			verified_at: '2026-12-21',
		},
	],
	SE: EU_112,
	US: [
		{
			number: '911',
			topics: SUPPORT_TOPICS,
			source_url: 'https://www.911.gov/calling-911',
			verified_at: '2026-12-21',
		},
	],
};

export const LISTED_COUNTRIES: ReadonlyArray<string> = [
	...new Set(
		SUPPORT_DIRECTORY.flatMap((helpline) => helpline.countries).filter((country) => country !== INTERNATIONAL),
	),
].sort();

export function emergencyNumberFor(country: string | null, topic: SupportTopic): string | null {
	if (country === null || !Object.hasOwn(EMERGENCY_NUMBERS, country)) {
		return null;
	}
	return EMERGENCY_NUMBERS[country].find((entry) => entry.topics.includes(topic))?.number ?? null;
}

function youngPersonRank(helpline: Helpline): number {
	if (helpline.audience === 'young_people') return 0;
	return helpline.topics.includes('child_exploitation') ? 1 : 2;
}

function listedFor(country: string, topics: ReadonlyArray<SupportTopic>, recipient: SupportRecipient): Array<Helpline> {
	const listed = SUPPORT_DIRECTORY.filter(
		(helpline) =>
			helpline.countries.includes(country) &&
			helpline.topics.some((topic) => topics.includes(topic)) &&
			(recipient === 'young_person' || helpline.audience === 'everyone'),
	);
	return recipient === 'young_person' ? listed.sort((a, b) => youngPersonRank(a) - youngPersonRank(b)) : listed;
}

export function helplinesFor(
	country: string | null,
	topic: SupportTopic,
	recipient: SupportRecipient,
): Array<HelplineMatch> {
	const local = country === null ? [] : listedFor(country, [topic], recipient);
	const national =
		local.length > 0 || country === null
			? local.map((helpline) => ({...helpline, fallback: false}))
			: listedFor(country, GENERAL_TOPICS, recipient).map((helpline) => ({...helpline, fallback: true}));
	const international = listedFor(INTERNATIONAL, [topic], recipient).map((helpline) => ({
		...helpline,
		fallback: false,
	}));
	return [...national, ...international];
}

export function countryFromLocale(locale: string | null): string | null {
	if (!locale || locale.toLowerCase() === 'en-us') {
		return null;
	}
	const region = locale
		.split(/[-_]/)
		.slice(1)
		.find((part) => /^[a-z]{2}$/i.test(part));
	if (!region) {
		return null;
	}
	const country = region.toUpperCase();
	return isCountryCode(country) ? country : null;
}
