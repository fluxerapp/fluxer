// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	type Helpline,
	type HelplineHours,
	type OpeningSlot,
	WEEKDAYS,
	type Weekday,
} from '@app/api/admin/support/SupportDirectory';
import type {SupportTopic} from '@fluxer/schema/src/domains/admin/AdminSupportSchemas';
import {renderEmailText} from '@pkgs/email/src/email_html/EmailHtmlRenderer';
import {getEmailTemplate, getTranslatedEmailTemplateLocale} from '@pkgs/email/src/email_i18n/EmailI18n';
import type {EmailTemplateVariables, SupportResourcesReason} from '@pkgs/email/src/email_i18n/EmailI18nTypes';

export interface SupportResourcesDmInput {
	locale: string | null;
	username: string;
	topic: SupportTopic;
	reason: SupportResourcesReason;
	helplines: ReadonlyArray<Helpline>;
	emergencyNumber: string | null;
	productName: string;
}

type DmVariables = EmailTemplateVariables['support_resources_dm'];

const FALLBACK_LOCALE = 'en-US';

export interface HoursWords {
	join: (first: string, second: string) => string | null;
	everyDay: (time: string) => string | null;
	toMidnight: (time: string) => string | null;
}

function weekdayDate(day: number): Date {
	return new Date(Date.UTC(2024, 0, 1 + day));
}

function timeDate(time: string): Date {
	const [hours, minutes] = time.split(':').map(Number);
	return new Date(Date.UTC(2024, 0, 1, hours, minutes));
}

function dayRuns(days: ReadonlyArray<Weekday>): Array<Array<number>> {
	const runs: Array<Array<number>> = [];
	WEEKDAYS.forEach((day, index) => {
		if (!days.includes(day)) return;
		const last = runs.at(-1);
		if (last && last.at(-1) === index - 1) {
			last.push(index);
		} else {
			runs.push([index]);
		}
	});
	return runs;
}

function otherHalfOfDay(time: string): Date {
	return timeDate(Number(time.slice(0, 2)) < 12 ? '23:00' : '01:00');
}

function timeRange(format: Intl.DateTimeFormat, opens: string, closes: string): string {
	const start = format.formatRangeToParts(timeDate(opens), otherHalfOfDay(opens));
	const end = format.formatRangeToParts(otherHalfOfDay(closes), timeDate(closes));
	return [
		...start.slice(
			0,
			start.findIndex((part) => part.source === 'endRange'),
		),
		...end.slice(end.findIndex((part) => part.source === 'endRange')),
	]
		.map((part) => part.value)
		.join('');
}

function listSeparator(locale: string): string {
	return new Intl.ListFormat(locale, {type: 'conjunction'}).formatToParts(['0', '1', '2'])[1].value;
}

function formatSlot(
	slot: OpeningSlot,
	separator: string,
	weekday: Intl.DateTimeFormat,
	time: Intl.DateTimeFormat,
	words: HoursWords,
): string | null {
	const times =
		slot.closes === '00:00'
			? words.toMidnight(time.format(timeDate(slot.opens)))
			: timeRange(time, slot.opens, slot.closes);
	if (times === null) {
		return null;
	}
	if (slot.days.length === WEEKDAYS.length) {
		return words.everyDay(times);
	}
	const days = dayRuns(slot.days).flatMap((run) =>
		run.length > 2
			? [weekday.formatRange(weekdayDate(run[0]), weekdayDate(run[run.length - 1]))]
			: run.map((day) => weekday.format(weekdayDate(day))),
	);
	return `${days.join(separator)} ${times}`;
}

export function formatHelplineHours(
	hours: Exclude<HelplineHours, 'always'>,
	locale: string,
	words: HoursWords,
): string | null {
	const separator = listSeparator(locale);
	const weekday = new Intl.DateTimeFormat(locale, {weekday: 'short', timeZone: 'UTC'});
	const time = new Intl.DateTimeFormat(locale, {timeStyle: 'short', timeZone: 'UTC'});
	const slots = hours.slots.map((slot) => formatSlot(slot, separator, weekday, time, words));
	const text = slots
		.slice(1)
		.reduce<string | null>(
			(joined, slot) => (joined === null || slot === null ? null : words.join(joined, slot)),
			slots[0],
		);
	if (text === null || hours.time_zone === null) {
		return text;
	}
	const zone = new Intl.DateTimeFormat(locale, {timeZone: hours.time_zone, timeZoneName: 'longGeneric'})
		.formatToParts(weekdayDate(0))
		.find((part) => part.type === 'timeZoneName')?.value;
	return `${text} (${zone ?? hours.time_zone})`;
}

function hoursVariables(
	hours: HelplineHours | null,
	locale: string,
	words: HoursWords,
): Pick<DmVariables, 'open' | 'hours'> | null {
	if (hours === null || hours === 'always') {
		return {open: hours, hours: null};
	}
	const text = formatHelplineHours(hours, locale, words);
	return text === null ? null : {open: 'scheduled', hours: text};
}

type DmRender = (variables: DmVariables) => ReturnType<typeof getEmailTemplate<'support_resources_dm'>>;

function dmRender(locale: string | null, productName: string): DmRender {
	return (variables) => getEmailTemplate('support_resources_dm', locale, variables, productName);
}

function blankVariables(): DmVariables {
	return {
		topic: 'suicide_self_harm',
		reason: 'check_in',
		username: '',
		emergency: null,
		name: '',
		phone: null,
		sms: null,
		keyword: null,
		open: null,
		hours: null,
		first: '',
		second: '',
		time: '',
		url: '',
	};
}

function hoursWords(render: DmRender, base: DmVariables): HoursWords {
	const field = (key: 'hours_join' | 'hours_every_day' | 'hours_to_midnight', variables: Partial<DmVariables>) => {
		const rendered = render({...base, ...variables});
		return rendered.ok ? rendered.value[key] : null;
	};
	return {
		join: (first, second) => field('hours_join', {first, second}),
		everyDay: (time) => field('hours_every_day', {time}),
		toMidnight: (time) => field('hours_to_midnight', {time}),
	};
}

function hoursLocaleFor(locale: string | null): string {
	return getTranslatedEmailTemplateLocale('support_resources_dm', locale) ?? FALLBACK_LOCALE;
}

export function helplineHoursText(
	hours: Exclude<HelplineHours, 'always'>,
	locale: string,
	productName: string,
): string | null {
	return formatHelplineHours(
		hours,
		hoursLocaleFor(locale),
		hoursWords(dmRender(locale, productName), blankVariables()),
	);
}

export function renderSupportResourcesDm(input: SupportResourcesDmInput): string | null {
	const render = dmRender(input.locale, input.productName);
	const base: DmVariables = {
		...blankVariables(),
		topic: input.topic,
		reason: input.reason,
		username: input.username,
		emergency: input.emergencyNumber,
	};
	const hoursLocale = hoursLocaleFor(input.locale);
	const message = render(base);
	if (!message.ok) {
		return null;
	}
	const words = hoursWords(render, base);
	const lines: Array<string> = [];
	for (const helpline of input.helplines) {
		const hours = hoursVariables(helpline.hours, hoursLocale, words);
		if (hours === null) {
			return null;
		}
		const line = render({
			...base,
			name: helpline.name,
			phone: helpline.phone,
			sms: helpline.sms?.number ?? null,
			keyword: helpline.sms?.keyword ?? null,
			...hours,
			url: helpline.web_url,
		});
		if (!line.ok) {
			return null;
		}
		lines.push(helpline.phone === null && helpline.sms === null ? line.value.helpline_link : line.value.helpline_line);
	}
	const {intro, helplines_intro, emergency, no_reply, signoff} = message.value;
	return renderEmailText(
		{
			intro: lines.length === 0 ? intro : `${intro}\n${helplines_intro}`,
			points_list: lines.join('\n'),
			text_1: emergency,
			note: no_reply,
			signoff,
		},
		'markdown',
	);
}
