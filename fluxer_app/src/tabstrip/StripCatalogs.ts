// SPDX-License-Identifier: AGPL-3.0-or-later

import {messages as catalogAr} from '@app/features/i18n/locales/ar/messages.mjs';
import {messages as catalogBe} from '@app/features/i18n/locales/be/messages.mjs';
import {messages as catalogBg} from '@app/features/i18n/locales/bg/messages.mjs';
import {messages as catalogBn} from '@app/features/i18n/locales/bn/messages.mjs';
import {messages as catalogCa} from '@app/features/i18n/locales/ca/messages.mjs';
import {messages as catalogCs} from '@app/features/i18n/locales/cs/messages.mjs';
import {messages as catalogDa} from '@app/features/i18n/locales/da/messages.mjs';
import {messages as catalogDe} from '@app/features/i18n/locales/de/messages.mjs';
import {messages as catalogEl} from '@app/features/i18n/locales/el/messages.mjs';
import {messages as catalogEnGB} from '@app/features/i18n/locales/en-GB/messages.mjs';
import {messages as catalogEnUS} from '@app/features/i18n/locales/en-US/messages.mjs';
import {messages as catalogEs419} from '@app/features/i18n/locales/es-419/messages.mjs';
import {messages as catalogEsES} from '@app/features/i18n/locales/es-ES/messages.mjs';
import {messages as catalogFi} from '@app/features/i18n/locales/fi/messages.mjs';
import {messages as catalogFil} from '@app/features/i18n/locales/fil/messages.mjs';
import {messages as catalogFr} from '@app/features/i18n/locales/fr/messages.mjs';
import {messages as catalogHe} from '@app/features/i18n/locales/he/messages.mjs';
import {messages as catalogHi} from '@app/features/i18n/locales/hi/messages.mjs';
import {messages as catalogHr} from '@app/features/i18n/locales/hr/messages.mjs';
import {messages as catalogHu} from '@app/features/i18n/locales/hu/messages.mjs';
import {messages as catalogId} from '@app/features/i18n/locales/id/messages.mjs';
import {messages as catalogIt} from '@app/features/i18n/locales/it/messages.mjs';
import {messages as catalogJa} from '@app/features/i18n/locales/ja/messages.mjs';
import {messages as catalogKo} from '@app/features/i18n/locales/ko/messages.mjs';
import {messages as catalogLt} from '@app/features/i18n/locales/lt/messages.mjs';
import {messages as catalogLv} from '@app/features/i18n/locales/lv/messages.mjs';
import {messages as catalogNl} from '@app/features/i18n/locales/nl/messages.mjs';
import {messages as catalogNo} from '@app/features/i18n/locales/no/messages.mjs';
import {messages as catalogPl} from '@app/features/i18n/locales/pl/messages.mjs';
import {messages as catalogPtBR} from '@app/features/i18n/locales/pt-BR/messages.mjs';
import {messages as catalogPtPT} from '@app/features/i18n/locales/pt-PT/messages.mjs';
import {messages as catalogRo} from '@app/features/i18n/locales/ro/messages.mjs';
import {messages as catalogRu} from '@app/features/i18n/locales/ru/messages.mjs';
import {messages as catalogSk} from '@app/features/i18n/locales/sk/messages.mjs';
import {messages as catalogSl} from '@app/features/i18n/locales/sl/messages.mjs';
import {messages as catalogSq} from '@app/features/i18n/locales/sq/messages.mjs';
import {messages as catalogSvSE} from '@app/features/i18n/locales/sv-SE/messages.mjs';
import {messages as catalogTh} from '@app/features/i18n/locales/th/messages.mjs';
import {messages as catalogTok} from '@app/features/i18n/locales/tok/messages.mjs';
import {messages as catalogTr} from '@app/features/i18n/locales/tr/messages.mjs';
import {messages as catalogUk} from '@app/features/i18n/locales/uk/messages.mjs';
import {messages as catalogVi} from '@app/features/i18n/locales/vi/messages.mjs';
import {messages as catalogZhCN} from '@app/features/i18n/locales/zh-CN/messages.mjs';
import {messages as catalogZhTW} from '@app/features/i18n/locales/zh-TW/messages.mjs';
import {AllLocales, type LocaleCode} from '@fluxer/constants/src/Locales';
import {i18n, type Messages} from '@lingui/core';

const DEFAULT_LOCALE: LocaleCode = 'en-US';

const CATALOGS: Readonly<Record<LocaleCode, Messages>> = {
	ar: catalogAr,
	be: catalogBe,
	bg: catalogBg,
	bn: catalogBn,
	ca: catalogCa,
	cs: catalogCs,
	da: catalogDa,
	de: catalogDe,
	el: catalogEl,
	'en-GB': catalogEnGB,
	'en-US': catalogEnUS,
	'es-ES': catalogEsES,
	'es-419': catalogEs419,
	fi: catalogFi,
	fil: catalogFil,
	fr: catalogFr,
	he: catalogHe,
	hi: catalogHi,
	hr: catalogHr,
	hu: catalogHu,
	id: catalogId,
	it: catalogIt,
	ja: catalogJa,
	ko: catalogKo,
	lt: catalogLt,
	lv: catalogLv,
	nl: catalogNl,
	no: catalogNo,
	pl: catalogPl,
	'pt-BR': catalogPtBR,
	'pt-PT': catalogPtPT,
	ro: catalogRo,
	ru: catalogRu,
	sk: catalogSk,
	sl: catalogSl,
	sq: catalogSq,
	'sv-SE': catalogSvSE,
	th: catalogTh,
	tok: catalogTok,
	tr: catalogTr,
	uk: catalogUk,
	vi: catalogVi,
	'zh-CN': catalogZhCN,
	'zh-TW': catalogZhTW,
};

function resolveLocale(locale: string): LocaleCode {
	const exact = AllLocales.find((candidate) => candidate.toLowerCase() === locale.toLowerCase());
	if (exact !== undefined) return exact;
	const language = locale.split(/[-_]/u)[0]?.toLowerCase();
	return AllLocales.find((candidate) => candidate.split('-')[0] === language) ?? DEFAULT_LOCALE;
}

export function activateStripLocale(locale: string): void {
	const resolved = resolveLocale(locale);
	if (i18n.locale === resolved) return;
	i18n.load(resolved, CATALOGS[resolved]);
	i18n.activate(resolved);
}
