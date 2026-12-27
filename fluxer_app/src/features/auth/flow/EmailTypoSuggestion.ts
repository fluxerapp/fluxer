// SPDX-License-Identifier: AGPL-3.0-or-later

const KNOWN_EMAIL_DOMAINS: ReadonlySet<string> = new Set([
	'126.com',
	'163.com',
	'aol.com',
	'att.net',
	'bigpond.com',
	'bk.ru',
	'bluewin.ch',
	'bol.com.br',
	'btinternet.com',
	'charter.net',
	'comcast.net',
	'cox.net',
	'daum.net',
	'duck.com',
	'earthlink.net',
	'fastmail.com',
	'free.fr',
	'gmail.com',
	'gmx.at',
	'gmx.ch',
	'gmx.com',
	'gmx.de',
	'gmx.net',
	'googlemail.com',
	'hanmail.net',
	'hey.com',
	'hotmail.co.uk',
	'hotmail.com',
	'hotmail.de',
	'hotmail.es',
	'hotmail.fr',
	'hotmail.it',
	'hotmail.se',
	'icloud.com',
	'inbox.ru',
	'interia.pl',
	'juno.com',
	'kakao.com',
	'kpnmail.nl',
	'laposte.net',
	'libero.it',
	'list.ru',
	'live.co.uk',
	'live.com',
	'live.de',
	'live.fr',
	'live.nl',
	'live.se',
	'mac.com',
	'mail.com',
	'mail.ru',
	'me.com',
	'msn.com',
	'naver.com',
	'o2.pl',
	'online.no',
	'orange.fr',
	'outlook.com',
	'outlook.de',
	'outlook.es',
	'outlook.fr',
	'outlook.it',
	'pm.me',
	'proton.me',
	'protonmail.ch',
	'protonmail.com',
	'qq.com',
	'rambler.ru',
	'rediffmail.com',
	'rocketmail.com',
	'rogers.com',
	'sbcglobal.net',
	'seznam.cz',
	'shaw.ca',
	'sina.com',
	'sky.com',
	'skynet.be',
	't-online.de',
	'telenet.be',
	'telia.com',
	'terra.com.br',
	'tuta.io',
	'tutanota.com',
	'ukr.net',
	'uol.com.br',
	'verizon.net',
	'virginmedia.com',
	'web.de',
	'wp.pl',
	'yahoo.ca',
	'yahoo.co.jp',
	'yahoo.co.uk',
	'yahoo.com',
	'yahoo.com.br',
	'yahoo.de',
	'yahoo.es',
	'yahoo.fr',
	'yahoo.it',
	'yandex.com',
	'yandex.ru',
	'ymail.com',
	'zoho.com',
	'ziggo.nl',
]);

const TYPO_TOP_LEVEL_DOMAINS: ReadonlySet<string> = new Set([
	'c',
	'cm',
	'co',
	'cmo',
	'cim',
	'con',
	'coom',
	'cpm',
	'om',
	'ocm',
	'vom',
	'xom',
	'ne',
	'ner',
	'nett',
	'nte',
	'ogr',
	'orgg',
]);

const REAL_GENERIC_TOP_LEVEL_DOMAINS: ReadonlySet<string> = new Set(['com', 'net', 'org', 'edu', 'gov', 'info', 'biz']);

const MIN_DOMAIN_LENGTH = 6;
const MAX_DISTANCE = 2;

function editDistance(a: string, b: string): number {
	const rows = a.length + 1;
	const cols = b.length + 1;
	const table: Array<Array<number>> = Array.from({length: rows}, () => new Array<number>(cols).fill(0));
	for (let row = 0; row < rows; row++) table[row][0] = row;
	for (let col = 0; col < cols; col++) table[0][col] = col;
	for (let row = 1; row < rows; row++) {
		for (let col = 1; col < cols; col++) {
			const cost = a[row - 1] === b[col - 1] ? 0 : 1;
			let best = Math.min(table[row - 1][col] + 1, table[row][col - 1] + 1, table[row - 1][col - 1] + cost);
			if (row > 1 && col > 1 && a[row - 1] === b[col - 2] && a[row - 2] === b[col - 1]) {
				best = Math.min(best, table[row - 2][col - 2] + 1);
			}
			table[row][col] = best;
		}
	}
	return table[a.length][b.length];
}

function firstLabel(domain: string): string {
	const dot = domain.indexOf('.');
	return dot === -1 ? domain : domain.slice(0, dot);
}

function topLevelDomain(domain: string): string {
	const dot = domain.lastIndexOf('.');
	return dot === -1 ? '' : domain.slice(dot + 1);
}

function isRealTopLevelDomain(tld: string): boolean {
	if (TYPO_TOP_LEVEL_DOMAINS.has(tld)) return false;
	return tld.length === 2 || REAL_GENERIC_TOP_LEVEL_DOMAINS.has(tld);
}

function isRegionalSibling(typed: string, candidate: string): boolean {
	return firstLabel(typed) === firstLabel(candidate) && isRealTopLevelDomain(topLevelDomain(typed));
}

export function suggestEmailCorrection(email: string): string | null {
	const at = email.lastIndexOf('@');
	if (at <= 0) return null;
	const local = email.slice(0, at);
	const domain = email
		.slice(at + 1)
		.trim()
		.toLowerCase();
	if (domain.length < MIN_DOMAIN_LENGTH || KNOWN_EMAIL_DOMAINS.has(domain)) return null;
	let bestDistance = MAX_DISTANCE + 1;
	let matches: Array<string> = [];
	for (const known of KNOWN_EMAIL_DOMAINS) {
		if (known[0] !== domain[0] || Math.abs(known.length - domain.length) > MAX_DISTANCE) continue;
		const distance = editDistance(domain, known);
		if (distance > MAX_DISTANCE) continue;
		if (distance < bestDistance) {
			bestDistance = distance;
			matches = [known];
		} else if (distance === bestDistance) {
			matches.push(known);
		}
	}
	if (matches.length !== 1) return null;
	const [match] = matches;
	if (isRegionalSibling(domain, match)) return null;
	return `${local}@${match}`;
}
