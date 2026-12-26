// SPDX-License-Identifier: AGPL-3.0-or-later

export function parseRegistryValue(output: string, value: string): string | null {
	for (const line of output.split(/\r?\n/u)) {
		const match = /^\s+(\S.*?)\s{2,}REG_(\w+)\s{2,}(.*)$/u.exec(line);
		if (match?.[1]?.toLowerCase() !== value.toLowerCase()) continue;
		const data = (match[3] ?? '').trim();
		return match[2] === 'DWORD' ? String(Number(data)) : data;
	}
	return null;
}

export function parseSteamLibraries(text: string): Array<string> {
	return [...text.matchAll(/"path"\s+"((?:[^"\\]|\\.)*)"/gu)].map((match) => (match[1] ?? '').replaceAll('\\\\', '\\'));
}

export function parseSteamAppName(text: string): string | null {
	return /"name"\s+"((?:[^"\\]|\\.)*)"/u.exec(text)?.[1]?.replace(/\\(.)/gu, '$1').trim() || null;
}

export function parseTasklist(output: string): Array<string> {
	return output.split(/\r?\n/u).flatMap((line) => {
		const name = /^"([^"]+)"/u.exec(line)?.[1];
		return name ? [name] : [];
	});
}
