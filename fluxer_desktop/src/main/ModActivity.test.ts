// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	parseRegistryValue,
	parseSteamAppName,
	parseSteamLibraries,
	parseTasklist,
} from '@electron/main/ModActivityParsers';
import {describe, expect, it} from 'vitest';

describe('finding a running game', () => {
	it('reads registry values', () => {
		const output =
			'\r\nHKEY_CURRENT_USER\\Software\\Valve\\Steam\r\n    RunningAppID    REG_DWORD    0x15b1c6\r\n    SteamPath    REG_SZ    c:/program files (x86)/steam\r\n\r\n';
		expect(parseRegistryValue(output, 'RunningAppID')).toBe('1421766');
		expect(parseRegistryValue(output, 'SteamPath')).toBe('c:/program files (x86)/steam');
		expect(parseRegistryValue(output, 'Missing')).toBeNull();
	});

	it('reads Steam files', () => {
		expect(parseSteamLibraries('"0" { "path" "C:\\\\Steam" } "1" { "path"\t\t"D:\\\\Games\\\\Steam" }')).toEqual([
			'C:\\Steam',
			'D:\\Games\\Steam',
		]);
		expect(parseSteamAppName('"AppState" { "appid" "1422450" "name"\t\t"Deadlock" }')).toBe('Deadlock');
		expect(parseSteamAppName('{}')).toBeNull();
	});

	it('reads the program list', () => {
		expect(parseTasklist('"osu!.exe","123","Console","1","9,000 K"\r\n"cs2.exe","4","Console","1","1 K"\r\n')).toEqual([
			'osu!.exe',
			'cs2.exe',
		]);
	});
});
