// SPDX-License-Identifier: AGPL-3.0-or-later

/** Popular games that don't run through Steam. Steam games are found by Steam itself. */
const KNOWN_GAMES: Readonly<Record<string, string>> = {
	'destiny2.exe': 'Destiny 2',
	'marathon.exe': 'Marathon',
	'deadlock.exe': 'Deadlock',
	'valorant-win64-shipping.exe': 'VALORANT',
	'league of legends.exe': 'League of Legends',
	'fortniteclient-win64-shipping.exe': 'Fortnite',
	'rocketleague.exe': 'Rocket League',
	'overwatch.exe': 'Overwatch',
	'wow.exe': 'World of Warcraft',
	'wowclassic.exe': 'World of Warcraft Classic',
	'diablo iv.exe': 'Diablo IV',
	'hearthstone.exe': 'Hearthstone',
	'sc2_x64.exe': 'StarCraft II',
	'cod.exe': 'Call of Duty',
	'genshinimpact.exe': 'Genshin Impact',
	'starrail.exe': 'Honkai: Star Rail',
	'zenlesszonezero.exe': 'Zenless Zone Zero',
	'wutheringwaves.exe': 'Wuthering Waves',
	'robloxplayerbeta.exe': 'Roblox',
	'minecraft.windows.exe': 'Minecraft',
	'escapefromtarkov.exe': 'Escape from Tarkov',
	'osu!.exe': 'osu!',
	'r5apex.exe': 'Apex Legends',
	'r5apex_dx12.exe': 'Apex Legends',
	'gta5.exe': 'Grand Theft Auto V',
	'cs2.exe': 'Counter-Strike 2',
	'ffxiv_dx11.exe': 'FINAL FANTASY XIV',
};

export function findKnownGame(running: ReadonlySet<string>): string | null {
	for (const [process, name] of Object.entries(KNOWN_GAMES)) {
		if (running.has(process)) return name;
	}
	return null;
}
