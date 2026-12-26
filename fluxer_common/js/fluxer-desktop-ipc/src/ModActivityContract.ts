// SPDX-License-Identifier: AGPL-3.0-or-later

export const MOD_ACTIVITY_CHANNELS = Object.freeze({
	findGame: 'mod-activity:find-game',
	listPrograms: 'mod-activity:list-programs',
} as const);

/** A program the user added by hand because Fluxer doesn't recognize it. */
export interface ModActivityProgram {
	readonly process: string;
	readonly name: string;
}

export interface ModActivityAPI {
	findGame: (programs: ReadonlyArray<ModActivityProgram>) => Promise<string | null>;
	listPrograms: () => Promise<ReadonlyArray<string>>;
}
