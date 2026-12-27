// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RuntimeConfigSnapshot} from '@app/features/app/state/InstanceSnapshotStore';
import {
	type CalendarDate,
	isClearlyImpossibleDateOfBirth,
	isPlausibleDateOfBirth,
} from '@fluxer/constants/src/RegionalMinimumAge';

function localToday(now: Date) {
	return {year: now.getFullYear(), month: now.getMonth() + 1, day: now.getDate()};
}

function parseDateOfBirthInput(year: string, month: string, day: string): CalendarDate | null {
	if (!/^\d{1,4}$/.test(year) || !/^\d{1,2}$/.test(month) || !/^\d{1,2}$/.test(day)) return null;
	return {year: Number(year), month: Number(month), day: Number(day)};
}

export function isClearlyImpossibleDateOfBirthInput(
	year: string,
	month: string,
	day: string,
	now: Date = new Date(),
): boolean {
	const birth = parseDateOfBirthInput(year, month, day);
	return birth !== null && isClearlyImpossibleDateOfBirth(birth, localToday(now));
}

export function isPlausibleDateOfBirthInput(year: string, month: string, day: string, now: Date = new Date()): boolean {
	const birth = parseDateOfBirthInput(year, month, day);
	if (birth === null) return false;
	const today = localToday(now);
	return isPlausibleDateOfBirth(birth, today) && !isClearlyImpossibleDateOfBirth(birth, today);
}

function utcToday(now: Date): CalendarDate {
	return {year: now.getUTCFullYear(), month: now.getUTCMonth() + 1, day: now.getUTCDate()};
}

function ageOn(birth: CalendarDate, today: CalendarDate): number {
	const age = today.year - birth.year;
	const monthDiff = today.month - birth.month;
	const dayDiff = today.day - birth.day;
	return monthDiff < 0 || (monthDiff === 0 && dayDiff < 0) ? age - 1 : age;
}

export interface DateOfBirthReadbackValue {
	readonly label: string;
	readonly age: number;
}

export function readBackDateOfBirth(
	year: string,
	month: string,
	day: string,
	locale: string,
	now: Date = new Date(),
): DateOfBirthReadbackValue | null {
	if (!isPlausibleDateOfBirthInput(year, month, day, now)) return null;
	const birth = parseDateOfBirthInput(year, month, day);
	if (birth === null) return null;
	const instant = new Date(Date.UTC(2000, birth.month - 1, birth.day));
	instant.setUTCFullYear(birth.year);
	const label = new Intl.DateTimeFormat(locale, {
		timeZone: 'UTC',
		year: 'numeric',
		month: 'long',
		day: 'numeric',
	}).format(instant);
	return {label, age: ageOn(birth, utcToday(now))};
}

export function asksDateOfBirthAtSignUp(snapshot: RuntimeConfigSnapshot): boolean {
	return snapshot.appPublic.registration.collect_date_of_birth && snapshot.features.date_of_birth_step !== true;
}
