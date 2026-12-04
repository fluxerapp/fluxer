// SPDX-License-Identifier: AGPL-3.0-or-later

export function savingsPercent(
	monthlyMinor: number | null | undefined,
	totalMinor: number | null | undefined,
	months: number,
): number | null {
	if (monthlyMinor == null || totalMinor == null || monthlyMinor <= 0 || months <= 1) return null;
	const percent = Math.round((1 - totalMinor / (monthlyMinor * months)) * 100);
	return percent > 0 ? percent : null;
}
