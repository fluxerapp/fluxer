// SPDX-License-Identifier: AGPL-3.0-or-later

export async function mapLimited<T>(
	items: ReadonlyArray<T>,
	limit: number,
	run: (item: T) => Promise<void>,
	signal?: AbortSignal,
): Promise<void> {
	let next = 0;
	const worker = async () => {
		while (next < items.length && !signal?.aborted) {
			const item = items[next++]!;
			await run(item);
		}
	};
	await Promise.all(Array.from({length: Math.min(limit, items.length)}, worker));
}
