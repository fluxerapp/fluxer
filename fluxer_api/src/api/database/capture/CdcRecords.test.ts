// SPDX-License-Identifier: AGPL-3.0-or-later

import {readFileSync} from 'node:fs';
import {CaptureCodec} from '@app/api/database/capture/CaptureCodec';
import {CDC_TABLES, type CdcRecord} from '@app/api/database/capture/CdcRecords';
import cassandra from 'cassandra-driver';
import {describe, expect, it} from 'vitest';

const fixture = JSON.parse(readFileSync(new URL('./fixtures/records.json', import.meta.url), 'utf8')) as Array<
	CdcRecord | {kind: string}
>;

describe('cdc records in the shared fixture', () => {
	it('key only synced tables and survive a decode and encode unchanged', () => {
		const codec = new CaptureCodec(cassandra.types);
		const keyRecords = fixture.flatMap((record) => ((record as CdcRecord).kind === 'k' ? [record as CdcRecord] : []));
		expect(keyRecords.length).toBeGreaterThan(1);
		for (const record of keyRecords) {
			if (record.kind !== 'k') continue;
			for (const key of record.keys) {
				expect(CDC_TABLES.has(key.t), key.t).toBe(true);
				expect(codec.encodeRecord(codec.decodeRecord(key.c))).toEqual(key.c);
			}
		}
		const life = fixture.filter((record) => record.kind === 'life');
		for (const field of ['pod', 'from_seq', 'dropped']) {
			expect(
				life.some((record) => field in record),
				field,
			).toBe(true);
		}
		expect(life.some((record) => (record as CdcRecord & {state: string}).state === 'alive')).toBe(true);
	});
});
