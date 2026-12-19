// SPDX-License-Identifier: AGPL-3.0-or-later

import {plutoniumWithdrawalPeriod} from '@app/api/stripe/services/PlutoniumWithdrawal';
import {describe, expect, test} from 'vitest';

const PAID_AT = new Date('2026-11-02T12:00:00Z');

describe('plutoniumWithdrawalPeriod', () => {
	test('gives EU and EEA consumers 14 days, moved past a weekend', () => {
		const period = plutoniumWithdrawalPeriod({purchase_geoip_country_code: 'DE'}, PAID_AT);
		expect(period?.rule).toBe('eu');
		expect(period?.endsOn).toBe('2026-11-16');
	});

	test('gives UK consumers exactly 14 days, ending at midnight UK time with no weekend move', () => {
		const period = plutoniumWithdrawalPeriod(
			{country_code: 'GB', eu_withdrawal_waiver_required: 'true'},
			new Date('2026-11-07T12:00:00Z'),
		);
		expect(period).toEqual({endsOn: '2026-11-21', endsAt: new Date('2026-11-22T00:00:00Z'), rule: 'uk'});
		expect(plutoniumWithdrawalPeriod({country_code: 'GB'}, new Date('2026-06-01T23:30:00Z'))?.endsAt).toEqual(
			new Date('2026-06-16T23:00:00Z'),
		);
	});

	test('gives Brazilian consumers 7 days ending 23:59 UTC-5, business buyers without a CNPJ included', () => {
		const period = plutoniumWithdrawalPeriod({withdrawal_country: 'BR', is_business: 'true'}, PAID_AT);
		expect(period?.rule).toBe('brazil');
		expect(period?.endsOn).toBe('2026-11-09');
		expect(period?.endsAt.toISOString()).toBe('2026-11-10T05:00:00.000Z');
	});

	test('gives business buyers with a CNPJ, business buyers elsewhere and other buyers no period', () => {
		expect(
			plutoniumWithdrawalPeriod({withdrawal_country: 'BR', is_business: 'true', cnpj: '11222333000181'}, PAID_AT),
		).toBeNull();
		expect(plutoniumWithdrawalPeriod({purchase_geoip_country_code: 'SE', is_business: 'true'}, PAID_AT)).toBeNull();
		expect(plutoniumWithdrawalPeriod({purchase_geoip_country_code: 'US'}, PAID_AT)).toBeNull();
		expect(plutoniumWithdrawalPeriod(null, PAID_AT)).toBeNull();
	});
});
