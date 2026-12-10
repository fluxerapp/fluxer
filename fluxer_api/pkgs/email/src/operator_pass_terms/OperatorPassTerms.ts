// SPDX-License-Identifier: AGPL-3.0-or-later

const OPERATOR_PASS_TERMS_PATH = '/operator-pass-terms';

export function getOperatorPassTermsUrl(marketingBaseUrl: string): string {
	return `${marketingBaseUrl.replace(/\/+$/u, '')}${OPERATOR_PASS_TERMS_PATH}`;
}
