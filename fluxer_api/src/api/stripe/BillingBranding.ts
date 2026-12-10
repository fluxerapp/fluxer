// SPDX-License-Identifier: AGPL-3.0-or-later

import {Config} from '@app/api/Config';
import {getInstanceConfigRepository} from '@app/api/middleware/ServiceSingletons';

export interface BillingBranding {
	productName: string;
	premiumName: string;
	termsUrl: string;
	upiMandateDescription: string;
}

export async function getBillingBranding(): Promise<BillingBranding> {
	const appPublic = await getInstanceConfigRepository().getAppPublicConfig();
	const productName = appPublic.branding.product_name;
	const premiumName = appPublic.branding.premium_product_name;
	return {
		productName,
		premiumName,
		termsUrl: appPublic.legal.terms_url ?? `${Config.endpoints.marketing}/terms`,
		upiMandateDescription:
			Config.instance.branding.premiumUpiMandateDescription?.trim() || `${productName} ${premiumName}`,
	};
}
