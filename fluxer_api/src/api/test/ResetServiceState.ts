// SPDX-License-Identifier: AGPL-3.0-or-later

import {resetSudoModeServiceForTesting} from '@app/api/auth/services/SudoModeService';
import {resetIpBanExemptionsForTesting} from '@app/api/ban/IpBanExemptions';
import {ipBlockExemptEmailCache} from '@app/api/ban/IpBlockExemptEmails';
import {resetFavoritesForTesting} from '@app/api/favorites/FavoritesModule';
import {resetSsoRequestUrlPolicyForTesting} from '@app/api/instance/SsoConfigValidation';
import {resetGlobalLimitConfigServiceForTesting} from '@app/api/limits/LimitConfigService';
import {bannedAvatarHashCache} from '@app/api/middleware/BannedAvatarHashCache';
import {fileShaCache} from '@app/api/middleware/FileShaCache';
import {ipBanCache} from '@app/api/middleware/IpBanMiddleware';
import {phraseBlocklistCache} from '@app/api/middleware/PhraseBlocklistCache';
import {profileSubstringBlocklistCache} from '@app/api/middleware/ProfileSubstringBlocklistCache';
import {resetServiceMiddlewareForTesting} from '@app/api/middleware/ServiceMiddleware';
import {resetServiceRegistryForTesting} from '@app/api/middleware/ServiceRegistry';
import {resetServiceSingletonsForTesting} from '@app/api/middleware/ServiceSingletons';
import {urlBlocklistCache} from '@app/api/middleware/UrlBlocklistCache';
import {resetAdminSecretHashForTesting} from '@app/api/oauth/repositories/ApplicationRepository';
import {resetSavedMessagesForTesting} from '@app/api/saved_messages/SavedMessageModule';
import {setThemeCssMaxBytesForTesting} from '@app/api/theme/ThemeService';
import {resetGeoipReadersForTesting} from '@pkgs/geoip/src/GeoipLookup';

export async function resetServiceStateForTesting(): Promise<void> {
	resetServiceRegistryForTesting();
	resetServiceSingletonsForTesting();
	resetServiceMiddlewareForTesting();
	resetFavoritesForTesting();
	resetSavedMessagesForTesting();
	resetIpBanExemptionsForTesting();
	resetGlobalLimitConfigServiceForTesting();
	resetSudoModeServiceForTesting();
	resetSsoRequestUrlPolicyForTesting();
	resetAdminSecretHashForTesting();
	setThemeCssMaxBytesForTesting(undefined);
	await ipBanCache.shutdown();
	ipBanCache.resetCaches();
	await ipBlockExemptEmailCache.shutdown();
	ipBlockExemptEmailCache.resetCaches();
	urlBlocklistCache.resetForTesting();
	resetGeoipReadersForTesting();
	fileShaCache.resetForTesting();
	phraseBlocklistCache.resetForTesting();
	bannedAvatarHashCache.resetForTesting();
	profileSubstringBlocklistCache.resetForTesting();
}
