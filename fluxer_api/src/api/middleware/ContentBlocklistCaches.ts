// SPDX-License-Identifier: AGPL-3.0-or-later

import {fileShaCache} from '@app/api/middleware/FileShaCache';
import {phraseBlocklistCache} from '@app/api/middleware/PhraseBlocklistCache';
import {urlBlocklistCache} from '@app/api/middleware/UrlBlocklistCache';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

export async function startContentBlocklistCaches({kvClient}: {kvClient: IKVProvider}): Promise<void> {
	urlBlocklistCache.setRefreshSubscriber(kvClient);
	fileShaCache.setRefreshSubscriber(kvClient);
	phraseBlocklistCache.setRefreshSubscriber(kvClient);
	await Promise.all([urlBlocklistCache.initialize(), fileShaCache.initialize(), phraseBlocklistCache.initialize()]);
}

export async function stopContentBlocklistCaches(): Promise<void> {
	await Promise.all([urlBlocklistCache.shutdown(), fileShaCache.shutdown(), phraseBlocklistCache.shutdown()]);
}
