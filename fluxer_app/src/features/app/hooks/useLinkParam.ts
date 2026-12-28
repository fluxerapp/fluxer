// SPDX-License-Identifier: AGPL-3.0-or-later

import {useEffect, useState} from 'react';

export function readHashParam(hash: string, paramName: string): string | null {
	const prefix = `#${paramName}=`;
	return hash.startsWith(prefix) ? hash.substring(prefix.length) : null;
}

export function readLinkParam(location: Pick<Location, 'hash' | 'search'>, paramName: string): string | null {
	return readHashParam(location.hash, paramName) ?? new URLSearchParams(location.search).get(paramName);
}

export function useLinkParam(paramName: string): string | null {
	const [value, setValue] = useState<string | null>(() => readLinkParam(window.location, paramName));
	useEffect(() => {
		const handleHashChange = () => {
			setValue(readLinkParam(window.location, paramName));
		};
		window.addEventListener('hashchange', handleHashChange);
		return () => window.removeEventListener('hashchange', handleHashChange);
	}, [paramName]);
	return value;
}
