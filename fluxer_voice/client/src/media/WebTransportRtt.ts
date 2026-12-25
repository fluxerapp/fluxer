// SPDX-License-Identifier: AGPL-3.0-or-later

interface WebTransportConnectionStats {
	readonly smoothedRtt?: number;
}

interface WebTransportStatsSource {
	readonly getStats?: () => Promise<WebTransportConnectionStats>;
}

export async function webTransportSmoothedRtt(transport: WebTransport): Promise<number | null> {
	const getStats = (transport as WebTransportStatsSource).getStats;
	if (getStats == null) {
		return null;
	}
	const stats = await getStats.call(transport);
	return typeof stats.smoothedRtt === 'number' && Number.isFinite(stats.smoothedRtt) && stats.smoothedRtt >= 0
		? stats.smoothedRtt
		: null;
}
