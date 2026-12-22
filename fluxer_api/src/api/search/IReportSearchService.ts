// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ReportID} from '@app/api/BrandedTypes';
import type {IARSubmission} from '@app/api/report/ReportModels';
import type {
	ISearchAdapter as SchemaISearchAdapter,
	SearchResult as SchemaSearchResult,
} from '@fluxer/schema/src/contracts/search/SearchAdapterTypes';
import type {
	ReportGroupSearchOptions,
	ReportGroupSearchResult,
	ReportSearchFilters,
	SearchableReport,
} from '@fluxer/schema/src/contracts/search/SearchDocumentTypes';

export interface IReportSearchAdapter extends SchemaISearchAdapter<ReportSearchFilters, SearchableReport> {
	searchGroups(
		query: string,
		filters: ReportSearchFilters,
		options: ReportGroupSearchOptions,
	): Promise<ReportGroupSearchResult>;
}

export interface IReportSearchService extends SchemaISearchAdapter<ReportSearchFilters, SearchableReport> {
	indexReport(report: IARSubmission): Promise<void>;
	indexReports(reports: Array<IARSubmission>): Promise<void>;
	updateReport(report: IARSubmission): Promise<void>;
	deleteReport(reportId: ReportID): Promise<void>;
	searchReports(
		query: string,
		filters: ReportSearchFilters,
		options?: {
			limit?: number;
			offset?: number;
		},
	): Promise<SchemaSearchResult<SearchableReport>>;
	searchReportGroups(
		query: string,
		filters: ReportSearchFilters,
		options: ReportGroupSearchOptions,
	): Promise<ReportGroupSearchResult>;
}
