// SPDX-License-Identifier: AGPL-3.0-or-later

export const ErrorDiagnosticType = Object.freeze({
	AGGREGATE_ERROR: 'aggregate-error',
	DOM_EXCEPTION: 'dom-exception',
	ERROR: 'error',
	NON_ERROR: 'non-error',
} as const);

export type ErrorDiagnosticType = (typeof ErrorDiagnosticType)[keyof typeof ErrorDiagnosticType];

interface AggregateErrorDiagnostic {
	readonly errorType: typeof ErrorDiagnosticType.AGGREGATE_ERROR;
	readonly failureCount: number;
}

interface SingularErrorDiagnostic {
	readonly errorType:
		| typeof ErrorDiagnosticType.DOM_EXCEPTION
		| typeof ErrorDiagnosticType.ERROR
		| typeof ErrorDiagnosticType.NON_ERROR;
}

type ErrorDiagnostic = AggregateErrorDiagnostic | SingularErrorDiagnostic;

function errorDiagnostic(error: unknown): ErrorDiagnostic {
	if (error instanceof AggregateError) {
		return {errorType: ErrorDiagnosticType.AGGREGATE_ERROR, failureCount: error.errors.length};
	}
	if (error instanceof DOMException) {
		return {errorType: ErrorDiagnosticType.DOM_EXCEPTION};
	}
	if (error instanceof Error) {
		return {errorType: ErrorDiagnosticType.ERROR};
	}
	return {errorType: ErrorDiagnosticType.NON_ERROR};
}

export function getErrorDiagnosticType(error: unknown): ErrorDiagnosticType {
	return errorDiagnostic(error).errorType;
}
