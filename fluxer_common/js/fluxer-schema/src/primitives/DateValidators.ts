import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {z} from 'zod';

const ISO_TIMESTAMP_REGEX = /^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}(?:\.\d+)?(?:Z|[+-]\d{2}:?\d{2})?$/;

const MIN_ISO_TIMESTAMP_MS = -62167219200000;
export const MAX_ISO_TIMESTAMP_MS = 253402300799999;

export function isIsoTimestampMs(value: number): boolean {
	return value >= MIN_ISO_TIMESTAMP_MS && value <= MAX_ISO_TIMESTAMP_MS;
}

export const CalendarDateType = z.iso.date();

export const IsoTimestampStringType = z
	.string()
	.regex(ISO_TIMESTAMP_REGEX, ValidationErrorCodes.INVALID_ISO_TIMESTAMP)
	.refine(
		(value) => CalendarDateType.safeParse(value.slice(0, 10)).success && isIsoTimestampMs(Date.parse(value)),
		ValidationErrorCodes.INVALID_ISO_TIMESTAMP,
	);
