// SPDX-License-Identifier: AGPL-3.0-or-later

import {registerRequestBodySchema} from '@app/api/middleware/RequestBodyBinaryFields';
import {requireRequestJsonBody} from '@app/api/utils/RequestJsonBody';
import {initializeFluxerErrorMap} from '@app/api/ZodErrorMap';
import type {ValidationErrorCode} from '@fluxer/constants/src/ValidationErrorCodes';
import {isValidationErrorCode, ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {
	InputValidationError,
	type LocalizedValidationError,
} from '@fluxer/errors/src/domains/core/InputValidationError';
import type {ValidationError} from '@fluxer/errors/src/domains/core/ValidationError';
import {ClientClosedRequestError, isRequestBodyAborted} from '@fluxer/errors/src/error_handling/ClientAbort';
import {schemaMetadata} from '@fluxer/schema/src/SchemaMetadata';
import type {Context, Env, Input, MiddlewareHandler, TypedResponse, ValidationTargets} from 'hono';
import {
	type core,
	type input,
	type output,
	ZodArray,
	ZodNullable,
	ZodObject,
	ZodOptional,
	type ZodSafeParseResult,
	type ZodType,
} from 'zod';

initializeFluxerErrorMap();

const MAX_REPORTED_VALIDATION_ISSUES = 100;

function isEmptyObject(obj: object): boolean {
	return Object.keys(obj).length === 0;
}

function getValidationErrorCode(message: string): ValidationErrorCode {
	if (isValidationErrorCode(message)) {
		return message;
	}
	return ValidationErrorCodes.INVALID_FORMAT;
}

function extractVariablesFromIssue(issue: core.$ZodIssue): Record<string, unknown> {
	const path = issue.path;
	const fieldName = path.length > 0 ? String(path[path.length - 1]) : 'field';
	if (issue.code === 'too_small') {
		return {name: fieldName, min: issue.minimum, minValue: issue.minimum};
	}
	if (issue.code === 'too_big') {
		return {name: fieldName, max: issue.maximum, maxLength: issue.maximum, maxValue: issue.maximum};
	}
	if (issue.code === 'invalid_type') {
		return {name: fieldName, expected: issue.expected};
	}
	if (issue.code === 'custom' && issue.params) {
		return {name: fieldName, ...issue.params};
	}
	return {name: fieldName};
}

function convertEmptyValuesToNull(obj: unknown, schema?: core.$ZodType, isRoot = true): unknown {
	while (schema instanceof ZodOptional || schema instanceof ZodNullable) schema = schema.unwrap();
	const metadata = schema ? schemaMetadata.get(schema) : undefined;
	if (metadata?.preserveEmptyValues) return obj;
	if (typeof obj === 'string' && obj === '') return null;
	if (Array.isArray(obj)) {
		const element = schema instanceof ZodArray ? schema.element : undefined;
		return obj.map((item) => convertEmptyValuesToNull(item, element, false));
	}
	if (obj !== null && typeof obj === 'object') {
		if (isEmptyObject(obj) && !isRoot) return null;
		const shape = schema instanceof ZodObject ? schema.shape : undefined;
		const processed = Object.fromEntries(
			Object.entries(obj).map(([key, value]) => [
				key,
				convertEmptyValuesToNull(value, shape && Object.hasOwn(shape, key) ? shape[key] : undefined, false),
			]),
		);
		if (!isRoot && !metadata?.preserveNullFields && Object.values(processed).every((value) => value === null)) {
			return null;
		}
		return processed;
	}
	return obj;
}

type HasUndefined<T> = undefined extends T ? true : false;
type ValidatorTarget = 'json' | 'form' | 'query' | 'param' | 'header';
type Hook<
	T extends ZodType,
	E extends Env,
	P extends string,
	Target extends ValidatorTarget = ValidatorTarget,
	V extends Input = Input,
	O = Record<string, unknown>,
> = (
	result: ZodSafeParseResult<output<T>> & {
		target: Target;
	},
	c: Context<E, P, V>,
) => Response | undefined | TypedResponse<O> | Promise<Response | undefined | TypedResponse<O>>;
type PreHook<E extends Env, P extends string, Target extends ValidatorTarget, V extends Input> = (
	value: unknown,
	c: Context<E, P, V>,
	target: Target,
) => unknown | Promise<unknown>;
type SchemaSelector<T extends ZodType, E extends Env, P extends string, V extends Input> = (
	c: Context<E, P, V>,
) => ZodType<output<T>> | null | Promise<ZodType<output<T>> | null>;
type ValidatorOptions<
	T extends ZodType,
	E extends Env,
	P extends string,
	Target extends ValidatorTarget,
	V extends Input,
> = {
	pre?: PreHook<E, P, Target, V>;
	schemaFor?: SchemaSelector<T, E, P, V>;
	post?: Hook<T, E, P, Target, V>;
};

export function inputValidationErrorFromZodIssues(issues: Array<core.$ZodIssue>): InputValidationError {
	const errors: Array<ValidationError> = [];
	const localizedErrors: Array<LocalizedValidationError> = [];
	const seen = new Set<string>();
	for (const issue of issues.slice(0, MAX_REPORTED_VALIDATION_ISSUES)) {
		const path = issue.path.length > 0 ? issue.path.map(String).join('.') : 'root';
		const code = getValidationErrorCode(issue.message);
		const key = `${path}|${code}`;
		if (seen.has(key)) continue;
		seen.add(key);
		const variables = extractVariablesFromIssue(issue);
		errors.push({path, message: code, code});
		localizedErrors.push({path, code, variables});
	}
	return new InputValidationError(errors, localizedErrors);
}

export const Validator = <
	T extends ZodType,
	Target extends ValidatorTarget,
	E extends Env,
	P extends string,
	In = input<T>,
	Out = output<T>,
	I extends Input = {
		in: HasUndefined<In> extends true
			? {
					[K in Target]?: In extends ValidationTargets[K]
						? In
						: {
								[K2 in keyof In]?: ValidationTargets[K][K2];
							};
				}
			: {
					[K in Target]: In extends ValidationTargets[K]
						? In
						: {
								[K2 in keyof In]: ValidationTargets[K][K2];
							};
				};
		out: {
			[K in Target]: Out;
		};
	},
	V extends I = I,
>(
	target: Target,
	schema: T,
	hookOrOptions?: Hook<T, E, P, Target, V> | ValidatorOptions<T, E, P, Target, V>,
): MiddlewareHandler<E, P, V> => {
	const options: ValidatorOptions<T, E, P, Target, V> =
		typeof hookOrOptions === 'function' ? {post: hookOrOptions} : (hookOrOptions ?? {});
	if (target === 'json') {
		registerRequestBodySchema(schema);
	}
	return async (c, next): Promise<Response | undefined> => {
		let value: unknown;
		switch (target) {
			case 'json':
				value = await requireRequestJsonBody(c.req).catch((error: unknown) => {
					throw isRequestBodyAborted(c) ? new ClientClosedRequestError() : error;
				});
				break;
			case 'form': {
				const formData = await c.req.formData();
				type FormDataEntry = File | string;
				type FormValue = FormDataEntry | Array<FormDataEntry>;
				const form: Record<string, FormValue> = {};
				formData.forEach((formValue, key) => {
					const existingValue = form[key];
					if (key.endsWith('[]')) {
						let list: Array<FormDataEntry>;
						if (Array.isArray(existingValue)) {
							list = existingValue;
						} else if (existingValue !== undefined) {
							list = [existingValue];
						} else {
							list = [];
						}
						list.push(formValue);
						form[key] = list;
					} else if (Array.isArray(existingValue)) {
						existingValue.push(formValue);
					} else if (existingValue !== undefined) {
						form[key] = [existingValue, formValue];
					} else {
						form[key] = formValue;
					}
				});
				value = form;
				break;
			}
			case 'query':
				value = Object.fromEntries(
					Object.entries(c.req.queries()).map(([k, v]) => (v.length === 1 ? [k, v[0]] : [k, v])),
				);
				break;
			case 'param':
				value = c.req.param();
				break;
			case 'header':
				value = c.req.header();
				break;
		}
		if (options.pre) {
			value = await options.pre(value, c, target);
		}
		const activeSchema = (await options.schemaFor?.(c)) ?? (schema as ZodType<output<T>>);
		const transformedValue = convertEmptyValuesToNull(value, activeSchema);
		const result = await activeSchema.safeParseAsync(transformedValue);
		if (options.post) {
			const hookResult = await options.post({...result, target}, c);
			if (hookResult) {
				if (hookResult instanceof Response) return hookResult;
				if ('response' in hookResult && hookResult.response instanceof Response) return hookResult.response;
			}
		}
		if (!result.success) {
			throw inputValidationErrorFromZodIssues(result.error.issues);
		}
		c.req.addValidatedData(target, result.data as ValidationTargets[Target]);
		await next();
		return;
	};
};
