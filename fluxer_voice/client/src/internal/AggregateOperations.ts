// SPDX-License-Identifier: AGPL-3.0-or-later

interface ThrowCollectedFailuresRequest {
	readonly failures: ReadonlyArray<unknown>;
	readonly message: string;
}

interface AppendFailureRequest {
	readonly failures: Array<unknown>;
	readonly failure: unknown;
	readonly maximumFlattenedFailures: number;
}

interface AggregateFailureTraversalFrame {
	readonly aggregate: AggregateError;
	readonly nestedFailures: ReadonlyArray<unknown>;
	nextIndex: number;
}

const AGGREGATE_FAILURE_MAX_DEPTH = 8;
const AGGREGATE_FAILURE_MAX_CHILDREN = 64;
const AGGREGATE_FAILURE_MAX_TRAVERSAL_NODES = 512;
const FAILURE_FLATTENING_MAX_ADDITIONAL_FAILURES = 256;

class MissingFailureReasonError extends Error {
	public constructor() {
		super('Operation failed without an error reason');
		this.name = 'MissingFailureReasonError';
	}
}

function normalizeFailureReason(failure: unknown): unknown {
	if (failure == null) {
		return new MissingFailureReasonError();
	}
	return failure;
}

function inspectAggregateFailure(failure: unknown): AggregateFailureTraversalFrame | null {
	try {
		if (!(failure instanceof AggregateError)) return null;
		if (Object.getPrototypeOf(failure) !== AggregateError.prototype) return null;
		if (Object.getOwnPropertyDescriptor(failure, 'cause') != null) return null;
		const errorsDescriptor = Object.getOwnPropertyDescriptor(failure, 'errors');
		if (errorsDescriptor == null || !('value' in errorsDescriptor)) return null;
		const errorsValue: unknown = errorsDescriptor.value;
		if (!Array.isArray(errorsValue)) return null;
		const lengthDescriptor = Object.getOwnPropertyDescriptor(errorsValue, 'length');
		if (lengthDescriptor == null || !('value' in lengthDescriptor)) return null;
		const lengthValue: unknown = lengthDescriptor.value;
		if (typeof lengthValue !== 'number' || !Number.isSafeInteger(lengthValue) || lengthValue < 0) return null;
		if (lengthValue > AGGREGATE_FAILURE_MAX_CHILDREN) return null;

		const nestedFailures: Array<unknown> = [];
		for (let index = 0; index < lengthValue; index += 1) {
			const nestedFailureDescriptor = Object.getOwnPropertyDescriptor(errorsValue, index.toString());
			if (nestedFailureDescriptor == null || !('value' in nestedFailureDescriptor)) return null;
			const nestedFailure: unknown = nestedFailureDescriptor.value;
			nestedFailures.push(normalizeFailureReason(nestedFailure));
		}
		return {aggregate: failure, nestedFailures, nextIndex: 1};
	} catch {
		return null;
	}
}

function appendFailure(request: AppendFailureRequest): boolean {
	const aggregateAncestors = new Set<AggregateError>();
	const traversalFrames: Array<AggregateFailureTraversalFrame> = [];
	const rootFailure = normalizeFailureReason(request.failure);
	let failure = rootFailure;
	let traversedNodes = 0;
	while (true) {
		traversedNodes += 1;
		if (
			traversedNodes > AGGREGATE_FAILURE_MAX_TRAVERSAL_NODES ||
			request.failures.length >= request.maximumFlattenedFailures
		) {
			return false;
		}
		failure = normalizeFailureReason(failure);
		const aggregateFrame = inspectAggregateFailure(failure);
		if (aggregateFrame != null) {
			if (aggregateAncestors.has(aggregateFrame.aggregate)) return false;
			if (aggregateFrame.nestedFailures.length === 0 || traversalFrames.length >= AGGREGATE_FAILURE_MAX_DEPTH) {
				request.failures.push(failure);
			} else {
				aggregateAncestors.add(aggregateFrame.aggregate);
				traversalFrames.push(aggregateFrame);
				const firstNestedFailure = aggregateFrame.nestedFailures[0];
				if (firstNestedFailure == null) {
					failure = new MissingFailureReasonError();
				} else {
					failure = firstNestedFailure;
				}
				continue;
			}
		} else {
			request.failures.push(failure);
		}

		let advanced = false;
		while (traversalFrames.length > 0) {
			const frame = traversalFrames[traversalFrames.length - 1];
			if (frame == null) {
				throw new Error('Aggregate failure traversal lost its active frame');
			}
			if (frame.nextIndex < frame.nestedFailures.length) {
				const nextFailure = frame.nestedFailures[frame.nextIndex];
				frame.nextIndex += 1;
				if (nextFailure == null) {
					failure = new MissingFailureReasonError();
				} else {
					failure = nextFailure;
				}
				advanced = true;
				break;
			}
			traversalFrames.length -= 1;
			aggregateAncestors.delete(frame.aggregate);
		}
		if (!advanced) return true;
	}
}

function flattenFailures(failures: ReadonlyArray<unknown>): Array<unknown> {
	const flattenedFailures: Array<unknown> = [];
	let remainingAdditionalFailures = FAILURE_FLATTENING_MAX_ADDITIONAL_FAILURES;
	for (const failure of failures) {
		const currentFailures: Array<unknown> = [];
		const flattened = appendFailure({
			failures: currentFailures,
			failure,
			maximumFlattenedFailures: remainingAdditionalFailures + 1,
		});
		if (!flattened) {
			flattenedFailures.push(normalizeFailureReason(failure));
			continue;
		}
		flattenedFailures.push(...currentFailures);
		remainingAdditionalFailures -= Math.max(0, currentFailures.length - 1);
	}
	return flattenedFailures;
}

export async function collectSettledFailures(operations: ReadonlyArray<PromiseLike<unknown>>): Promise<Array<unknown>> {
	const outcomes = await Promise.allSettled(operations);
	const failures: Array<unknown> = [];
	for (const outcome of outcomes) {
		if (outcome.status === 'rejected') {
			failures.push(normalizeFailureReason(outcome.reason));
		}
	}
	return flattenFailures(failures);
}

export function throwCollectedFailures(
	request: ThrowCollectedFailuresRequest & {readonly failures: readonly [unknown, ...Array<unknown>]},
): never;
export function throwCollectedFailures(request: ThrowCollectedFailuresRequest): void;
export function throwCollectedFailures(request: ThrowCollectedFailuresRequest): void {
	const flattenedFailures = flattenFailures(request.failures);
	if (flattenedFailures.length === 0) return;
	if (flattenedFailures.length === 1) {
		const failure = flattenedFailures[0];
		if (failure == null) throw new MissingFailureReasonError();
		throw failure;
	}
	throw new AggregateError(flattenedFailures, request.message);
}
