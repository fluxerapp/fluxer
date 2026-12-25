// SPDX-License-Identifier: AGPL-3.0-or-later

export const WorkerFaultKind = Object.freeze({
	WASM_OUT_OF_MEMORY: 'wasmOutOfMemory',
	WASM_TRAP: 'wasmTrap',
	JS_OUT_OF_MEMORY: 'jsOutOfMemory',
	SCRIPT_ERROR: 'scriptError',
} as const);

export type WorkerFaultKind = (typeof WorkerFaultKind)[keyof typeof WorkerFaultKind];

export interface WorkerFault {
	readonly kind: WorkerFaultKind;
	readonly message: string | null;
	readonly coreMemoryBytes: number | null;
	readonly failedAllocationBytes: number | null;
}

export const WORKER_FAULT_REPORTS_MAX = 16;

const WASM_MEMORY_REFUSED =
	/^WebAssembly\.\w+(?:\.\w+)*(?:\(\))?: .*(?:out of memory|could not allocate|cannot allocate|maximum memory size exceeded|failed to grow)/i;
const JS_MEMORY_REFUSED = /array buffer allocation failed|out of memory/i;
const UNCAUGHT_ERROR = /^(?:Uncaught )?(\w+)(?:: ([\s\S]*))?$/;

interface ErrorFields {
	readonly name: string;
	readonly message: string;
}

function errorFields(error: unknown): ErrorFields | null {
	if (error instanceof Error) {
		return {name: error.name, message: error.message};
	}
	if (typeof error !== 'string') {
		return null;
	}
	const uncaught = UNCAUGHT_ERROR.exec(error);
	return uncaught == null ? {name: '', message: error} : {name: uncaught[1], message: uncaught[2] ?? ''};
}

function faultMessage(error: unknown): string | null {
	if (error instanceof Error) {
		return `${error.name}: ${error.message}`;
	}
	return typeof error === 'string' ? error : null;
}

export function isWasmTrap(error: unknown): boolean {
	return error instanceof WebAssembly.RuntimeError || errorFields(error)?.name === 'RuntimeError';
}

function wasmMemoryRefused(fields: ErrorFields): boolean {
	return fields.name === 'RangeError' && WASM_MEMORY_REFUSED.test(fields.message);
}

function jsMemoryRefused(fields: ErrorFields): boolean {
	return (fields.name === 'RangeError' || fields.name === 'InternalError') && JS_MEMORY_REFUSED.test(fields.message);
}

function faultKind(error: unknown, failedAllocationBytes: number | null): WorkerFaultKind {
	if (isWasmTrap(error)) {
		return failedAllocationBytes == null ? WorkerFaultKind.WASM_TRAP : WorkerFaultKind.WASM_OUT_OF_MEMORY;
	}
	const fields = errorFields(error);
	if (fields != null && wasmMemoryRefused(fields)) {
		return WorkerFaultKind.WASM_OUT_OF_MEMORY;
	}
	if (fields != null && jsMemoryRefused(fields)) {
		return WorkerFaultKind.JS_OUT_OF_MEMORY;
	}
	return WorkerFaultKind.SCRIPT_ERROR;
}

export function describeWorkerFault(
	error: unknown,
	coreMemoryBytes: number | null,
	failedAllocationBytes: number | null,
): WorkerFault {
	return {
		kind: faultKind(error, failedAllocationBytes),
		message: faultMessage(error),
		coreMemoryBytes,
		failedAllocationBytes,
	};
}

export function listenForWorkerFaults(scope: EventTarget, report: (error: unknown) => void): void {
	scope.addEventListener('error', (event) => {
		const {error, message} = event as ErrorEvent;
		report(error ?? message);
	});
	scope.addEventListener('unhandledrejection', (event) => {
		report((event as PromiseRejectionEvent).reason);
	});
}
