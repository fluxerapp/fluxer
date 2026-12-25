// SPDX-License-Identifier: AGPL-3.0-or-later

interface ExponentialBackoffOptions {
	readonly minDelay: number;
	readonly maxDelay: number;
	readonly factor?: number;
	readonly maxNumOfAttempts?: number;
	readonly jitter?: boolean;
	readonly jitterFactor?: number;
	readonly random?: () => number;
}

const DEFAULT_BACKOFF_FACTOR = 2;
const DEFAULT_BACKOFF_MAX_ATTEMPTS = Number.POSITIVE_INFINITY;
const DEFAULT_BACKOFF_USES_JITTER = true;
const DEFAULT_BACKOFF_JITTER_FACTOR = 0.25;

export class ExponentialBackoff {
	private attempts = 0;
	private readonly factor: number;
	private readonly maxAttempts: number;
	private readonly useJitter: boolean;
	private readonly jitterFactor: number;
	private readonly random: () => number;

	constructor(private readonly options: ExponentialBackoffOptions) {
		if (options.minDelay <= 0) {
			throw new Error('minDelay must be greater than 0');
		}
		if (options.maxDelay < options.minDelay) {
			throw new Error('maxDelay must be greater than or equal to minDelay');
		}
		let factor = DEFAULT_BACKOFF_FACTOR;
		if (options.factor != null) {
			factor = options.factor;
		}
		let maxAttempts = DEFAULT_BACKOFF_MAX_ATTEMPTS;
		if (options.maxNumOfAttempts != null) {
			maxAttempts = options.maxNumOfAttempts;
		}
		let useJitter = DEFAULT_BACKOFF_USES_JITTER;
		if (options.jitter != null) {
			useJitter = options.jitter;
		}
		let jitterFactor = DEFAULT_BACKOFF_JITTER_FACTOR;
		if (options.jitterFactor != null) {
			jitterFactor = options.jitterFactor;
		}
		let random = Math.random;
		if (options.random != null) {
			random = options.random;
		}
		this.factor = factor;
		this.maxAttempts = maxAttempts;
		this.useJitter = useJitter;
		this.jitterFactor = jitterFactor;
		this.random = random;
		if (this.factor <= 1) {
			throw new Error('factor must be greater than 1');
		}
		if (this.maxAttempts <= 0) {
			throw new Error('maxNumOfAttempts must be greater than 0');
		}
		if (this.jitterFactor < 0 || this.jitterFactor > 1) {
			throw new Error('jitterFactor must be between 0 and 1');
		}
	}

	next(): number {
		this.attempts++;
		const baseDelay = Math.min(this.options.minDelay * this.factor ** (this.attempts - 1), this.options.maxDelay);
		if (this.useJitter) {
			const maxJitter = baseDelay * this.jitterFactor;
			const jitter = (this.randomRatio() * 2 - 1) * maxJitter;
			return Math.max(this.options.minDelay, Math.min(baseDelay + jitter, this.options.maxDelay));
		}
		return baseDelay;
	}

	getCurrentAttempts(): number {
		return this.attempts;
	}

	getMaxAttempts(): number {
		return this.maxAttempts;
	}

	isExhausted(): boolean {
		return this.attempts >= this.maxAttempts;
	}

	getMinDelay(): number {
		return this.options.minDelay;
	}

	getMaxDelay(): number {
		return this.options.maxDelay;
	}

	reset(): void {
		this.attempts = 0;
	}

	private randomRatio(): number {
		const ratio = this.random();
		if (!Number.isFinite(ratio) || ratio <= 0) {
			return 0;
		}
		if (ratio >= 1) {
			return 1;
		}
		return ratio;
	}

	static create(minDelay: number, maxDelay: number, maxAttempts?: number): ExponentialBackoff {
		return new ExponentialBackoff({
			minDelay,
			maxDelay,
			maxNumOfAttempts: maxAttempts,
		});
	}
}
