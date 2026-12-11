// SPDX-License-Identifier: AGPL-3.0-or-later

import type {IKVPipeline} from '@pkgs/kv_client/src/IKVProvider';
import {createInvalidResponseError} from '@pkgs/kv_client/src/KVClientError';
import type {ChainableCommander} from 'ioredis';

type PipelineExecResult = [Error | null, unknown];
type PipelineCommandReply = [Error] | PipelineExecResult;

type PipelineCommand = (commander: ChainableCommander) => void;

interface KVPipelineOptions {
	run: (exec: (commander: ChainableCommander) => Promise<unknown>) => Promise<unknown>;
	normalizeError: (command: string, error: unknown) => Error;
	mode: 'pipeline' | 'multi';
}

export class KVPipeline implements IKVPipeline {
	private readonly run: KVPipelineOptions['run'];
	private readonly normalizeError: (command: string, error: unknown) => Error;
	private readonly mode: 'pipeline' | 'multi';
	private commands: Array<PipelineCommand> = [];

	constructor(options: KVPipelineOptions) {
		this.run = options.run;
		this.normalizeError = options.normalizeError;
		this.mode = options.mode;
	}

	setex(key: string, ttlSeconds: number, value: string): this {
		this.commands.push((commander) => commander.setex(key, ttlSeconds, value));
		return this;
	}

	del(key: string): this {
		this.commands.push((commander) => commander.del(key));
		return this;
	}

	expire(key: string, ttlSeconds: number): this {
		this.commands.push((commander) => commander.expire(key, ttlSeconds));
		return this;
	}

	sadd(key: string, ...members: Array<string>): this {
		this.commands.push((commander) => commander.sadd(key, ...members));
		return this;
	}

	hgetall(key: string): this {
		this.commands.push((commander) => commander.hgetall(key));
		return this;
	}

	hset(key: string, field: string, value: string): this {
		this.commands.push((commander) => commander.hset(key, field, value));
		return this;
	}

	hdel(key: string, ...fields: Array<string>): this {
		this.commands.push((commander) => commander.hdel(key, ...fields));
		return this;
	}

	async exec(): Promise<Array<PipelineExecResult>> {
		const command = `${this.mode}.exec`;
		const commands = this.commands;
		this.commands = [];
		try {
			const rawResults = await this.run(async (commander) => {
				for (const add of commands) {
					add(commander);
				}
				return await commander.exec();
			});
			if (!Array.isArray(rawResults) || rawResults.length !== commands.length) {
				throw createInvalidResponseError(command, `${commands.length} command results`);
			}
			return Array.from(rawResults, (result: unknown): PipelineExecResult => {
				if (!isPipelineCommandReply(result)) {
					throw createInvalidResponseError(command, 'an error/value pair for every command');
				}
				return [result[0], result[1]];
			});
		} catch (error) {
			throw this.normalizeError(command, error);
		}
	}
}

function isPipelineCommandReply(value: unknown): value is PipelineCommandReply {
	if (!Array.isArray(value)) return false;
	if (value[0] instanceof Error) return value.length === 1 || value.length === 2;
	return value.length === 2 && value[0] === null && value[1] !== undefined;
}
