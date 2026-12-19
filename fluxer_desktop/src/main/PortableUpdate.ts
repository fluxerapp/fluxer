// SPDX-License-Identifier: AGPL-3.0-or-later

import {execFile, spawn} from 'node:child_process';
import {
	existsSync,
	mkdirSync,
	mkdtempSync,
	readdirSync,
	readFileSync,
	rmdirSync,
	rmSync,
	statSync,
	writeFileSync,
} from 'node:fs';
import {basename, dirname, join} from 'node:path';
import {promisify} from 'node:util';
import {isRunningFromAppImage} from '@electron/main/AppImageUpdate';
import {asStagingError, downloadVerifiedFile} from '@electron/main/VerifiedDownload';
import {app} from 'electron';

const execFileAsync = promisify(execFile);

export type PortableTarget = {
	directory: string;
	executableName: string;
	format: 'portable' | 'tar_gz';
};

export type StagedPortableUpdate = {
	version: string;
	payloadDirectory: string;
	entries: ReadonlyArray<string>;
};

type PortableDownloadProgress = {
	transferred: number;
	total: number;
};

const WORK_DIRECTORY_NAME = '.fluxer-update';
const WRITE_PROBE_PREFIX = '.fluxer-write-probe-';
const KEPT_ENTRIES: ReadonlySet<string> = new Set(['data', WORK_DIRECTORY_NAME]);
const LINUX_SANDBOX_HELPER = 'chrome-sandbox';
const ARCHIVE_MODE = 0o644;
const SETUID_BIT = 0o4000;
const EXTRACT_TIMEOUT_MS = 300_000;

const WINDOWS_SWAP_SCRIPT = [
	"$ErrorActionPreference = 'Stop';",
	'$launched = $false;',
	'$app = $env:FLUXER_SWAP_APP;',
	'$staged = $env:FLUXER_SWAP_STAGED;',
	'$work = $env:FLUXER_SWAP_WORK;',
	'$exe = Join-Path $app $env:FLUXER_SWAP_EXE;',
	"$names = $env:FLUXER_SWAP_ENTRIES -split '/';",
	'$quote = [string][char]34;',
	'$arguments = @($env:FLUXER_SWAP_ARGS -split [char]10 | Where-Object { $_ } | ForEach-Object { $quote + $_ + $quote });',
	'$parent = [int]$env:FLUXER_SWAP_PID;',
	"$backup = Join-Path $work 'backup';",
	"$failed = Join-Path $work 'failed';",
	"$pending = Join-Path $work 'pending';",
	"foreach ($key in @('APP', 'STAGED', 'WORK', 'EXE', 'ENTRIES', 'ARGS', 'PID')) { Remove-Item -LiteralPath ('Env:FLUXER_SWAP_' + $key) -ErrorAction SilentlyContinue };",
	'function Start-Fluxer { $script:launched = $true; if ($arguments.Count -gt 0) { Start-Process -FilePath $exe -ArgumentList $arguments -PassThru } else { Start-Process -FilePath $exe -PassThru } };',
	'trap { if (-not $launched) { Start-Fluxer | Out-Null }; exit };',
	'function Move-Entries($from, $to) {',
	'$moved = @();',
	'try {',
	'foreach ($name in $names) { $source = Join-Path $from $name; if (Test-Path -LiteralPath $source) { Move-Item -LiteralPath $source -Destination (Join-Path $to $name) -Force; $moved = @($name) + $moved } };',
	'return $true',
	'} catch {',
	'foreach ($name in $moved) { Move-Item -LiteralPath (Join-Path $to $name) -Destination (Join-Path $from $name) -Force -ErrorAction SilentlyContinue };',
	'return $false',
	'}',
	'};',
	'function Swap-Entries($incoming, $outgoing) {',
	'for ($attempt = 0; $attempt -lt 120; $attempt++) {',
	'if (Move-Entries $app $outgoing) { if (Move-Entries $incoming $app) { return $true }; Move-Entries $outgoing $app | Out-Null };',
	'Start-Sleep -Milliseconds 500',
	'};',
	'return $false',
	'};',
	'Wait-Process -Id $parent -Timeout 60 -ErrorAction SilentlyContinue;',
	'if (Get-Process -Id $parent -ErrorAction SilentlyContinue) { exit };',
	'if (-not (Swap-Entries $staged $backup)) { Remove-Item -LiteralPath $pending -Force -ErrorAction SilentlyContinue; Start-Fluxer | Out-Null; exit };',
	'$child = Start-Fluxer;',
	'$deadline = (Get-Date).AddSeconds(120);',
	'$exitedAt = $null;',
	'while ((Test-Path -LiteralPath $pending) -and ((Get-Date) -lt $deadline)) {',
	'if (($null -eq $exitedAt) -and $child.HasExited) { $exitedAt = Get-Date };',
	'if (($null -ne $exitedAt) -and ((Get-Date) -gt $exitedAt.AddSeconds(5))) { break };',
	'Start-Sleep -Milliseconds 250',
	'};',
	'if (-not (Test-Path -LiteralPath $pending)) { Remove-Item -LiteralPath $work -Recurse -Force -ErrorAction SilentlyContinue; exit };',
	'if ($null -eq $exitedAt) { exit };',
	'Remove-Item -LiteralPath $pending -Force;',
	'if (Swap-Entries $backup $failed) { Start-Fluxer | Out-Null }',
].join(' ');

const LINUX_SWAP_SCRIPT = [
	'pid="$FLUXER_SWAP_PID"; app="$FLUXER_SWAP_APP"; staged="$FLUXER_SWAP_STAGED"; work="$FLUXER_SWAP_WORK"; exe="$app/$FLUXER_SWAP_EXE"; names="$FLUXER_SWAP_ENTRIES"',
	'unset FLUXER_SWAP_PID FLUXER_SWAP_APP FLUXER_SWAP_STAGED FLUXER_SWAP_WORK FLUXER_SWAP_EXE FLUXER_SWAP_ENTRIES',
	'backup="$work/backup"; failed="$work/failed"; pending="$work/pending"',
	'cd /proc/self/fd && for n in *; do case "$n" in 0|1|2) ;; [0-9]) eval "exec $n>&-";; *) [ -n "$BASH_VERSION" ] && eval "exec $n>&-";; esac; done',
	'cd "$app" || cd /',
	'set -f',
	'IFS=/',
	'alive() { state=$(sed -n "s/.*) \\(.\\).*/\\1/p" "/proc/$1/stat" 2>/dev/null); [ -n "$state" ] && [ "$state" != Z ]; }',
	'move_entries() {',
	'moved=',
	'for name in $names; do',
	'if [ -e "$1/$name" ] || [ -L "$1/$name" ]; then',
	'if mv "$1/$name" "$2/$name"; then moved="$name/$moved"; else for back in $moved; do mv "$2/$back" "$1/$back"; done; return 1; fi',
	'fi',
	'done',
	'}',
	'swap_entries() {',
	'attempt=0',
	'while [ "$attempt" -lt 120 ]; do',
	'if move_entries "$app" "$2"; then move_entries "$1" "$app" && return 0; move_entries "$2" "$app"; fi',
	'attempt=$((attempt + 1)); sleep 0.5',
	'done',
	'return 1',
	'}',
	'launch() { "$exe" "$@" </dev/null >/dev/null 2>&1 & child=$!; }',
	'waited=0; while [ "$waited" -lt 600 ] && alive "$pid"; do sleep 0.1; waited=$((waited + 1)); done',
	'alive "$pid" && exit 0',
	'if ! swap_entries "$staged" "$backup"; then rm -f "$pending"; launch "$@"; exit 0; fi',
	'launch "$@"',
	'waited=0; exited=-1',
	'while [ -e "$pending" ] && [ "$waited" -lt 1200 ]; do',
	'if [ "$exited" -lt 0 ] && ! alive "$child"; then exited=$waited; fi',
	'if [ "$exited" -ge 0 ] && [ $((waited - exited)) -ge 50 ]; then break; fi',
	'sleep 0.1; waited=$((waited + 1))',
	'done',
	'if [ ! -e "$pending" ]; then rm -rf "$work"; exit 0; fi',
	'[ "$exited" -lt 0 ] && exit 0',
	'rm -f "$pending"',
	'swap_entries "$backup" "$failed" && launch "$@"',
].join('\n');

function windowsSystemPath(...segments: ReadonlyArray<string>): string {
	return join(process.env.SystemRoot ?? 'C:\\Windows', 'System32', ...segments);
}

function windowsPowerShellPath(): string {
	return windowsSystemPath('WindowsPowerShell', 'v1.0', 'powershell.exe');
}

function workDirectory(target: PortableTarget): string {
	return join(target.directory, WORK_DIRECTORY_NAME);
}

function pendingPath(directory: string): string {
	return join(directory, WORK_DIRECTORY_NAME, 'pending');
}

function isDirectoryWritable(directory: string): boolean {
	try {
		rmdirSync(mkdtempSync(join(directory, WRITE_PROBE_PREFIX)));
		return true;
	} catch {
		return false;
	}
}

export function resolvePortableTarget(): PortableTarget | null {
	let format: PortableTarget['format'];
	if (process.platform === 'win32') {
		if (!existsSync(windowsSystemPath('tar.exe')) || !existsSync(windowsPowerShellPath())) return null;
		format = 'portable';
	} else if (process.platform === 'linux') {
		if (isRunningFromAppImage()) return null;
		format = 'tar_gz';
	} else {
		return null;
	}
	const directory = dirname(process.execPath);
	if (!isDirectoryWritable(directory)) return null;
	return {directory, executableName: basename(process.execPath), format};
}

async function extractArchive(target: PortableTarget, archive: string, destination: string): Promise<void> {
	if (target.format === 'portable') {
		await execFileAsync(windowsSystemPath('tar.exe'), ['-xf', archive, '-C', destination], {
			timeout: EXTRACT_TIMEOUT_MS,
			windowsHide: true,
		});
		return;
	}
	await execFileAsync('tar', ['-xzf', archive, '-C', destination], {timeout: EXTRACT_TIMEOUT_MS});
}

function locatePayload(extracted: string, executableName: string): string {
	if (existsSync(join(extracted, executableName))) return extracted;
	const entries = readdirSync(extracted);
	if (entries.length === 1 && existsSync(join(extracted, entries[0], executableName))) {
		return join(extracted, entries[0]);
	}
	throw new Error(`The update archive does not contain ${executableName}`);
}

export async function stagePortableUpdate(options: {
	target: PortableTarget;
	version: string;
	url: string;
	expectedSha256: string;
	onProgress?: (progress: PortableDownloadProgress) => void;
	fetchImpl: typeof fetch;
}): Promise<StagedPortableUpdate> {
	const work = workDirectory(options.target);
	try {
		rmSync(work, {recursive: true, force: true});
		mkdirSync(work);
	} catch (error) {
		throw asStagingError(error);
	}
	try {
		const archive = join(work, 'archive');
		await downloadVerifiedFile({
			url: options.url,
			destination: archive,
			expectedSha256: options.expectedSha256,
			mode: ARCHIVE_MODE,
			onProgress: options.onProgress,
			fetchImpl: options.fetchImpl,
		});
		const extracted = join(work, 'staged');
		mkdirSync(extracted);
		await extractArchive(options.target, archive, extracted);
		rmSync(archive, {force: true});
		const payloadDirectory = locatePayload(extracted, options.target.executableName);
		const entries = readdirSync(payloadDirectory).filter((entry) => !KEPT_ENTRIES.has(entry));
		return {version: options.version, payloadDirectory, entries};
	} catch (error) {
		discardPortableUpdate(options.target);
		throw asStagingError(error);
	}
}

function isSetuidSandboxHelper(target: PortableTarget): boolean {
	if (process.platform !== 'linux') return false;
	try {
		return (statSync(join(target.directory, LINUX_SANDBOX_HELPER)).mode & SETUID_BIT) !== 0;
	} catch {
		return false;
	}
}

function relaunchArguments(): Array<string> {
	return process.argv.slice(1).filter((argument) => !argument.includes('"') && !argument.includes('\n'));
}

export function applyStagedPortableUpdate(target: PortableTarget, staged: StagedPortableUpdate): void {
	if (!existsSync(join(staged.payloadDirectory, target.executableName))) {
		throw new Error('The staged portable update is gone');
	}
	const work = workDirectory(target);
	for (const name of ['backup', 'failed']) {
		rmSync(join(work, name), {recursive: true, force: true});
		mkdirSync(join(work, name));
	}
	const keepSandboxHelper = isSetuidSandboxHelper(target);
	const entries = staged.entries.filter((entry) => !(keepSandboxHelper && entry === LINUX_SANDBOX_HELPER));
	writeFileSync(pendingPath(target.directory), staged.version, 'utf8');
	const env = {
		...process.env,
		FLUXER_SWAP_PID: String(process.pid),
		FLUXER_SWAP_APP: target.directory,
		FLUXER_SWAP_STAGED: staged.payloadDirectory,
		FLUXER_SWAP_WORK: work,
		FLUXER_SWAP_EXE: target.executableName,
		FLUXER_SWAP_ENTRIES: entries.join('/'),
	};
	const child =
		process.platform === 'win32'
			? spawn(
					windowsPowerShellPath(),
					['-NoProfile', '-NonInteractive', '-WindowStyle', 'Hidden', '-Command', WINDOWS_SWAP_SCRIPT],
					{
						cwd: target.directory,
						detached: true,
						stdio: 'ignore',
						windowsHide: true,
						env: {...env, FLUXER_SWAP_ARGS: relaunchArguments().join('\n')},
					},
				)
			: spawn('/bin/sh', ['-c', LINUX_SWAP_SCRIPT, 'fluxer-portable-swap', ...process.argv.slice(1)], {
					cwd: target.directory,
					detached: true,
					stdio: 'ignore',
					env,
				});
	if (child.pid === undefined) {
		rmSync(pendingPath(target.directory), {force: true});
		throw new Error('The portable update helper did not start');
	}
	child.unref();
}

export function confirmPortableUpdate(): void {
	const pending = pendingPath(dirname(process.execPath));
	try {
		if (readFileSync(pending, 'utf8').trim() === app.getVersion()) {
			rmSync(pending, {force: true});
		}
	} catch {}
}

export function discardPortableUpdate(target: PortableTarget): void {
	try {
		rmSync(workDirectory(target), {recursive: true, force: true});
	} catch {}
}
