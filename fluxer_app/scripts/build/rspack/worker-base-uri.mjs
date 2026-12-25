// SPDX-License-Identifier: AGPL-3.0-or-later

const BASE_URI_RUNTIME_MODULE = 'base_uri';
const UNSET_BASE_URI_PATTERN = /^(\S+)\s*=\s*undefined;\s*$/u;

export function workerBaseUriPlugin() {
	return {
		apply(compiler) {
			compiler.hooks.thisCompilation.tap('WorkerBaseUriPlugin', (compilation) => {
				compilation.hooks.runtimeModule.tap('WorkerBaseUriPlugin', (module) => {
					if (module.name !== BASE_URI_RUNTIME_MODULE || module.source == null) {
						return;
					}
					const match = UNSET_BASE_URI_PATTERN.exec(module.source.source.toString('utf-8'));
					if (match == null) {
						return;
					}
					module.source.source = Buffer.from(`${match[1]} = self.location.href;\n`, 'utf-8');
				});
			});
		},
	};
}
