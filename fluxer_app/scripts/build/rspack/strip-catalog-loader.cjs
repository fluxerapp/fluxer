// SPDX-License-Identifier: AGPL-3.0-or-later

const vm = require('node:vm');

const CATALOG_PATTERN = /JSON\.parse\(("(?:[^"\\]|\\.)*")\)/su;

function descriptorIds(exports) {
	const ids = new Set();
	const visit = (value, depth) => {
		if (typeof value !== 'object' || value === null) return;
		if (typeof value.id === 'string') {
			ids.add(value.id);
			return;
		}
		if (depth > 0) for (const nested of Object.values(value)) visit(nested, depth - 1);
	};
	for (const value of Object.values(exports)) visit(value, 1);
	return ids;
}

module.exports = function stripCatalogLoader(source) {
	const callback = this.async();
	const {messageModules} = this.getOptions();
	Promise.all(messageModules.map((request) => this.importModule(request)))
		.then((modules) => {
			const ids = new Set(modules.flatMap((exports) => [...descriptorIds(exports)]));
			const match = CATALOG_PATTERN.exec(source);
			if (match === null) throw new Error(`Could not read the compiled catalogue ${this.resourcePath}`);
			const messages = JSON.parse(vm.runInNewContext(match[1]));
			const kept = Object.fromEntries(Object.entries(messages).filter(([id]) => ids.has(id)));
			callback(null, `export const messages = ${JSON.stringify(kept)};\n`);
		})
		.catch((error) => callback(error));
};
