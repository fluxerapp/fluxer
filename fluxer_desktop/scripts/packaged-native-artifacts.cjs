// SPDX-License-Identifier: AGPL-3.0-or-later

const fs = require('node:fs/promises');
const path = require('node:path');

function shipsFluxerVoiceAddonOnChannel(buildChannel) {
	return buildChannel !== 'stable';
}

function packagedResourcesDir(context) {
	if (context.electronPlatformName === 'darwin' || context.electronPlatformName === 'mas') {
		return path.join(context.appOutDir, `${context.packager.appInfo.productFilename}.app`, 'Contents', 'Resources');
	}
	return path.join(context.appOutDir, 'resources');
}

function packagedUnpackedNodeModulesDir(context, buildChannel) {
	const resourcesDir = shipsFluxerVoiceAddonOnChannel(buildChannel)
		? packagedResourcesDir(context)
		: path.join(context.appOutDir, 'resources');
	return path.join(resourcesDir, 'app.asar.unpacked', 'node_modules');
}

function packagePathParts(packageName) {
	const parts = packageName.split('/');
	if (parts.length === 2 && parts[0].startsWith('@')) {
		return parts;
	}
	return [packageName];
}

function packagedNativeArtifactPath(context, artifact, buildChannel) {
	return path.join(
		packagedUnpackedNodeModulesDir(context, buildChannel),
		...packagePathParts(artifact.packageName),
		artifact.relativePath,
	);
}

async function fileExists(filePath) {
	return fs
		.stat(filePath)
		.then((stat) => stat.isFile())
		.catch((error) => {
			if (error && error.code === 'ENOENT') {
				return false;
			}
			throw error;
		});
}

async function copyMissingPackagedNativeArtifacts(context, artifacts, appDir, buildChannel) {
	for (const artifact of artifacts) {
		const sourcePath = path.join(
			appDir,
			'node_modules',
			...packagePathParts(artifact.packageName),
			artifact.relativePath,
		);
		const targetPath = packagedNativeArtifactPath(context, artifact, buildChannel);
		if ((await fileExists(targetPath)) || !(await fileExists(sourcePath))) {
			continue;
		}
		await fs.mkdir(path.dirname(targetPath), {recursive: true});
		await fs.copyFile(sourcePath, targetPath);
	}
}

async function missingPackagedNativeArtifacts(context, artifacts, buildChannel) {
	const entries = [];
	const missing = [];
	for (const artifact of artifacts) {
		const label = `${artifact.packageName}/${artifact.relativePath}`;
		const artifactPath = packagedNativeArtifactPath(context, artifact, buildChannel);
		entries.push({label, path: artifactPath});
		if (!(await fileExists(artifactPath))) {
			missing.push(label);
		}
	}
	return {entries, missing};
}

module.exports = {
	copyMissingPackagedNativeArtifacts,
	fileExists,
	missingPackagedNativeArtifacts,
	packagePathParts,
	packagedResourcesDir,
	packagedUnpackedNodeModulesDir,
	shipsFluxerVoiceAddonOnChannel,
};
