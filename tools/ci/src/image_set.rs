// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::common::{CommandSpec, output_text, parse_version_instant, run_command};
use anyhow::{Context, Result, ensure};
use clap::{Args, Subcommand};
use serde::Deserialize;
use std::collections::BTreeSet;

const DEFAULT_REGISTRY: &str = "ghcr.io/fluxerapp";
const RELEASE_IMAGE: &str = "fluxer";
const RELEASE_TAG_PREFIX: &str = "fluxer-release@";
const RELEASE_MOVING_TAGS: &[&str] = &["latest"];
const COMPONENT_MOVING_TAGS: &[&str] = &["v1", "latest"];
const OCI_INDEX_MEDIA_TYPE: &str = "application/vnd.oci.image.index.v1+json";
const DOCKER_MANIFEST_LIST_MEDIA_TYPE: &str =
    "application/vnd.docker.distribution.manifest.list.v2+json";
const REQUIRED_PLATFORMS: &[(&str, &str)] = &[("linux", "amd64"), ("linux", "arm64")];

const COMPONENTS: &[&str] = &[
    "fluxer-admin",
    "fluxer-api",
    "fluxer-app-proxy",
    "fluxer-docs",
    "fluxer-gateway",
    "fluxer-gifs",
    "fluxer-media-proxy",
    "fluxer-messages",
    "fluxer-push",
    "fluxer-snowflakes",
    "fluxer-stage-relay",
    "fluxer-static",
    "fluxer-unfurl",
    "fluxer-users",
];

#[derive(Debug, Args, Clone)]
pub struct ImageSetArgs {
    #[command(subcommand)]
    command: ImageSetCommand,
}

#[derive(Debug, Subcommand, Clone)]
#[clap(rename_all = "kebab_case")]
enum ImageSetCommand {
    PromoteRelease(PromoteReleaseArgs),
}

#[derive(Debug, Args, Clone)]
struct PromoteReleaseArgs {
    #[arg(long)]
    version: String,
    #[arg(long)]
    commit: Option<String>,
    #[arg(long, default_value = DEFAULT_REGISTRY)]
    registry: String,
    #[arg(long)]
    dry_run: bool,
}

#[derive(Debug, Deserialize)]
struct RegistryManifest {
    #[serde(rename = "mediaType")]
    media_type: String,
    digest: String,
    #[serde(default)]
    manifests: Vec<RegistryManifestEntry>,
}

#[derive(Debug, Deserialize)]
struct RegistryManifestEntry {
    #[serde(default)]
    platform: Option<RegistryPlatform>,
}

#[derive(Debug, Deserialize)]
struct RegistryPlatform {
    os: String,
    architecture: String,
}

#[derive(Debug)]
struct ReleaseImage {
    name: &'static str,
    version: String,
    tags: Vec<String>,
}

pub fn run(args: ImageSetArgs) -> Result<()> {
    match args.command {
        ImageSetCommand::PromoteRelease(args) => run_promote_release(args),
    }
}

fn run_promote_release(args: PromoteReleaseArgs) -> Result<()> {
    parse_version_instant(&args.version)?;
    validate_registry(&args.registry)?;
    let commit = git_commit(
        args.commit
            .as_deref()
            .map(str::trim)
            .filter(|commit| !commit.is_empty())
            .map(str::to_string)
            .unwrap_or_else(|| format!("{RELEASE_TAG_PREFIX}{}", args.version))
            .as_str(),
    )?;
    let merged = output_text(CommandSpec::new("git").args([
        "tag",
        "--merged",
        &commit,
        "--list",
        "fluxer-*@*",
    ]))?;
    let images = release_images(&args.version, merged.lines())?;
    println!(
        "fluxer-release@{} at {commit} moves these tags:",
        args.version
    );

    let mut moves = Vec::new();
    for image in &images {
        let repository = format!("{}/{}", args.registry, image.name);
        let digest = inspect_digest(&format!("{repository}:{}", image.version))?;
        let mut stale = Vec::new();
        for tag in &image.tags {
            let current = inspect_digest(&format!("{repository}:{tag}"))
                .unwrap_or_else(|_| "none".to_string());
            let state = if current == digest {
                "unchanged"
            } else {
                "moves"
            };
            println!(
                "  {repository}:{tag} {current} -> {digest} ({}:{}) {state}",
                image.name, image.version
            );
            if current != digest {
                stale.push(tag.clone());
            }
        }
        if !stale.is_empty() {
            moves.push((repository, digest, stale));
        }
    }

    if args.dry_run {
        println!("Dry run, so no tag moved.");
        return Ok(());
    }
    for (repository, digest, tags) in &moves {
        run_command(promote_command(repository, digest, tags))?;
        for tag in tags {
            let moved = inspect_digest(&format!("{repository}:{tag}"))?;
            ensure!(
                &moved == digest,
                "{repository}:{tag} is {moved} after the move, expected {digest}"
            );
        }
    }
    println!("{} images had tags to move.", moves.len());
    Ok(())
}

fn release_images<'a>(
    version: &str,
    merged_tags: impl IntoIterator<Item = &'a str>,
) -> Result<Vec<ReleaseImage>> {
    let merged: Vec<&str> = merged_tags.into_iter().map(str::trim).collect();
    let mut images = vec![ReleaseImage {
        name: RELEASE_IMAGE,
        version: version.to_string(),
        tags: RELEASE_MOVING_TAGS
            .iter()
            .map(|tag| tag.to_string())
            .collect(),
    }];
    for component in COMPONENTS {
        let prefix = format!("{component}@");
        let newest = merged
            .iter()
            .filter_map(|tag| tag.strip_prefix(&prefix))
            .filter_map(|candidate| {
                parse_version_instant(candidate)
                    .ok()
                    .map(|instant| (instant, candidate))
            })
            .max()
            .map(|(_, candidate)| candidate.to_string())
            .with_context(|| {
                format!("fluxer-release@{version} contains no {component} release, so its tags can't move")
            })?;
        images.push(ReleaseImage {
            name: component,
            version: newest,
            tags: COMPONENT_MOVING_TAGS
                .iter()
                .map(|tag| tag.to_string())
                .collect(),
        });
    }
    Ok(images)
}

fn git_commit(reference: &str) -> Result<String> {
    output_text(
        CommandSpec::new("git")
            .args(["rev-parse", "--verify"])
            .arg(format!("{reference}^{{commit}}")),
    )
    .with_context(|| format!("{reference} is not a commit in this checkout"))
}

fn promote_command(image: &str, digest: &str, tags: &[String]) -> CommandSpec {
    let mut spec = CommandSpec::new("docker").args(["buildx", "imagetools", "create"]);
    for tag in tags {
        spec = spec.arg("-t").arg(format!("{image}:{tag}"));
    }
    spec.arg(format!("{image}@{digest}"))
}

fn validate_digest(digest: &str) -> Result<String> {
    let value = digest.trim();
    let hex = value
        .strip_prefix("sha256:")
        .with_context(|| format!("Invalid image digest {value:?}: expected sha256:<64 hex>"))?;
    ensure!(
        hex.len() == 64
            && hex
                .bytes()
                .all(|byte| byte.is_ascii_digit() || (b'a'..=b'f').contains(&byte)),
        "Invalid image digest {value:?}: expected sha256:<64 hex>"
    );
    Ok(value.to_string())
}

fn validate_registry(registry: &str) -> Result<()> {
    ensure!(!registry.is_empty(), "Registry must not be empty");
    ensure!(
        !registry.chars().any(char::is_whitespace),
        "Invalid registry {registry:?}: whitespace is not allowed"
    );
    ensure!(
        !registry.ends_with('/'),
        "Invalid registry {registry:?}: a trailing slash is not allowed"
    );
    let namespace = registry.rsplit('/').next().unwrap_or_default();
    ensure!(
        !namespace.is_empty() && !namespace.contains(':'),
        "Invalid registry {registry:?}: expected a namespace, not an image reference"
    );
    Ok(())
}

fn inspect_digest(reference: &str) -> Result<String> {
    let output = output_text(
        CommandSpec::new("docker")
            .args(["buildx", "imagetools", "inspect", reference])
            .args(["--format", "{{json .Manifest}}"]),
    )?;
    let manifest: RegistryManifest = serde_json::from_str(&output)
        .with_context(|| format!("Failed to parse the registry manifest for {reference}"))?;
    ensure!(
        manifest.media_type == OCI_INDEX_MEDIA_TYPE
            || manifest.media_type == DOCKER_MANIFEST_LIST_MEDIA_TYPE,
        "{reference} is {} and not a multi-architecture index",
        manifest.media_type
    );
    let platforms: BTreeSet<(&str, &str)> = manifest
        .manifests
        .iter()
        .filter_map(|entry| entry.platform.as_ref())
        .map(|platform| (platform.os.as_str(), platform.architecture.as_str()))
        .collect();
    for (os, architecture) in REQUIRED_PLATFORMS {
        ensure!(
            platforms.contains(&(*os, *architecture)),
            "{reference} does not publish the {os}/{architecture} platform"
        );
    }
    validate_digest(&manifest.digest)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn promote_command_targets_the_digest() {
        let digest = format!("sha256:{}", "0".repeat(64));
        let spec = promote_command(
            "ghcr.io/fluxerapp/fluxer-api",
            &digest,
            &["v1".to_string(), "latest".to_string()],
        );
        assert_eq!(spec.program, "docker");
        assert_eq!(
            spec.args,
            [
                "buildx",
                "imagetools",
                "create",
                "-t",
                "ghcr.io/fluxerapp/fluxer-api:v1",
                "-t",
                "ghcr.io/fluxerapp/fluxer-api:latest",
                &format!("ghcr.io/fluxerapp/fluxer-api@{digest}"),
            ]
        );
    }
}
