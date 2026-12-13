// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::common::{collect_files, env_string};
use anyhow::{Context, Result, ensure};
use flate2::Compression;
use flate2::write::GzEncoder;
use std::collections::BTreeMap;
use std::fs;
use std::path::{Path, PathBuf};

const MAPPING_FILENAME: &str = "sourcemaps.tar.gz";

pub(crate) struct SourceMapUploadTarget {
    upload_url: String,
    api_key: String,
}

impl SourceMapUploadTarget {
    pub(crate) fn from_env() -> Option<Self> {
        Some(Self {
            upload_url: env_string("SOURCE_MAP_UPLOAD_URL")?,
            api_key: env_string("SOURCE_MAP_UPLOAD_KEY")?,
        })
    }
}

fn is_mapped_script(name: &str) -> bool {
    name.ends_with(".js")
        || name.ends_with(".js.map")
        || name.ends_with(".mjs")
        || name.ends_with(".mjs.map")
}

fn sourcemap_files(assets_dir: &Path) -> Result<Vec<(String, PathBuf)>> {
    let mut by_name = BTreeMap::new();
    for path in collect_files(assets_dir)? {
        let Some(name) = path.file_name().and_then(|name| name.to_str()) else {
            continue;
        };
        if !is_mapped_script(name) || name.starts_with('.') {
            continue;
        }
        if let Some(previous) = by_name.insert(name.to_owned(), path.clone()) {
            ensure!(
                fs::read(&previous)? == fs::read(&path)?,
                "Two different scripts share the file name {name}: {} and {}",
                previous.display(),
                path.display()
            );
        }
    }
    Ok(by_name.into_iter().collect())
}

fn sourcemap_archive(files: &[(String, PathBuf)]) -> Result<Vec<u8>> {
    let mut archive = tar::Builder::new(GzEncoder::new(Vec::new(), Compression::default()));
    for (name, path) in files {
        let bytes = fs::read(path).with_context(|| format!("Failed to read {}", path.display()))?;
        let mut header = tar::Header::new_gnu();
        header.set_entry_type(tar::EntryType::Regular);
        header.set_size(bytes.len() as u64);
        header.set_mode(0o644);
        header.set_mtime(0);
        archive
            .append_data(&mut header, name, bytes.as_slice())
            .with_context(|| format!("Failed to add {name} to the source map archive"))?;
    }
    Ok(archive.into_inner()?.finish()?)
}

#[cfg(not(feature = "http"))]
pub(crate) async fn upload_sourcemaps(assets_dir: &Path, build_version: &str) -> Result<()> {
    _ = (assets_dir, build_version);
    anyhow::bail!("Uploading source maps needs the http feature")
}

#[cfg(feature = "http")]
pub(crate) async fn upload_sourcemaps(assets_dir: &Path, build_version: &str) -> Result<()> {
    use serde_json::{Value, json};

    let Some(target) = SourceMapUploadTarget::from_env() else {
        println!(
            "SOURCE_MAP_UPLOAD_URL or SOURCE_MAP_UPLOAD_KEY is not set, skipping the source map upload"
        );
        return Ok(());
    };
    let files = sourcemap_files(assets_dir)?;
    ensure!(
        files.iter().any(|(name, _)| name.ends_with(".map")),
        "No source maps found in {}",
        assets_dir.display()
    );
    let archive = sourcemap_archive(&files)?;
    let client = reqwest::Client::new();
    let builds_url = format!("{}/builds", target.upload_url.trim_end_matches('/'));
    let response: Value = client
        .put(&builds_url)
        .bearer_auth(&target.api_key)
        .json(&json!({
            "version_name": build_version,
            "version_code": build_version,
            "build_type": "web",
            "build_size": archive.len(),
            "mappings": [{"type": "jsbundle", "filename": MAPPING_FILENAME}],
        }))
        .send()
        .await
        .context("Failed to register the build with the source map service")?
        .error_for_status()
        .context("The source map service refused the build")?
        .json()
        .await
        .context("The source map service sent an unreadable build response")?;
    let mapping = response
        .get("mappings")
        .and_then(Value::as_array)
        .and_then(|mappings| mappings.first())
        .context("The source map service sent no mapping upload")?;
    let upload_url = mapping
        .get("upload_url")
        .and_then(Value::as_str)
        .context("The source map service sent no mapping upload URL")?;
    let mut upload = client.put(upload_url).body(archive);
    if let Some(headers) = mapping.get("headers").and_then(Value::as_object) {
        for (name, value) in headers {
            if let Some(value) = value.as_str() {
                upload = upload.header(name, value);
            }
        }
    }
    upload
        .send()
        .await
        .context("Failed to upload the source maps")?
        .error_for_status()
        .context("The source map service refused the source maps")?;
    println!(
        "uploaded {} scripts and source maps for {build_version}",
        files.len()
    );
    Ok(())
}
