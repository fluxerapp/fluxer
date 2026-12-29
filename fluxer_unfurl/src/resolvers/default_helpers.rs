// SPDX-License-Identifier: AGPL-3.0-or-later

use super::ResolveContext;
use crate::allowed_hosts::ANY_HOST;
use crate::http_fetch;
use crate::oembed;
use crate::types::EmbedMedia;
use regex::Regex;
use std::borrow::Cow;
use std::sync::LazyLock;
use std::time::Duration;
use url::Url;

const MEDIAWIKI_QUERY: &str =
    "action=query&prop=extracts&exintro=&explaintext=&format=json&titles=";
const MEDIAWIKI_MAX_BYTES: usize = 256 * 1024;
const MEDIAWIKI_TIMEOUT: Duration = Duration::from_secs(5);

pub const MAX_GALLERY_IMAGES: usize = 20;

pub struct ImageCandidate {
    pub url: String,
    pub width: Option<u32>,
    pub height: Option<u32>,
}

pub fn build_image_candidates(
    base_url: &Url,
    og: &crate::html_parser::OgMetadata,
    oembed: Option<&oembed::OEmbedResponse>,
) -> Vec<ImageCandidate> {
    let mut candidates = Vec::new();
    let mut seen = std::collections::HashSet::new();
    for url in &og.images {
        if candidates.len() == MAX_GALLERY_IMAGES {
            break;
        }
        if let Some(resolved) = resolve_media_url(base_url, url)
            && let Some(n) = normalize_url(&resolved)
            && seen.insert(n)
        {
            candidates.push(ImageCandidate {
                url: resolved,
                width: None,
                height: None,
            });
        }
    }
    if let Some(o) = oembed {
        let is_photo = o
            .oembed_type
            .as_deref()
            .map(|t| t.eq_ignore_ascii_case("photo"))
            .unwrap_or(false);
        if is_photo {
            add_candidate(
                &mut candidates,
                &mut seen,
                base_url,
                o.url.as_deref(),
                o.width.as_ref().and_then(oembed::parse_dimension),
                o.height.as_ref().and_then(oembed::parse_dimension),
            );
        }
        add_candidate(
            &mut candidates,
            &mut seen,
            base_url,
            o.thumbnail_url.as_deref(),
            o.thumbnail_width.as_ref().and_then(oembed::parse_dimension),
            o.thumbnail_height
                .as_ref()
                .and_then(oembed::parse_dimension),
        );
    }
    candidates
}

fn add_candidate(
    cs: &mut Vec<ImageCandidate>,
    seen: &mut std::collections::HashSet<String>,
    base_url: &Url,
    url: Option<&str>,
    w: Option<u32>,
    h: Option<u32>,
) {
    if cs.len() < MAX_GALLERY_IMAGES
        && let Some(u) = url
        && let Some(resolved) = resolve_media_url(base_url, u)
        && let Some(n) = normalize_url(&resolved)
        && seen.insert(n)
    {
        cs.push(ImageCandidate {
            url: resolved,
            width: w,
            height: h,
        });
    }
}

const SIZE_AND_CACHE_PARAMS: [&str; 11] = [
    "width", "height", "w", "h", "v", "crop", "format", "fm", "fit", "quality", "dpr",
];

static SIZE_SUFFIX: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(r"_(?:\d+x\d*|x\d+)(?:_crop_[a-z]+)?(?:@\dx)?(\.[a-z0-9]+)$")
        .expect("valid size suffix pattern")
});

static MEDIAWIKI_THUMB_NAME: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"^\d+px-(.+)$").expect("valid mediawiki thumb pattern"));

pub fn merge_same_pictures(media: Vec<EmbedMedia>) -> Vec<EmbedMedia> {
    let mut merged: Vec<EmbedMedia> = Vec::new();
    for item in media {
        match merged.iter_mut().find(|kept| same_picture(kept, &item)) {
            Some(kept) if picture_rank(&item) > picture_rank(kept) => *kept = item,
            Some(_) => {}
            None => merged.push(item),
        }
    }
    merged
}

fn same_picture(a: &EmbedMedia, b: &EmbedMedia) -> bool {
    let hash = |m: &EmbedMedia| m.content_hash.clone().filter(|h| !h.is_empty());
    if let (Some(x), Some(y)) = (hash(a), hash(b))
        && x == y
    {
        return true;
    }
    let parse = |m: &EmbedMedia| m.url.as_deref().and_then(|u| Url::parse(u).ok());
    let (Some(x), Some(y)) = (parse(a), parse(b)) else {
        return false;
    };
    if let (Some(x_id), Some(y_id)) = (youtube_video_id(&x), youtube_video_id(&y))
        && x_id == y_id
    {
        return true;
    }
    if picture_query(&x) != picture_query(&y) {
        return false;
    }
    let (x_path, y_path) = (picture_path(&x), picture_path(&y));
    let same_host =
        x.host_str() == y.host_str() && x.port_or_known_default() == y.port_or_known_default();
    if same_host && picture_dir(&x_path) != picture_dir(&y_path) {
        return false;
    }
    match (picture_file_name(&x_path), picture_file_name(&y_path)) {
        (Some(x), Some(y)) => x == y,
        _ => same_host && x_path == y_path,
    }
}

fn youtube_video_id(url: &Url) -> Option<&str> {
    if url.host_str() != Some("i.ytimg.com") {
        return None;
    }
    let mut segments = url.path_segments()?;
    if segments.next() != Some("vi") {
        return None;
    }
    segments.next().filter(|id| !id.is_empty())
}

fn picture_query(url: &Url) -> Vec<(String, String)> {
    let mut pairs: Vec<(String, String)> = url
        .query_pairs()
        .filter(|(key, _)| {
            let key = key.to_ascii_lowercase();
            !key.starts_with("utm_") && !SIZE_AND_CACHE_PARAMS.contains(&key.as_str())
        })
        .map(|(key, value)| (key.into_owned(), value.into_owned()))
        .collect();
    pairs.sort();
    pairs
}

fn picture_path(url: &Url) -> String {
    let path = url.path().trim_end_matches('/');
    let segments: Vec<&str> = path.split('/').collect();
    let Some(thumb) = segments.iter().position(|segment| *segment == "thumb") else {
        return path.to_owned();
    };
    let [.., original, thumb_name] = segments.as_slice() else {
        return path.to_owned();
    };
    let is_mediawiki_thumb = thumb + 3 <= segments.len()
        && MEDIAWIKI_THUMB_NAME
            .captures(thumb_name)
            .and_then(|captures| captures.get(1))
            .is_some_and(|name| {
                name.as_str()
                    .strip_prefix(*original)
                    .is_some_and(|rest| rest.is_empty() || rest.starts_with('.'))
            });
    if !is_mediawiki_thumb {
        return path.to_owned();
    }
    segments[..thumb]
        .iter()
        .chain(&segments[thumb + 1..segments.len() - 1])
        .copied()
        .collect::<Vec<_>>()
        .join("/")
}

fn picture_dir(path: &str) -> &str {
    path.rsplit_once('/').map_or("", |(dir, _)| dir)
}

fn picture_file_name(path: &str) -> Option<String> {
    let name = path.rsplit('/').next().filter(|name| name.contains('.'))?;
    Some(
        SIZE_SUFFIX
            .replace(&name.to_ascii_lowercase(), "$1")
            .into_owned(),
    )
}

fn picture_rank(media: &EmbedMedia) -> (u64, bool) {
    let area = u64::from(media.width.unwrap_or(0)) * u64::from(media.height.unwrap_or(0));
    let https = media
        .url
        .as_deref()
        .is_some_and(|url| url.starts_with("https://"));
    (area, https)
}

pub fn resolve_media_url(base_url: &Url, value: &str) -> Option<String> {
    let value = value.trim();
    if value.is_empty()
        || value
            .chars()
            .any(|c| c.is_ascii_whitespace() || c.is_control())
    {
        return None;
    }
    let url = base_url.join(value).ok()?;
    matches!(url.scheme(), "http" | "https").then(|| url.to_string())
}

pub fn normalize_url(url: &str) -> Option<String> {
    Url::parse(url)
        .ok()
        .map(|u| u.as_str().trim_end_matches('/').to_owned())
}

pub async fn fetch_oembed_data(
    ctx: &ResolveContext<'_>,
    page: &crate::html_parser::PageMetadata,
) -> Option<oembed::OEmbedResponse> {
    for ep in &page.oembed_endpoints {
        let endpoint = ctx
            .url
            .join(&ep.url)
            .map(|url| url.to_string())
            .unwrap_or_else(|_| ep.url.clone());
        if let Ok(data) =
            oembed::fetch_oembed(&ctx.http_client, &endpoint, ctx.allowed_hosts, ep.format).await
        {
            return Some(data);
        }
    }
    let hostname = ctx.url.host_str()?;
    let known = oembed::known_oembed_endpoint(hostname, ctx.url.as_str())?;
    oembed::fetch_oembed(&ctx.http_client, &known.url, &ANY_HOST, known.format)
        .await
        .ok()
}

#[derive(Debug, Default, PartialEq, Eq)]
pub struct MediaWikiArticle {
    pub title: Option<String>,
    pub description: Option<String>,
}

pub async fn fetch_mediawiki_article(
    ctx: &ResolveContext<'_>,
    page: &crate::html_parser::PageMetadata,
) -> Option<MediaWikiArticle> {
    let query_url = mediawiki_query_url(&ctx.url, page.rsd_url.as_deref()?)?;
    let result = http_fetch::fetch_url(
        &ctx.http_client,
        &query_url,
        ctx.allowed_hosts,
        MEDIAWIKI_MAX_BYTES,
        MEDIAWIKI_TIMEOUT,
    )
    .await
    .ok()?;
    if result.status != 200 {
        return None;
    }
    let json = serde_json::from_slice::<serde_json::Value>(&result.bytes).ok()?;
    let pages = json.get("query").and_then(|query| query.get("pages"))?;
    if !pages.is_object() && !pages.is_array() {
        return None;
    }
    Some(mediawiki_article(pages))
}

fn mediawiki_article(pages: &serde_json::Value) -> MediaWikiArticle {
    let page = match pages {
        serde_json::Value::Object(pages) => pages.values().next(),
        serde_json::Value::Array(pages) => pages.first(),
        _ => None,
    };
    MediaWikiArticle {
        title: page.and_then(|page| mediawiki_text(page, "title")),
        description: page.and_then(|page| mediawiki_text(page, "extract")),
    }
}

fn mediawiki_text(page: &serde_json::Value, key: &str) -> Option<String> {
    let value = page.get(key)?.as_str()?.trim();
    (!value.is_empty()).then(|| value.to_owned())
}

fn mediawiki_query_url(page_url: &Url, rsd: &str) -> Option<String> {
    let endpoint = page_url.join(rsd).ok()?;
    if !matches!(endpoint.scheme(), "http" | "https") {
        return None;
    }
    let title = page_url
        .path_segments()?
        .rfind(|segment| !segment.is_empty())?;
    let decoded = urlencoding::decode(title).unwrap_or(Cow::Borrowed(title));
    let title = urlencoding::encode(&decoded);
    let separator = if endpoint.query().is_some() { '&' } else { '?' };
    Some(format!("{endpoint}{separator}{MEDIAWIKI_QUERY}{title}"))
}

pub fn parse_hex_color(s: &str) -> Option<u32> {
    let hex = s.trim().strip_prefix('#')?;
    let ok = (hex.len() == 6 || hex.len() == 3) && hex.chars().all(|c| c.is_ascii_hexdigit());
    if !ok {
        return None;
    }
    match hex.len() {
        6 => u32::from_str_radix(hex, 16).ok(),
        3 => {
            let e: String = hex.chars().flat_map(|c| [c, c]).collect();
            u32::from_str_radix(&e, 16).ok()
        }
        _ => None,
    }
}

use crate::text_limits;

pub fn parse_text(value: &str, max_len: usize) -> String {
    text_limits::truncate(decode_html_text(value).trim(), max_len)
}

pub fn decode_html_text(input: &str) -> String {
    crate::html_parser::parse_fragment(input)
        .root_element()
        .text()
        .collect()
}

pub fn resolve_http_url(base_url: &Url, media_url: &str) -> Option<String> {
    let url = base_url.join(media_url).ok()?;
    if matches!(url.scheme(), "http" | "https") {
        Some(url.to_string())
    } else {
        None
    }
}

pub fn normalize_timestamp(value: &str) -> String {
    chrono::DateTime::parse_from_rfc3339(value)
        .map(|dt| {
            dt.with_timezone(&chrono::Utc)
                .to_rfc3339_opts(chrono::SecondsFormat::Millis, true)
        })
        .unwrap_or_else(|_| value.to_owned())
}

pub fn format_timestamp(unix_seconds: i64) -> Option<String> {
    chrono::DateTime::from_timestamp(unix_seconds, 0)
        .map(|dt| dt.to_rfc3339_opts(chrono::SecondsFormat::Secs, true))
}

pub fn sanitize_absolute_url(value: &str) -> Option<String> {
    Url::parse(value.trim())
        .ok()
        .filter(|url| matches!(url.scheme(), "http" | "https"))
        .map(|url| url.to_string())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn url(value: &str) -> Url {
        Url::parse(value).unwrap()
    }

    #[test]
    fn resolve_media_url_rejects_non_http_and_invalid_references() {
        let base = url("https://example.com/page");

        assert!(resolve_media_url(&base, "javascript:alert(1)").is_none());
        assert!(resolve_media_url(&base, "data:image/png;base64,abcd").is_none());
        assert!(resolve_media_url(&base, "bad url.png").is_none());
    }

    fn image(url: &str, width: u32, height: u32) -> EmbedMedia {
        EmbedMedia {
            url: Some(url.to_owned()),
            width: Some(width),
            height: Some(height),
            ..Default::default()
        }
    }

    #[test]
    fn merges_youtube_thumbnails_of_the_same_video() {
        let merged = merge_same_pictures(vec![
            image("https://i.ytimg.com/vi/abc123/hqdefault.jpg", 480, 360),
            image("https://i.ytimg.com/vi/abc123/maxresdefault.jpg", 1280, 720),
        ]);
        assert_eq!(merged.len(), 1);
        assert_eq!(merged[0].width, Some(1280));
    }

    #[test]
    fn merges_youtube_thumbnails_with_and_without_params() {
        let merged = merge_same_pictures(vec![
            image(
                "https://i.ytimg.com/vi/abc123/hqdefault.jpg?sqp=aaa&rs=bbb",
                480,
                360,
            ),
            image("https://i.ytimg.com/vi/abc123/hqdefault.jpg", 480, 360),
        ]);
        assert_eq!(merged.len(), 1);
    }

    #[test]
    fn keeps_youtube_thumbnails_of_different_videos() {
        let merged = merge_same_pictures(vec![
            image("https://i.ytimg.com/vi/abc123/hqdefault.jpg", 480, 360),
            image("https://i.ytimg.com/vi/xyz789/hqdefault.jpg", 480, 360),
        ]);
        assert_eq!(merged.len(), 2);
    }
}
