// SPDX-License-Identifier: AGPL-3.0-or-later

use super::response::{
    StreamingMediaResponse, passthrough_head_response, streaming_media_response,
};
use crate::{
    config::DeploymentMode,
    constants::{self, AssetExtension},
    http_headers,
    image_quality::ImageQuality,
    image_transform::AnimationMode,
    media_process, mime,
    output_format::OutputFormat,
    range,
    server::{
        download_stream::DownloadStreamPolicy,
        format_policy::{
            content_type_is_trustworthy, image_extension_from_filename, is_svg_content_type,
        },
        response::{
            GeneratedMediaResponse, content_disposition_header, error::storage_error_response,
            error::text_with_source, generated_media_response,
        },
        state::AppState,
        transform::{
            cache::{
                CachedTransformRequest, cached_transform, cached_transform_failed,
                cached_transform_hit, coalescer_failure_response, record_cached_transform_failure,
            },
            cache_key::{TransformCacheKeyInput, transform_cache_key},
            execution::{coalesced_work_result, deadline_instant, run_transform},
            parameters::TransformRoute,
        },
    },
    storage::StorageError,
};
use axum::{
    body::Body,
    http::{HeaderMap, HeaderValue, Method, StatusCode, header},
    response::Response,
};
use std::sync::Arc;

pub(in crate::server) enum PassthroughDisposition<'a> {
    None,
    Attachment {
        requested_download: bool,
        filename: &'a str,
    },
}

impl PassthroughDisposition<'_> {
    fn serves_original_svg(&self, headers: &HeaderMap) -> bool {
        match self {
            Self::None => false,
            Self::Attachment {
                requested_download, ..
            } => *requested_download || is_document_navigation(headers),
        }
    }

    fn picks_svg_by_fetch_dest(&self, app: &AppState) -> bool {
        app.cfg.mode == DeploymentMode::Mp && matches!(self, Self::Attachment { .. })
    }
}

fn is_document_navigation(headers: &HeaderMap) -> bool {
    headers
        .get("sec-fetch-dest")
        .is_some_and(|value| value.as_bytes().eq_ignore_ascii_case(b"document"))
}

fn vary_on_fetch_dest(mut response: Response) -> Response {
    response.headers_mut().insert(
        header::VARY,
        HeaderValue::from_static(http_headers::VARY_ON_FETCH_DEST),
    );
    response
}

pub(in crate::server) async fn serve_stored_raw(
    app: &Arc<AppState>,
    method: Method,
    bucket: &str,
    key: &str,
    headers: &HeaderMap,
) -> Response {
    serve_stored_passthrough_stream(
        app,
        method,
        bucket,
        key,
        headers,
        PassthroughDisposition::None,
    )
    .await
}

pub(in crate::server) async fn serve_stored_passthrough_stream(
    app: &Arc<AppState>,
    method: Method,
    bucket: &str,
    key: &str,
    headers: &HeaderMap,
    disposition: PassthroughDisposition<'_>,
) -> Response {
    if method == Method::HEAD {
        return serve_stored_passthrough_head(app, bucket, key, headers, &disposition).await;
    }
    let rasterizes_svg =
        app.cfg.mode == DeploymentMode::Mp && !disposition.serves_original_svg(headers);
    if rasterizes_svg && image_extension_from_filename(key) == Some(AssetExtension::Svg) {
        if let Err(err) = app.store.head_object(bucket, key).await {
            return storage_error_response(key, err);
        }
        return serve_stored_passthrough_svg(app, method, bucket, key, &disposition).await;
    }
    let range_header = headers.get(header::RANGE).and_then(|v| v.to_str().ok());
    let forwarded_range = match range::classify_request_range(range_header) {
        range::RequestRange::Absent => None,
        range::RequestRange::Forwardable(value) => Some(value),
        range::RequestRange::Unsatisfiable => {
            return passthrough_unsatisfiable_response(app, bucket, key, None).await;
        }
    };
    let object = match app.store.stream_object(bucket, key, forwarded_range).await {
        Ok(object) => object,
        Err(err) => return storage_error_response(key, err),
    };
    if object.status == StatusCode::RANGE_NOT_SATISFIABLE {
        return passthrough_unsatisfiable_response(app, bucket, key, object.total_length).await;
    }
    let content_type = passthrough_content_type(&object.content_type, key);
    if rasterizes_svg && is_svg_content_type(&content_type) {
        return serve_stored_passthrough_svg(app, method, bucket, key, &disposition).await;
    }
    let total_len = match passthrough_total_len(app, bucket, key, object.total_length).await {
        Ok(value) => value,
        Err(err) => return storage_error_response(key, err),
    };
    let response = streaming_media_response(StreamingMediaResponse {
        method,
        object,
        total_len,
        content_type: &content_type,
        disposition: passthrough_disposition_header(&disposition, &content_type),
        stream_policy: DownloadStreamPolicy::for_passthrough(app.cfg.socket_io_timeout_ms),
    });
    if disposition.picks_svg_by_fetch_dest(app) && is_svg_content_type(&content_type) {
        return vary_on_fetch_dest(response);
    }
    response
}

async fn serve_stored_passthrough_head(
    app: &Arc<AppState>,
    bucket: &str,
    key: &str,
    headers: &HeaderMap,
    disposition: &PassthroughDisposition<'_>,
) -> Response {
    let head = match app.store.head_object(bucket, key).await {
        Ok(head) => head,
        Err(err) => return storage_error_response(key, err),
    };
    let content_type = passthrough_content_type(&head.content_type, key);
    let is_svg = is_svg_content_type(&content_type)
        || image_extension_from_filename(key) == Some(AssetExtension::Svg);
    if is_svg && app.cfg.mode == DeploymentMode::Mp && !disposition.serves_original_svg(headers) {
        return serve_stored_passthrough_svg(app, Method::HEAD, bucket, key, disposition).await;
    }
    let total_len = match usize::try_from(head.content_length) {
        Ok(value) => value,
        Err(_) => return storage_error_response(key, StorageError::StreamTooLong),
    };
    let range_header = headers.get(header::RANGE).and_then(|v| v.to_str().ok());
    let byte_range = match range::parse_range(range_header, total_len) {
        range::RangeSelection::Full => None,
        range::RangeSelection::Partial(byte_range) => Some(byte_range),
        range::RangeSelection::Unsatisfiable => return unsatisfiable_response(total_len),
    };
    let response = passthrough_head_response(
        &content_type,
        total_len,
        byte_range,
        passthrough_disposition_header(disposition, &content_type),
    );
    if is_svg && disposition.picks_svg_by_fetch_dest(app) {
        return vary_on_fetch_dest(response);
    }
    response
}

async fn serve_stored_passthrough_svg(
    app: &Arc<AppState>,
    method: Method,
    bucket: &str,
    key: &str,
    disposition: &PassthroughDisposition<'_>,
) -> Response {
    let response = rasterize_stored_svg(app, method, bucket, key, disposition).await;
    if disposition.picks_svg_by_fetch_dest(app) {
        return vary_on_fetch_dest(response);
    }
    response
}

async fn rasterize_stored_svg(
    app: &Arc<AppState>,
    method: Method,
    bucket: &str,
    key: &str,
    disposition: &PassthroughDisposition<'_>,
) -> Response {
    let runtime = app.media.transforms();
    let cache_identity = format!("{bucket}/{key}");
    let format = OutputFormat::WebP;
    let quality = ImageQuality::Lossless;
    let options = media_process::ImageOptions {
        width: Some(constants::SVG_RASTER_MAX_DIMENSION),
        height: Some(constants::SVG_RASTER_MAX_DIMENSION),
        format,
        quality,
        animation: AnimationMode::Static,
        deadline_ms: runtime.transform_deadline_ms(),
        ..Default::default()
    };
    let cache_key = transform_cache_key(TransformCacheKeyInput {
        route: TransformRoute::Stored,
        asset_kind: None,
        cache_identity: &cache_identity,
        width: options.width,
        height: options.height,
        format,
        quality: Some(quality),
        animated: false,
        effort: None,
        resize_mode: Some(options.resize_mode),
    });
    if let Some(hit) = cached_transform_hit(runtime, &cache_key) {
        return generated_media_response(GeneratedMediaResponse {
            method,
            data: hit.data,
            content_type: hit.format.mime(),
            disposition: passthrough_disposition_header(disposition, hit.format.mime()),
        });
    }
    if cached_transform_failed(runtime, &cache_key) {
        return svg_rasterize_failed_response(&cache_identity);
    }
    let data = match app
        .store
        .read_object_within(bucket, key, app.media.stored_buffer_bytes())
        .await
    {
        Ok(object) => object.data,
        Err(err) => return storage_error_response(key, err),
    };
    let failure_key = cache_key.clone();
    let transformed = match cached_transform(CachedTransformRequest {
        runtime,
        cache_key,
        format,
        deadline: deadline_instant(options.deadline_ms),
        work: move || async move {
            coalesced_work_result(run_transform(runtime, data, options).await)
                .map(|media| media_process::MediaBytes::from(media.bytes))
        },
    })
    .await
    {
        Ok(bytes) => bytes,
        Err(error) => {
            if let Some(response) =
                coalescer_failure_response(error, "coalescer_timeout_svg_rasterize")
            {
                return response;
            }
            record_cached_transform_failure(runtime, failure_key);
            return svg_rasterize_failed_response(&cache_identity);
        }
    };
    generated_media_response(GeneratedMediaResponse {
        method,
        data: transformed,
        content_type: format.mime(),
        disposition: passthrough_disposition_header(disposition, format.mime()),
    })
}

fn svg_rasterize_failed_response(cache_identity: &str) -> Response {
    text_with_source(
        StatusCode::BAD_REQUEST,
        "Bad Request",
        "svg_rasterize_failed",
        cache_identity,
    )
}

async fn passthrough_total_len(
    app: &Arc<AppState>,
    bucket: &str,
    key: &str,
    known: Option<u64>,
) -> Result<usize, StorageError> {
    let total = match known {
        Some(value) => value,
        None => app.store.head_object(bucket, key).await?.content_length,
    };
    usize::try_from(total).map_err(|_| StorageError::StreamTooLong)
}

async fn passthrough_unsatisfiable_response(
    app: &Arc<AppState>,
    bucket: &str,
    key: &str,
    known: Option<u64>,
) -> Response {
    match passthrough_total_len(app, bucket, key, known).await {
        Ok(total_len) => unsatisfiable_response(total_len),
        Err(err) => storage_error_response(key, err),
    }
}

fn unsatisfiable_response(total_len: usize) -> Response {
    let mut response = Response::new(Body::empty());
    *response.status_mut() = StatusCode::RANGE_NOT_SATISFIABLE;
    http_headers::add_unsatisfiable_headers(response.headers_mut(), total_len);
    response
}

fn passthrough_content_type(source_content_type: &str, key: &str) -> String {
    let extension_mime = mime::extension_mime(key);
    if extension_mime == Some("audio/mp4")
        && mime::normalize(Some(source_content_type)) == Some("video/mp4")
    {
        return "audio/mp4".to_owned();
    }
    if content_type_is_trustworthy(source_content_type) {
        source_content_type.to_owned()
    } else {
        extension_mime
            .or_else(|| {
                mime::normalize(Some(source_content_type)).filter(|value| {
                    !value.is_empty() && !value.eq_ignore_ascii_case("application/octet-stream")
                })
            })
            .unwrap_or("application/octet-stream")
            .to_owned()
    }
}

fn passthrough_disposition_header(
    disposition: &PassthroughDisposition<'_>,
    content_type: &str,
) -> Option<HeaderValue> {
    match disposition {
        PassthroughDisposition::None => None,
        PassthroughDisposition::Attachment {
            requested_download,
            filename,
        } => Some(content_disposition_header(
            content_type,
            *requested_download,
            Some(filename),
        )),
    }
}
