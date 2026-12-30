// SPDX-License-Identifier: AGPL-3.0-or-later

pub(in crate::server) mod passthrough;
pub(in crate::server) mod response;

use crate::{
    coalescer::CoalescerError,
    config::PolicyMode,
    constants::{self, AssetExtension, AssetKind},
    image_quality::ImageQuality,
    image_transform::{AnimationMode, ResizeMode},
    media_process, mime, output_format,
    server::{
        asset_path::{ParsedAssetPath, asset_filename_hint},
        attachment_signature,
        format_policy::{
            OriginalImageRequest, default_transform_quality,
            effective_animated_image_output_format, extension_from_mime,
            is_browser_displayable_image, is_untransformed_fallback_image,
            same_format_loaded_image_request_can_use_original_with_sniff,
        },
        media_operations::spool_stored_media,
        params::{
            asset_manual_format_override, asset_wants_animated, bool_param,
            filename_from_storage_key, requests_transform,
        },
        response::{
            GeneratedMediaResponse, MediaResponse, content_disposition_header,
            error::{storage_error_response, text_with_source},
            generated_media_response, media_response,
        },
        state::AppState,
        transform::{
            CachedVideoTransformRequest, ServeBytesRequest,
            cache::{
                CachedTransformRequest, cached_transform, cached_transform_hit,
                coalescer_error_is_transient, coalescer_failure_response, forbid_storing,
            },
            cache_key::{TransformCacheKeyInput, transform_cache_key},
            cached_video_transform_response,
            execution::{coalesced_work_result, deadline_instant, run_transform},
            original_image_content_type,
            parameters::TransformRoute,
            serve_bytes_or_transform,
        },
    },
    source_cache::CachedSource,
    storage::{self, StorageError},
};
use axum::{
    http::{HeaderMap, Method, StatusCode, header},
    response::Response,
};
use bytes::Bytes;
pub(in crate::server) use passthrough::serve_stored_raw;
use passthrough::{PassthroughDisposition, serve_stored_passthrough_stream};
use std::{collections::HashMap, sync::Arc};

pub(in crate::server) async fn serve_asset_image(
    app: &Arc<AppState>,
    method: Method,
    asset: ParsedAssetPath,
    params: &HashMap<String, String>,
    headers: &HeaderMap,
) -> Response {
    let runtime = app.media.transforms();
    let range_header = headers.get(header::RANGE).and_then(|v| v.to_str().ok());
    let requested_download = bool_param(params, "download", false);
    let asset_filename = asset_filename_hint(&asset);
    let requested_size = match (asset.kind, params.get("size")) {
        (AssetKind::Branding, None) => None,
        (_, raw) => Some(constants::parse_image_size(raw.map(String::as_str))),
    };
    let requested_manual_format = asset_manual_format_override(params, asset.original_ext);
    let manual_format_override = asset.forced_output_format.or(requested_manual_format);
    let selected = output_format::select_url_variant(output_format::Input {
        kind: asset.kind,
        original: asset.original_ext,
        requested_size,
        manual_format_override,
    });
    let animated = asset_wants_animated(params, &asset.hash);
    let requested_quality = params
        .get("quality")
        .map(|raw| ImageQuality::parse_lenient(raw));
    let width = selected.size;
    let height = selected.size;
    let resize_mode = if matches!(asset.kind, AssetKind::Emoji | AssetKind::Sticker) {
        ResizeMode::Cover
    } else {
        ResizeMode::Fit
    };
    let CdnSourceObject {
        object,
        content_identity,
    } = match read_cdn_object_with_fallback(app, &asset.storage_key, asset.original_ext).await {
        Ok(source) => source,
        Err(err) => return storage_error_response(&asset.storage_key, err),
    };
    let sniffed = mime::sniff(&object.data);
    let sniffed_source_ext = extension_from_mime(sniffed.mime);
    let source_format = if sniffed_source_ext == Some(AssetExtension::Apng) {
        AssetExtension::Apng
    } else {
        extension_from_mime(&object.content_type)
            .or(sniffed_source_ext)
            .unwrap_or(asset.original_ext)
    };
    let serve_content_type = original_image_content_type(&object.content_type, Some(source_format));
    let out_ext =
        effective_animated_image_output_format(Some(source_format), selected.format, animated);
    let quality = requested_quality
        .unwrap_or_else(|| default_transform_quality(out_ext, animated, ImageQuality::High));
    if same_format_loaded_image_request_can_use_original_with_sniff(
        sniffed,
        OriginalImageRequest {
            source_ext: Some(source_format),
            explicit_out_ext: requested_manual_format,
            out_ext,
            width,
            height,
            has_quality: requested_quality.is_some(),
            effort: None,
            animated,
        },
    ) {
        return media_response(MediaResponse {
            method,
            data: object.data.into(),
            content_type: &serve_content_type,
            range_header,
            disposition: Some(content_disposition_header(
                &serve_content_type,
                requested_download,
                Some(&asset_filename),
            )),
        });
    }
    let cache_key = transform_cache_key(TransformCacheKeyInput {
        route: TransformRoute::Asset,
        asset_kind: Some(asset.kind),
        cache_identity: &content_identity,
        width,
        height,
        format: out_ext,
        quality: Some(quality),
        animated,
        effort: None,
        resize_mode: Some(resize_mode),
    });
    if let Some(hit) = cached_transform_hit(runtime, &cache_key) {
        return generated_media_response(GeneratedMediaResponse {
            method,
            data: hit.data,
            content_type: hit.format.mime(),
            disposition: Some(content_disposition_header(
                hit.format.mime(),
                requested_download,
                Some(&asset_filename),
            )),
        });
    }
    let options = media_process::ImageOptions {
        width,
        height,
        format: out_ext,
        quality,
        animation: AnimationMode::new(animated, app.media.animation()),
        effort_override: None,
        resize_mode,
        deadline_ms: runtime.transform_deadline_ms(),
    };
    let source_data = object.data.clone();
    let transformed = match cached_transform(CachedTransformRequest {
        runtime,
        cache_key,
        format: out_ext,
        deadline: deadline_instant(options.deadline_ms),
        work: move || async move {
            coalesced_work_result(run_transform(runtime, source_data, options).await)
                .map(|media| media_process::MediaBytes::from(media.bytes))
        },
    })
    .await
    {
        Ok(bytes) => bytes,
        Err(error) => {
            let detail = format!(
                "asset key={} src_ct={} out={} size={:?} animated={}",
                asset.storage_key,
                object.content_type,
                out_ext.extension(),
                selected.size,
                animated,
            );
            return asset_transform_failure_response(AssetTransformFailure {
                method,
                error,
                object,
                range_header,
                source_format,
                sniffed_content_type: sniffed.mime,
                detail,
            });
        }
    };
    generated_media_response(GeneratedMediaResponse {
        method,
        data: transformed,
        content_type: out_ext.mime(),
        disposition: Some(content_disposition_header(
            out_ext.mime(),
            requested_download,
            Some(&asset_filename),
        )),
    })
}

struct AssetTransformFailure<'a> {
    method: Method,
    error: CoalescerError,
    object: storage::Object,
    range_header: Option<&'a str>,
    source_format: AssetExtension,
    sniffed_content_type: &'static str,
    detail: String,
}

fn asset_transform_failure_response(failure: AssetTransformFailure<'_>) -> Response {
    let stored_ct = failure.object.content_type.as_str();
    let sniffed_ct = failure.sniffed_content_type;
    let src_ct = if !stored_ct.starts_with("image/")
        && (is_browser_displayable_image(sniffed_ct) || sniffed_ct == "image/avif")
    {
        sniffed_ct
    } else {
        stored_ct
    };
    if is_untransformed_fallback_image(src_ct, Some(failure.source_format)) {
        let mut response = media_response(MediaResponse {
            method: failure.method,
            data: failure.object.data.into(),
            content_type: src_ct,
            range_header: failure.range_header,
            disposition: None,
        });
        if coalescer_error_is_transient(failure.error) {
            forbid_storing(&mut response);
        }
        return response;
    }
    if let Some(response) =
        coalescer_failure_response(failure.error, "coalescer_timeout_asset_image")
    {
        return response;
    }
    text_with_source(
        StatusCode::INTERNAL_SERVER_ERROR,
        "Transcode Failed",
        "transcode_failed",
        failure.detail,
    )
}

struct CdnSourceObject {
    object: storage::Object,
    content_identity: String,
}

async fn read_cdn_object_with_fallback(
    app: &Arc<AppState>,
    key: &str,
    original_ext: AssetExtension,
) -> Result<CdnSourceObject, StorageError> {
    let source = match read_cdn_source(app, key).await {
        Err(StorageError::NotFound) => {
            read_cdn_source(app, &format!("{key}.{}", original_ext.name())).await?
        }
        other => other?,
    };
    Ok(CdnSourceObject {
        content_identity: hex::encode(source.content_digest),
        object: storage::Object {
            data: Bytes::from_owner(source.data),
            content_type: source.content_type,
        },
    })
}

async fn read_cdn_source(app: &Arc<AppState>, key: &str) -> Result<CachedSource, StorageError> {
    let bucket = &app.cfg.storage.bucket_cdn;
    app.media
        .stored_sources()
        .get_or_read(format!("{bucket}/{key}"), || async {
            let read = app
                .store
                .read_object_limited_with_digest(
                    bucket,
                    key,
                    constants::MAX_MEDIA_PROXY_BYTES,
                    app.media.stored_buffer_bytes(),
                )
                .await?;
            Ok(CachedSource {
                content_digest: read
                    .content_digest
                    .expect("a digested read always reports its content digest"),
                data: read.data,
                content_type: read.content_type,
            })
        })
        .await
}

pub(in crate::server) async fn serve_attachment(
    app: &Arc<AppState>,
    method: Method,
    key: &str,
    params: &HashMap<String, String>,
    headers: &HeaderMap,
) -> Response {
    let response = read_attachment(app, method, key, params, headers).await;
    if app.cfg.attachment_signature.mode == PolicyMode::Enforce
        && response.status() == StatusCode::NOT_FOUND
    {
        return attachment_signature::masked_not_found_response(key);
    }
    response
}

async fn read_attachment(
    app: &Arc<AppState>,
    method: Method,
    key: &str,
    params: &HashMap<String, String>,
    headers: &HeaderMap,
) -> Response {
    let filename = filename_from_storage_key(key);
    if !requests_transform(params) {
        return serve_stored_passthrough_stream(
            app,
            method,
            &app.cfg.storage.bucket_cdn,
            key,
            headers,
            PassthroughDisposition::Attachment {
                requested_download: bool_param(params, "download", false),
                filename,
            },
        )
        .await;
    }
    let source = match read_cdn_source(app, key).await {
        Ok(source) => source,
        Err(StorageError::StreamTooLong) => {
            return serve_spooled_attachment_video(app, method, key, params, headers).await;
        }
        Err(err) => return storage_error_response(key, err),
    };
    serve_bytes_or_transform(
        app.media.transforms(),
        ServeBytesRequest {
            method,
            data: Bytes::from_owner(source.data),
            content_type: source.content_type,
            cache_identity: key,
            filename,
            route: TransformRoute::Attachment,
            params,
            headers,
        },
    )
    .await
}

static SPOOLED_ATTACHMENT_READS: tokio::sync::Mutex<()> = tokio::sync::Mutex::const_new(());

async fn serve_spooled_attachment_video(
    app: &Arc<AppState>,
    method: Method,
    key: &str,
    params: &HashMap<String, String>,
    headers: &HeaderMap,
) -> Response {
    let filename = filename_from_storage_key(key);
    let cached = || {
        cached_video_transform_response(
            app.media.transforms(),
            CachedVideoTransformRequest {
                method: method.clone(),
                cache_identity: key,
                filename,
                route: TransformRoute::Attachment,
                params,
            },
        )
    };
    if let Some(response) = cached() {
        return response;
    }
    let _serial = SPOOLED_ATTACHMENT_READS.lock().await;
    if let Some(response) = cached() {
        return response;
    }
    let object = match spool_stored_media(
        app,
        &app.cfg.storage.bucket_cdn,
        key,
        &[mime::Category::Video],
    )
    .await
    {
        Ok(object) => object,
        Err(err) => return storage_error_response(key, err),
    };
    serve_bytes_or_transform(
        app.media.transforms(),
        ServeBytesRequest {
            method,
            data: object.data,
            content_type: object.content_type,
            cache_identity: key,
            filename,
            route: TransformRoute::Attachment,
            params,
            headers,
        },
    )
    .await
}

pub(in crate::server) async fn serve_stored_with_override(
    app: &Arc<AppState>,
    method: Method,
    bucket: &str,
    key: &str,
    content_type: &str,
    headers: &HeaderMap,
) -> Response {
    let object = match app.store.read_object(bucket, key).await {
        Ok(object) => object,
        Err(err) => return storage_error_response(key, err),
    };
    media_response(MediaResponse {
        method,
        data: object.data.into(),
        content_type,
        range_header: headers.get(header::RANGE).and_then(|v| v.to_str().ok()),
        disposition: None,
    })
}
