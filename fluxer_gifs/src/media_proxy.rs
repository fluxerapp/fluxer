// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_common::config::EnvMap;
use fluxer_common::media_keys::KeyRing;
use url::Url;

#[derive(Clone)]
pub struct MediaProxyUrlBuilder {
    endpoint: String,
    secret_key: String,
}

impl MediaProxyUrlBuilder {
    pub fn from_env(env: &EnvMap) -> anyhow::Result<Self> {
        let Some(endpoint) = env
            .value("FLUXER_MEDIA_PROXY_PUBLIC_ENDPOINT")
            .or_else(|| env.value("FLUXER_MEDIA_ENDPOINT"))
        else {
            anyhow::bail!(
                "gifs shard requires FLUXER_MEDIA_PROXY_PUBLIC_ENDPOINT or FLUXER_MEDIA_ENDPOINT"
            );
        };

        let signing = KeyRing::url_signing(env)?;
        let endpoint = env.normalize_public_endpoint(endpoint.trim_end_matches('/'))?;
        Ok(Self::new(&endpoint, signing.signing_secret()))
    }

    pub fn new(endpoint: &str, secret_key: &str) -> Self {
        Self {
            endpoint: endpoint.trim_end_matches('/').to_owned(),
            secret_key: secret_key.to_owned(),
        }
    }

    pub fn external_proxy_url(&self, input_url: &str) -> Option<String> {
        let parsed = Url::parse(input_url).ok()?;
        if fluxer_common::external_media_path::is_own_media_url(&self.endpoint, &parsed) {
            return Some(input_url.to_owned());
        }

        fluxer_common::external_media_path::build_external_media_proxy_url(
            &self.endpoint,
            parsed.as_str(),
            self.secret_key.as_bytes(),
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn external_proxy_url_builds_v2_signed_url() {
        let builder = MediaProxyUrlBuilder::from_env(&EnvMap::from_pairs([
            (
                "FLUXER_MEDIA_PROXY_PUBLIC_ENDPOINT",
                "https://media.example.test",
            ),
            ("FLUXER_MEDIA_PROXY_SECRET_KEY", "legacy"),
            (
                "FLUXER_MEDIA_PROXY_URL_SIGNING_KEYS",
                "k2:url-signing-key-0123456789abcdef0123,legacy:legacy-key-0123456789abcdef0123456",
            ),
        ]))
        .expect("builder");

        let url = builder
            .external_proxy_url("https://img.klipy.com/a.webp?x=1")
            .expect("proxy url");

        assert!(url.starts_with("https://media.example.test/external/"));
        assert!(url.contains("/https/"));
        let (signature, path) = url
            .trim_start_matches("https://media.example.test/external/")
            .split_once('/')
            .expect("signature segment");
        assert!(fluxer_common::external_media_path::verify_signature(
            path,
            signature,
            b"url-signing-key-0123456789abcdef0123"
        ));
        assert_eq!(
            builder.external_proxy_url("https://media.example.test/external/existing"),
            Some("https://media.example.test/external/existing".to_owned())
        );
    }
}
