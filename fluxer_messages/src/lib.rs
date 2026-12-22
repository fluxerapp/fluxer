// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod mention_extractor;
pub mod reaction_count_store;
pub mod reaction_counts;
pub mod recount_fleet;
pub mod router_impl;
pub mod shard_impl;
pub mod types;
pub mod udt;

use fluxer_common::config::EnvMap;
use fluxer_svc::config::{DatabaseBackend, Mode, ServiceConfig};
use fluxer_svc::transport::NatsTransport;
use router_impl::MessagesRouter;
use shard_impl::{MediaSigning, MessagesShard};
use tokio_util::sync::CancellationToken;

pub struct Config {
    service: ServiceConfig,
    reaction_counts: reaction_counts::ReactionCountConfig,
    media_signing: Option<MediaSigning>,
}

impl Config {
    pub fn from_env(env: &EnvMap) -> anyhow::Result<Self> {
        let service = ServiceConfig::from_env_map(env)?;
        let default_mode = match service.database_backend {
            DatabaseBackend::Postgres => "serve",
            DatabaseBackend::Cassandra => "off",
        };
        let mut reaction_counts =
            reaction_counts::ReactionCountConfig::from_env(env, default_mode)?;
        reaction_counts.fleet_pods = service.shard_count;
        let media_signing = match service.mode {
            Mode::Router => None,
            Mode::Shard | Mode::Combined => Some(MediaSigning::from_env(env)?),
        };
        Ok(Self {
            reaction_counts,
            service,
            media_signing,
        })
    }
}

pub async fn run(config: Config, shutdown: CancellationToken) -> anyhow::Result<()> {
    let settings = config;
    let config = &settings.service;
    let transport =
        NatsTransport::connect(&config.nats_url, config.nats_auth_token.as_deref()).await?;

    tracing::info!(
        service = config.service_name,
        mode = ?config.mode,
        shard_id = config.shard_id,
        shard_count = config.shard_count,
        listen_addr = %config.listen_addr,
        "starting messages service"
    );

    match config.mode {
        Mode::Router => {
            let router = MessagesRouter::new();
            fluxer_svc::router::run_router(config, router, transport, shutdown).await
        }
        Mode::Shard => {
            let shard = build_shard(&settings, &transport).await?;
            fluxer_svc::shard::run_shard(config, shard, transport, shutdown).await
        }
        Mode::Combined => {
            let shard = build_shard(&settings, &transport).await?;
            let router = MessagesRouter::new();
            fluxer_svc::combined::run_combined(config, router, shard, transport, shutdown).await
        }
    }
}

async fn build_shard(
    settings: &Config,
    transport: &NatsTransport,
) -> anyhow::Result<MessagesShard<NatsTransport>> {
    let config = &settings.service;
    let media_signing = settings
        .media_signing
        .clone()
        .ok_or_else(|| anyhow::anyhow!("a messages shard needs its media signing keys"))?;
    match config.database_backend {
        DatabaseBackend::Postgres => {
            let postgres_config = fluxer_svc::postgres::PostgresConfig::from_service_config(config);
            let pool = fluxer_svc::postgres::connect(&postgres_config).await?;
            let kv = fluxer_svc::postgres::KvClient::new(pool, &postgres_config)?;
            MessagesShard::new_postgres(
                kv,
                transport.clone(),
                settings.reaction_counts.clone(),
                media_signing,
            )
        }
        DatabaseBackend::Cassandra => {
            #[cfg(feature = "scylla")]
            {
                let scylla_config = fluxer_svc::scylla::ScyllaConfig::from_service_config(config);
                let db = fluxer_svc::scylla::connect(&scylla_config).await?;
                MessagesShard::new_scylla(
                    db,
                    transport.clone(),
                    settings.reaction_counts.clone(),
                    media_signing,
                )
                .await
            }
            #[cfg(not(feature = "scylla"))]
            {
                anyhow::bail!("FLUXER_DATABASE_BACKEND=cassandra requires the scylla feature");
            }
        }
    }
}
