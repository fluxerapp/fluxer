// SPDX-License-Identifier: AGPL-3.0-or-later

use std::path::PathBuf;
use std::process::ExitCode;
use std::sync::Arc;

use clap::{Parser, Subcommand};
use fluxer_common::config::EnvMap;
use fluxer_voice_server::config::{
    Config, admin_bind_from_env, merge_env_file, parse_env_file, resolve_env,
};
use fluxer_voice_server::control::outbox::http_client;
use fluxer_voice_server::drain::{DrainTrigger, listen_for_signals};
use fluxer_voice_server::http::{NodeState, new_boot_id, serve};
use fluxer_voice_server::probe::cli::{self as probe, ProbeArgs};

#[derive(Debug, Parser)]
#[command(name = "fluxer-voice", version, disable_help_subcommand = true)]
struct Args {
    #[command(subcommand)]
    command: Option<Command>,
}

#[derive(Debug, Subcommand)]
enum Command {
    #[command(about = "Run the voice node (the default)")]
    Serve,
    #[command(about = "Validate the configuration and exit")]
    CheckConfig {
        #[arg(
            long,
            value_name = "PATH",
            help = "Read missing keys from a dotenv file"
        )]
        env_file: Option<PathBuf>,
        #[arg(long, help = "Also require the settings of a production node")]
        production: bool,
    },
    #[command(about = "Ask the running node to drain")]
    Drain {
        #[arg(long, required = true, help = "Close every session at once")]
        now: bool,
        #[arg(
            long,
            value_name = "PATH",
            help = "Read ADMIN_BIND from a dotenv file when the shell does not set it"
        )]
        env_file: Option<PathBuf>,
    },
    #[command(about = "Probe a voice node")]
    Probe(Box<ProbeArgs>),
}

fn main() -> ExitCode {
    install_panic_hook();
    match Args::parse().command.unwrap_or(Command::Serve) {
        Command::Serve => run_serve(),
        Command::CheckConfig {
            env_file,
            production,
        } => check_config(env_file, production),
        Command::Drain { env_file, .. } => drain_now(env_file),
        Command::Probe(args) => probe::run(*args),
    }
}

fn install_panic_hook() {
    let default_hook = std::panic::take_hook();
    std::panic::set_hook(Box::new(move |info| {
        tracing::error!(panic = %info, "panic, aborting");
        default_hook(info);
        std::process::abort();
    }));
}

fn process_vars() -> Vec<(String, String)> {
    std::env::vars_os()
        .filter_map(|(key, value)| Some((key.into_string().ok()?, value.into_string().ok()?)))
        .collect()
}

fn load_env(env_file: Option<PathBuf>) -> Result<EnvMap, String> {
    let mut vars = process_vars();
    if let Some(path) = env_file {
        let contents = std::fs::read_to_string(&path)
            .map_err(|error| format!("--env-file {}: {error}", path.display()))?;
        let file = parse_env_file(&contents)
            .map_err(|error| format!("--env-file {}: {error}", path.display()))?;
        vars = merge_env_file(vars, file);
    }
    resolve_env(vars).map_err(|error| error.to_string())
}

fn load_config(env_file: Option<PathBuf>) -> Result<(EnvMap, Config), Vec<String>> {
    let env = load_env(env_file).map_err(|error| vec![error])?;
    let config = Config::from_env(&env).map_err(|errors| {
        errors
            .0
            .into_iter()
            .map(|error| error.message)
            .collect::<Vec<_>>()
    })?;
    Ok((env, config))
}

fn print_errors(errors: &[String]) -> ExitCode {
    for error in errors {
        eprintln!("{error}");
    }
    ExitCode::FAILURE
}

fn check_config(env_file: Option<PathBuf>, production: bool) -> ExitCode {
    match load_config(env_file) {
        Ok((_, config)) => {
            let problems = if production {
                config.production_node_problems()
            } else {
                Vec::new()
            };
            if !problems.is_empty() {
                return print_errors(&problems);
            }
            println!("configuration is valid");
            ExitCode::SUCCESS
        }
        Err(errors) => print_errors(&errors),
    }
}

fn load_admin_bind(env_file: Option<PathBuf>) -> Result<std::net::SocketAddr, Vec<String>> {
    let env = load_env(env_file).map_err(|error| vec![error])?;
    admin_bind_from_env(&env).map_err(|errors| {
        errors
            .0
            .into_iter()
            .map(|error| error.message)
            .collect::<Vec<_>>()
    })
}

fn drain_now(env_file: Option<PathBuf>) -> ExitCode {
    let admin_bind = match load_admin_bind(env_file) {
        Ok(bind) => bind,
        Err(errors) => return print_errors(&errors),
    };
    let url = format!("http://{admin_bind}/_drain_now");
    let result = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .map_err(anyhow::Error::from)
        .and_then(|runtime| {
            runtime.block_on(async {
                let response = http_client()?.post(&url).send().await?;
                Ok::<_, anyhow::Error>(response.status())
            })
        });
    match result {
        Ok(status) if status.is_success() => {
            println!("fluxer-voice is closing every session and stopping");
            ExitCode::SUCCESS
        }
        Ok(status) => {
            eprintln!("{url} answered {status}");
            ExitCode::FAILURE
        }
        Err(error) => {
            eprintln!("{url}: {error:#}");
            ExitCode::FAILURE
        }
    }
}

fn run_serve() -> ExitCode {
    let (env, config) = match load_config(None) {
        Ok(loaded) => loaded,
        Err(errors) => return print_errors(&errors),
    };
    tracing_subscriber::fmt()
        .json()
        .with_env_filter(env.tracing_filter("info"))
        .init();
    let result = tokio::runtime::Builder::new_multi_thread()
        .enable_all()
        .build()
        .map_err(anyhow::Error::from)
        .and_then(|runtime| {
            runtime.block_on(async {
                let state = Arc::new(NodeState::new(new_boot_id()?));
                let trigger = DrainTrigger::default();
                listen_for_signals(trigger.clone())?;
                serve(&config, state, trigger).await
            })
        });
    match result {
        Ok(()) => ExitCode::SUCCESS,
        Err(error) => {
            tracing::error!(error = format!("{error:#}"), "fluxer-voice stopped");
            ExitCode::FAILURE
        }
    }
}
