// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::future::Future;
use std::os::fd::OwnedFd;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex, MutexGuard};
use std::task::{Poll, Waker};
use std::thread::{self, JoinHandle};
use std::time::Duration;

use futures_lite::{FutureExt, StreamExt, future};
use zbus::message::Type as MessageType;
use zbus::zvariant::{OwnedObjectPath, OwnedValue, Value};
use zbus::{Connection, MatchRule, MessageStream, Proxy};

use super::policy::{
    CursorPlan, HANDLE_TOKEN_RANDOM_BYTES, PERSIST_MODE_PERSISTENT, PORTAL_DESTINATION,
    PORTAL_PATH, PROPERTIES_INTERFACE, ParentWindow, PortalFailure, REQUEST_INTERFACE,
    RestoreToken, SCREEN_CAST_INTERFACE, SCREEN_CAST_VERSION_MIN, SESSION_INTERFACE,
    SourceSelection, choose_cursor_plan, handle_token, issued_restore_token, plan_restore_token,
    request_path, session_path,
};
use super::streams::{
    PORTAL_STREAMS_MAX, PORTAL_STRING_BYTES_MAX, PortalStream, PortalStreamBuilder, select_stream,
};

const PORTAL_METHOD_TIMEOUT: Duration = Duration::from_secs(5);
const PORTAL_DIALOG_TIMEOUT: Duration = Duration::from_secs(5 * 60);
const CANCEL_POLL_INTERVAL: Duration = Duration::from_millis(100);
const RESPONSE_BODY_BYTES_MAX: usize = 1024 * 1024;
const RESPONSE_RESULTS_MAX: usize = 64;
const NO_BACKEND_ERRORS: [&str; 5] = [
    "org.freedesktop.DBus.Error.ServiceUnknown",
    "org.freedesktop.DBus.Error.UnknownInterface",
    "org.freedesktop.DBus.Error.UnknownMethod",
    "org.freedesktop.DBus.Error.UnknownObject",
    "org.freedesktop.DBus.Error.UnknownProperty",
];

#[derive(Debug, Clone)]
pub struct PortalRequest {
    pub selection: SourceSelection,
    pub show_cursor: bool,
    pub parent_window: ParentWindow,
    pub restore_token: Option<RestoreToken>,
    pub persist: bool,
}

pub struct PortalShare {
    pub session: PortalSession,
    pub stream: PortalStream,
    pub remote: OwnedFd,
    pub version: u32,
    pub cursor: CursorPlan,
    pub restored_from_token: bool,
    pub restore_token: Option<RestoreToken>,
}

pub struct PortalSession {
    connection: Connection,
    handle: OwnedObjectPath,
    open: bool,
    closed_signal: Option<MessageStream>,
    closed_by_portal: Arc<AtomicBool>,
}

impl PortalSession {
    pub fn close(&mut self) -> Result<(), PortalFailure> {
        if !self.open {
            return Ok(());
        }
        self.open = false;
        self.closed_signal = None;
        if self.closed_by_portal.load(Ordering::Acquire) {
            return Ok(());
        }
        async_io::block_on(close_object(
            &self.connection,
            &self.handle,
            SESSION_INTERFACE,
        ))
    }

    pub fn watch_closed(
        &mut self,
        on_closed: impl FnOnce() + Send + 'static,
    ) -> Result<SessionWatch, PortalFailure> {
        let Some(mut signal) = self.closed_signal.take() else {
            return Err(protocol("the session Closed signal is already watched"));
        };
        let stop = Arc::new(WatchStop::default());
        let thread_stop = Arc::clone(&stop);
        let closed_by_portal = Arc::clone(&self.closed_by_portal);
        let thread = thread::Builder::new()
            .name("fluxer-voice-portal-watch".to_owned())
            .spawn(move || {
                let closed = async {
                    let _ = signal.next().await;
                    true
                };
                let stopped = async {
                    thread_stop.wait().await;
                    false
                };
                if async_io::block_on(closed.or(stopped)) {
                    closed_by_portal.store(true, Ordering::Release);
                    on_closed();
                }
            })
            .map_err(|error| PortalFailure::Bus(format!("no portal watch thread: {error}")))?;
        Ok(SessionWatch {
            stop,
            thread: Some(thread),
        })
    }
}

#[derive(Default)]
struct WatchStop {
    state: Mutex<(bool, Option<Waker>)>,
}

impl WatchStop {
    fn lock(&self) -> MutexGuard<'_, (bool, Option<Waker>)> {
        self.state
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    fn stop(&self) {
        let waker = {
            let mut state = self.lock();
            state.0 = true;
            state.1.take()
        };
        if let Some(waker) = waker {
            waker.wake();
        }
    }

    fn wait(&self) -> impl Future<Output = ()> + '_ {
        future::poll_fn(move |context| {
            let mut state = self.lock();
            if state.0 {
                return Poll::Ready(());
            }
            state.1 = Some(context.waker().clone());
            Poll::Pending
        })
    }
}

pub struct SessionWatch {
    stop: Arc<WatchStop>,
    thread: Option<JoinHandle<()>>,
}

impl SessionWatch {
    pub fn stop(&mut self) {
        self.stop.stop();
        if let Some(thread) = self.thread.take()
            && thread.join().is_err()
        {
            eprintln!("fluxer-voice: the portal session watch thread panicked");
        }
    }
}

impl Drop for SessionWatch {
    fn drop(&mut self) {
        self.stop();
    }
}

impl Drop for PortalSession {
    fn drop(&mut self) {
        if let Err(error) = self.close() {
            eprintln!("fluxer-voice: portal session close: {error}");
        }
    }
}

fn bus_failure(error: zbus::Error) -> PortalFailure {
    if let zbus::Error::MethodError(name, _, _) = &error
        && NO_BACKEND_ERRORS.contains(&name.as_str())
    {
        return PortalFailure::NoBackend(name.to_string());
    }
    PortalFailure::Bus(error.to_string())
}

async fn close_object(
    connection: &Connection,
    path: &OwnedObjectPath,
    interface: &'static str,
) -> Result<(), PortalFailure> {
    let proxy = Proxy::new(connection, PORTAL_DESTINATION, path.as_str(), interface)
        .await
        .map_err(bus_failure)?;
    proxy
        .call::<_, _, ()>("Close", &())
        .await
        .map_err(bus_failure)
}

fn unwrap_variant<'a>(value: &'a Value<'a>) -> &'a Value<'a> {
    match value {
        Value::Value(inner) => inner.as_ref(),
        other => other,
    }
}

fn read_u32(value: &Value<'_>) -> Option<u32> {
    match unwrap_variant(value) {
        Value::U32(number) => Some(*number),
        Value::I32(number) => u32::try_from(*number).ok(),
        _ => None,
    }
}

fn read_i32(value: &Value<'_>) -> Option<i32> {
    match unwrap_variant(value) {
        Value::I32(number) => Some(*number),
        Value::U32(number) => i32::try_from(*number).ok(),
        _ => None,
    }
}

fn read_string(value: &Value<'_>) -> Option<String> {
    match unwrap_variant(value) {
        Value::Str(text) if text.as_str().len() <= PORTAL_STRING_BYTES_MAX => {
            Some(text.as_str().to_owned())
        }
        Value::ObjectPath(path) => Some(path.as_str().to_owned()),
        _ => None,
    }
}

fn read_pair(value: &Value<'_>) -> Option<(i32, i32)> {
    let Value::Structure(structure) = unwrap_variant(value) else {
        return None;
    };
    let [first, second] = structure.fields() else {
        return None;
    };
    Some((read_i32(first)?, read_i32(second)?))
}

fn protocol(reason: &str) -> PortalFailure {
    PortalFailure::Protocol(reason.to_owned())
}

fn parse_stream(entry: &Value<'_>) -> Result<PortalStream, PortalFailure> {
    let Value::Structure(structure) = unwrap_variant(entry) else {
        return Err(protocol("a stream is not a structure"));
    };
    let [node, properties] = structure.fields() else {
        return Err(protocol("a stream has the wrong arity"));
    };
    let node_id = read_u32(node).ok_or_else(|| protocol("a stream node id is not u32"))?;
    let Value::Dict(dict) = unwrap_variant(properties) else {
        return Err(protocol("stream properties are not a dictionary"));
    };
    let mut builder = PortalStreamBuilder::default();
    let invalid =
        |error: super::streams::InvalidPortalStream| PortalFailure::Protocol(error.to_string());
    for (key, value) in dict.iter() {
        let Value::Str(key) = key else {
            return Err(protocol("a stream property key is not a string"));
        };
        match key.as_str() {
            "source_type" => builder
                .source_type(read_u32(value).ok_or_else(|| protocol("source_type is not u32"))?)
                .map_err(invalid)?,
            "mapping_id" => builder
                .mapping_id(
                    &read_string(value).ok_or_else(|| protocol("mapping_id is not a string"))?,
                )
                .map_err(invalid)?,
            "size" => {
                let (width, height) =
                    read_pair(value).ok_or_else(|| protocol("size is not (ii)"))?;
                builder.size(width, height).map_err(invalid)?;
            }
            "position" => {
                let (x, y) = read_pair(value).ok_or_else(|| protocol("position is not (ii)"))?;
                builder.position(x, y).map_err(invalid)?;
            }
            _ => builder.ignored_property().map_err(invalid)?,
        }
    }
    builder.finish(node_id).map_err(invalid)
}

fn parse_streams(results: &HashMap<String, OwnedValue>) -> Result<PortalStream, PortalFailure> {
    let Some(raw) = results.get("streams") else {
        return Err(PortalFailure::NoStreams);
    };
    let Value::Array(array) = unwrap_variant(raw) else {
        return Err(protocol("streams is not an array"));
    };
    if array.len() > PORTAL_STREAMS_MAX {
        return Err(protocol("too many streams"));
    }
    if array.is_empty() {
        return Err(PortalFailure::NoStreams);
    }
    let streams = array
        .iter()
        .map(parse_stream)
        .collect::<Result<Vec<_>, _>>()?;
    select_stream(streams).map_err(|error| PortalFailure::Protocol(error.to_string()))
}

fn mint_token(prefix: &str) -> Result<String, PortalFailure> {
    let mut random = [0_u8; HANDLE_TOKEN_RANDOM_BYTES];
    getrandom::fill(&mut random)
        .map_err(|error| PortalFailure::Bus(format!("no entropy for a portal token: {error}")))?;
    Ok(handle_token(prefix, &random))
}

struct Portal<'a> {
    connection: Connection,
    unique_name: String,
    screen_cast: Proxy<'a>,
    cancel: &'a AtomicBool,
}

enum Waited {
    Response(Result<(u32, HashMap<String, OwnedValue>), PortalFailure>),
    Timeout,
    Cancelled,
}

impl Portal<'_> {
    async fn property_u32(&self, name: &str) -> Result<Option<u32>, PortalFailure> {
        let properties = Proxy::new(
            &self.connection,
            PORTAL_DESTINATION,
            PORTAL_PATH,
            PROPERTIES_INTERFACE,
        )
        .await
        .map_err(bus_failure)?;
        let value: OwnedValue = match properties.call("Get", &(SCREEN_CAST_INTERFACE, name)).await {
            Ok(value) => value,
            Err(zbus::Error::MethodError(error, _, _))
                if error.as_str() == "org.freedesktop.DBus.Error.InvalidArgs" =>
            {
                return Ok(None);
            }
            Err(error) => return Err(bus_failure(error)),
        };
        read_u32(&value)
            .map(Some)
            .ok_or_else(|| protocol("a ScreenCast property is not u32"))
    }

    async fn wait_for(&self, stream: &mut MessageStream) -> Waited {
        let response = async {
            let Some(message) = stream.next().await else {
                return Waited::Response(Err(PortalFailure::Bus(
                    "the session bus closed during a portal request".to_owned(),
                )));
            };
            let message = match message {
                Ok(message) => message,
                Err(error) => return Waited::Response(Err(bus_failure(error))),
            };
            let body = message.body();
            if body.len() > RESPONSE_BODY_BYTES_MAX {
                return Waited::Response(Err(protocol("the portal response is too large")));
            }
            let parsed: Result<(u32, HashMap<String, OwnedValue>), _> = body.deserialize();
            Waited::Response(match parsed {
                Ok((_, results)) if results.len() > RESPONSE_RESULTS_MAX => {
                    Err(protocol("the portal response has too many results"))
                }
                Ok(parsed) => Ok(parsed),
                Err(_) => Err(protocol("the portal response did not parse")),
            })
        };
        let timeout = async {
            async_io::Timer::after(PORTAL_DIALOG_TIMEOUT).await;
            Waited::Timeout
        };
        let cancel = async {
            while !self.cancel.load(Ordering::Acquire) {
                async_io::Timer::after(CANCEL_POLL_INTERVAL).await;
            }
            Waited::Cancelled
        };
        response.or(timeout).or(cancel).await
    }

    async fn subscribe_session_closed(
        &self,
        session: &str,
    ) -> Result<MessageStream, PortalFailure> {
        let rule = MatchRule::builder()
            .msg_type(MessageType::Signal)
            .sender(PORTAL_DESTINATION)
            .and_then(|builder| builder.interface(SESSION_INTERFACE))
            .and_then(|builder| builder.member("Closed"))
            .and_then(|builder| builder.path(session.to_owned()))
            .map_err(bus_failure)?
            .build();
        MessageStream::for_match_rule(rule, &self.connection, Some(1))
            .await
            .map_err(bus_failure)
    }

    async fn subscribe(&self, token: &str) -> Result<(String, MessageStream), PortalFailure> {
        let expected = request_path(&self.unique_name, token);
        let rule = MatchRule::builder()
            .msg_type(MessageType::Signal)
            .sender(PORTAL_DESTINATION)
            .and_then(|builder| builder.interface(REQUEST_INTERFACE))
            .and_then(|builder| builder.member("Response"))
            .and_then(|builder| builder.path(expected.clone()))
            .map_err(bus_failure)?
            .build();
        let stream = MessageStream::for_match_rule(rule, &self.connection, Some(8))
            .await
            .map_err(bus_failure)?;
        Ok((expected, stream))
    }

    async fn close_request(&self, path: &str) {
        let Ok(path) = OwnedObjectPath::try_from(path) else {
            return;
        };
        if let Err(error) = close_object(&self.connection, &path, REQUEST_INTERFACE).await {
            eprintln!("fluxer-voice: portal request close: {error}");
        }
    }

    async fn complete(
        &self,
        expected: &str,
        reply: Result<OwnedObjectPath, zbus::Error>,
        mut stream: MessageStream,
    ) -> Result<HashMap<String, OwnedValue>, PortalFailure> {
        let reply = reply.map_err(bus_failure)?;
        if reply.as_str() != expected {
            self.close_request(reply.as_str()).await;
            return Err(protocol(
                "the portal answered on an unexpected request path",
            ));
        }
        let failure = match self.wait_for(&mut stream).await {
            Waited::Response(Ok((code, results))) => {
                return match PortalFailure::from_response_code(code) {
                    None => Ok(results),
                    Some(failure) => Err(failure),
                };
            }
            Waited::Response(Err(failure)) => failure,
            Waited::Timeout => PortalFailure::Timeout,
            Waited::Cancelled => PortalFailure::Cancelled,
        };
        self.close_request(expected).await;
        Err(failure)
    }

    async fn create_session(&self) -> Result<(OwnedObjectPath, MessageStream), PortalFailure> {
        let token = mint_token("fluxer_sc_create")?;
        let session_token = mint_token("fluxer_sc_session")?;
        let expected_session = session_path(&self.unique_name, &session_token);
        let closed_signal = self.subscribe_session_closed(&expected_session).await?;
        let (expected, stream) = self.subscribe(&token).await?;
        let mut options: HashMap<&str, Value<'_>> = HashMap::new();
        options.insert("handle_token", Value::from(token.as_str()));
        options.insert("session_handle_token", Value::from(session_token.as_str()));
        let reply = self.screen_cast.call("CreateSession", &(options,)).await;
        let results = self.complete(&expected, reply, stream).await?;
        let handle = results
            .get("session_handle")
            .and_then(|value| read_string(value))
            .ok_or_else(|| protocol("CreateSession returned no session handle"))?;
        let handle = OwnedObjectPath::try_from(handle)
            .map_err(|_| protocol("the session handle is not an object path"))?;
        if handle.as_str() != expected_session {
            let _ = close_object(&self.connection, &handle, SESSION_INTERFACE).await;
            return Err(protocol(
                "the session handle differs from the requested token",
            ));
        }
        Ok((handle, closed_signal))
    }

    async fn select_sources(
        &self,
        session: &OwnedObjectPath,
        types: u32,
        cursor: CursorPlan,
        persist: bool,
        restore_token: Option<&str>,
    ) -> Result<(), PortalFailure> {
        let token = mint_token("fluxer_sc_select")?;
        let (expected, stream) = self.subscribe(&token).await?;
        let mut options: HashMap<&str, Value<'_>> = HashMap::new();
        options.insert("handle_token", Value::from(token.as_str()));
        options.insert("types", Value::from(types));
        options.insert("multiple", Value::from(false));
        if let Some(mode) = cursor.portal_mode() {
            options.insert("cursor_mode", Value::from(mode));
        }
        if persist {
            options.insert("persist_mode", Value::from(PERSIST_MODE_PERSISTENT));
        }
        if let Some(restore_token) = restore_token {
            options.insert("restore_token", Value::from(restore_token));
        }
        let reply = self
            .screen_cast
            .call("SelectSources", &(session, options))
            .await;
        self.complete(&expected, reply, stream).await.map(|_| ())
    }

    async fn start(
        &self,
        session: &OwnedObjectPath,
        parent_window: &str,
    ) -> Result<HashMap<String, OwnedValue>, PortalFailure> {
        let token = mint_token("fluxer_sc_start")?;
        let (expected, stream) = self.subscribe(&token).await?;
        let mut options: HashMap<&str, Value<'_>> = HashMap::new();
        options.insert("handle_token", Value::from(token.as_str()));
        let reply = self
            .screen_cast
            .call("Start", &(session, parent_window, options))
            .await;
        self.complete(&expected, reply, stream).await
    }

    async fn open_remote(&self, session: &OwnedObjectPath) -> Result<OwnedFd, PortalFailure> {
        let options: HashMap<&str, Value<'_>> = HashMap::new();
        let fd: zbus::zvariant::OwnedFd = self
            .screen_cast
            .call("OpenPipeWireRemote", &(session, options))
            .await
            .map_err(bus_failure)?;
        Ok(OwnedFd::from(fd))
    }
}

async fn connect() -> Result<Connection, PortalFailure> {
    zbus::connection::Builder::session()
        .map_err(|error| PortalFailure::NoBackend(format!("no session bus: {error}")))?
        .method_timeout(PORTAL_METHOD_TIMEOUT)
        .build()
        .await
        .map_err(|error| PortalFailure::NoBackend(format!("no session bus: {error}")))
}

async fn open_share_async(
    request: &PortalRequest,
    cancel: &AtomicBool,
) -> Result<PortalShare, PortalFailure> {
    let connection = connect().await?;
    let unique_name = connection
        .unique_name()
        .map(|name| name.as_str().to_owned())
        .ok_or_else(|| PortalFailure::Bus("the session bus gave no unique name".to_owned()))?;
    let screen_cast = Proxy::new(
        &connection,
        PORTAL_DESTINATION,
        PORTAL_PATH,
        SCREEN_CAST_INTERFACE,
    )
    .await
    .map_err(bus_failure)?;
    let portal = Portal {
        connection: connection.clone(),
        unique_name,
        screen_cast,
        cancel,
    };
    let version = portal
        .property_u32("version")
        .await?
        .filter(|version| *version >= SCREEN_CAST_VERSION_MIN)
        .ok_or_else(|| {
            PortalFailure::NoBackend("the ScreenCast interface has no version".to_owned())
        })?;
    let available_types = portal
        .property_u32("AvailableSourceTypes")
        .await?
        .unwrap_or(0);
    let types = request
        .selection
        .portal_types(available_types)
        .ok_or(PortalFailure::NoSourceType)?;
    let cursor_modes = if version >= super::policy::SCREEN_CAST_CURSOR_MODES_VERSION {
        portal
            .property_u32("AvailableCursorModes")
            .await?
            .unwrap_or(0)
    } else {
        0
    };
    let cursor = choose_cursor_plan(version, cursor_modes, request.show_cursor);
    let tokens = plan_restore_token(version, request.persist, request.restore_token.as_ref());
    let (handle, closed_signal) = portal.create_session().await?;
    let plan = SharePlan {
        types,
        cursor,
        persist: tokens.persist,
        restore_token: tokens.restore.map(RestoreToken::as_str),
        parent_window: request.parent_window.identifier(),
    };
    match share_on_session(&portal, &handle, &plan).await {
        Ok(shared) => Ok(PortalShare {
            session: PortalSession {
                connection,
                handle,
                open: true,
                closed_signal: Some(closed_signal),
                closed_by_portal: Arc::new(AtomicBool::new(false)),
            },
            stream: shared.stream,
            remote: shared.remote,
            version,
            cursor: shared.cursor,
            restored_from_token: tokens.restore.is_some(),
            restore_token: shared.restore_token,
        }),
        Err(failure) => {
            if let Err(error) = close_object(&connection, &handle, SESSION_INTERFACE).await {
                eprintln!("fluxer-voice: portal session close after a failed share: {error}");
            }
            Err(failure)
        }
    }
}

struct SharePlan<'a> {
    types: u32,
    cursor: CursorPlan,
    persist: bool,
    restore_token: Option<&'a str>,
    parent_window: String,
}

struct SharedSource {
    stream: PortalStream,
    remote: OwnedFd,
    cursor: CursorPlan,
    restore_token: Option<RestoreToken>,
}

async fn share_on_session(
    portal: &Portal<'_>,
    session: &OwnedObjectPath,
    plan: &SharePlan<'_>,
) -> Result<SharedSource, PortalFailure> {
    portal
        .select_sources(
            session,
            plan.types,
            plan.cursor,
            plan.persist,
            plan.restore_token,
        )
        .await?;
    let results = portal.start(session, &plan.parent_window).await?;
    let stream = parse_streams(&results)?;
    let cursor = match results.get("cursor_mode") {
        None => plan.cursor,
        Some(value) => read_u32(value)
            .and_then(CursorPlan::from_portal_mode)
            .ok_or_else(|| protocol("Start returned an unknown cursor mode"))?,
    };
    let restore_token = issued_restore_token(
        plan.persist,
        results
            .get("restore_token")
            .and_then(|value| read_string(value))
            .as_deref(),
    );
    let remote = portal.open_remote(session).await?;
    Ok(SharedSource {
        stream,
        remote,
        cursor,
        restore_token,
    })
}

pub fn open_share(
    request: &PortalRequest,
    cancel: &AtomicBool,
) -> Result<PortalShare, PortalFailure> {
    async_io::block_on(open_share_async(request, cancel))
}
