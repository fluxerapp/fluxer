// SPDX-License-Identifier: AGPL-3.0-or-later

use std::cell::RefCell;
use std::rc::Rc;
use std::time::Duration;

use pipewire as pw;
use pw::context::ContextRc;
use pw::core::PW_ID_CORE;
use pw::keys;
use pw::main_loop::MainLoopRc;
use pw::types::ObjectType;

use super::super::gamescope::{VIDEO_SOURCE_CLASS, VideoNode};
use super::PipeWireError;

const LIST_TIMEOUT: Duration = Duration::from_secs(2);
const VIDEO_NODES_MAX: usize = 64;

pub fn list_video_sources() -> Result<Vec<VideoNode>, PipeWireError> {
    pw::init();
    let mainloop = MainLoopRc::new(None).map_err(|_| PipeWireError::DaemonUnreachable)?;
    let context = ContextRc::new(&mainloop, None).map_err(|_| PipeWireError::DaemonUnreachable)?;
    let core = context
        .connect_rc(None)
        .map_err(|_| PipeWireError::DaemonUnreachable)?;
    let registry = core
        .get_registry_rc()
        .map_err(|_| PipeWireError::DaemonUnreachable)?;
    let nodes: Rc<RefCell<Vec<VideoNode>>> = Rc::default();
    let synced: Rc<RefCell<bool>> = Rc::default();
    let pending = core.sync(0).map_err(|_| PipeWireError::DaemonUnreachable)?;
    let _core_listener = core
        .add_listener_local()
        .done({
            let mainloop = mainloop.clone();
            let synced = synced.clone();
            move |id, seq| {
                if id == PW_ID_CORE && seq == pending {
                    *synced.borrow_mut() = true;
                    mainloop.quit();
                }
            }
        })
        .register();
    let _registry_listener = registry
        .add_listener_local()
        .global({
            let nodes = nodes.clone();
            move |global| {
                if global.type_ != ObjectType::Node {
                    return;
                }
                let Some(props) = global.props else {
                    return;
                };
                if props.get(*keys::MEDIA_CLASS) != Some(VIDEO_SOURCE_CLASS) {
                    return;
                }
                let mut nodes = nodes.borrow_mut();
                if nodes.len() >= VIDEO_NODES_MAX {
                    return;
                }
                nodes.push(VideoNode {
                    id: global.id,
                    name: props.get(*keys::NODE_NAME).unwrap_or_default().to_owned(),
                    media_class: VIDEO_SOURCE_CLASS.to_owned(),
                });
            }
        })
        .register();
    let timer = mainloop.loop_().add_timer({
        let mainloop = mainloop.clone();
        move |_| mainloop.quit()
    });
    timer
        .update_timer(Some(LIST_TIMEOUT), None)
        .into_result()
        .map_err(|_| PipeWireError::DaemonUnreachable)?;
    mainloop.run();
    if !*synced.borrow() {
        return Err(PipeWireError::ReadyTimeout);
    }
    Ok(nodes.take())
}
