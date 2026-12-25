// SPDX-License-Identifier: AGPL-3.0-or-later

use std::cell::RefCell;
use std::rc::Rc;
use std::time::Duration;

use pipewire as pw;
use pw::context::ContextRc;
use pw::core::PW_ID_CORE;
use pw::main_loop::MainLoopRc;
use pw::metadata::{Metadata, MetadataListener};
use pw::spa::utils::result::AsyncSeq;
use pw::types::ObjectType;

use crate::audio::io::enumerate::{DeviceDirection, parse_pipewire_default_node};

const METADATA_NAME_KEY: &str = "metadata.name";
const DEFAULT_METADATA_NAME: &str = "default";
const DEFAULT_SINK_KEY: &str = "default.audio.sink";
const DEFAULT_SOURCE_KEY: &str = "default.audio.source";
const READ_TIMEOUT: Duration = Duration::from_secs(2);
const METADATA_OBJECTS_MAX: usize = 4;

fn metadata_key(direction: DeviceDirection) -> &'static str {
    match direction {
        DeviceDirection::Input => DEFAULT_SOURCE_KEY,
        DeviceDirection::Output => DEFAULT_SINK_KEY,
    }
}

pub(crate) fn default_node_name(direction: DeviceDirection) -> Option<String> {
    let key = metadata_key(direction);
    pw::init();
    let mainloop = MainLoopRc::new(None).ok()?;
    let context = ContextRc::new(&mainloop, None).ok()?;
    let core = context.connect_rc(None).ok()?;
    let registry = core.get_registry_rc().ok()?;

    let node: Rc<RefCell<Option<String>>> = Rc::default();
    let pending: Rc<RefCell<Vec<AsyncSeq>>> = Rc::default();
    let bound: Rc<RefCell<Vec<(Metadata, MetadataListener)>>> = Rc::default();
    pending.borrow_mut().push(core.sync(0).ok()?);

    let _core_listener = core
        .add_listener_local()
        .done({
            let pending = pending.clone();
            let mainloop = mainloop.clone();
            move |id, seq| {
                if id != PW_ID_CORE {
                    return;
                }
                let mut pending = pending.borrow_mut();
                pending.retain(|waiting| *waiting != seq);
                if pending.is_empty() {
                    mainloop.quit();
                }
            }
        })
        .register();

    let _registry_listener = registry
        .add_listener_local()
        .global({
            let registry = registry.clone();
            let core = core.clone();
            let node = node.clone();
            let pending = pending.clone();
            let bound = bound.clone();
            move |global| {
                if global.type_ != ObjectType::Metadata {
                    return;
                }
                if !global.props.is_some_and(|props| {
                    props.get(METADATA_NAME_KEY) == Some(DEFAULT_METADATA_NAME)
                }) {
                    return;
                }
                if bound.borrow().len() >= METADATA_OBJECTS_MAX {
                    return;
                }
                let Ok(metadata) = registry.bind::<Metadata, _>(global) else {
                    return;
                };
                let node = node.clone();
                let listener = metadata
                    .add_listener_local()
                    .property(move |_, property_key, _, value| {
                        if property_key == Some(key) {
                            *node.borrow_mut() = value.and_then(parse_pipewire_default_node);
                        }
                        0
                    })
                    .register();
                let Ok(seq) = core.sync(0) else {
                    return;
                };
                pending.borrow_mut().push(seq);
                bound.borrow_mut().push((metadata, listener));
            }
        })
        .register();

    let timer = mainloop.loop_().add_timer({
        let mainloop = mainloop.clone();
        move |_| mainloop.quit()
    });
    if timer
        .update_timer(Some(READ_TIMEOUT), None)
        .into_result()
        .is_err()
    {
        return None;
    }
    mainloop.run();
    node.take()
}
