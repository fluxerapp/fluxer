// SPDX-License-Identifier: AGPL-3.0-or-later

use std::ffi::c_void;
use std::mem::{MaybeUninit, size_of};
use std::ptr::{NonNull, null};

use objc2_core_audio::{
    AudioObjectGetPropertyData, AudioObjectID, AudioObjectPropertyAddress,
    AudioObjectPropertyScope, AudioObjectPropertySelector, kAudioDevicePropertyDataSource,
    kAudioDevicePropertyDataSourceNameForIDCFString, kAudioDevicePropertyModelUID,
    kAudioDevicePropertyTransportType, kAudioDeviceTransportTypeAVB,
    kAudioDeviceTransportTypeAggregate, kAudioDeviceTransportTypeAirPlay,
    kAudioDeviceTransportTypeBluetooth, kAudioDeviceTransportTypeBluetoothLE,
    kAudioDeviceTransportTypeBuiltIn, kAudioDeviceTransportTypeDisplayPort,
    kAudioDeviceTransportTypeFireWire, kAudioDeviceTransportTypeHDMI, kAudioDeviceTransportTypePCI,
    kAudioDeviceTransportTypeThunderbolt, kAudioDeviceTransportTypeUSB,
    kAudioDeviceTransportTypeVirtual, kAudioHardwarePropertyTranslateUIDToDevice,
    kAudioObjectPropertyElementMain, kAudioObjectPropertyName, kAudioObjectPropertyScopeGlobal,
    kAudioObjectPropertyScopeInput, kAudioObjectPropertyScopeOutput, kAudioObjectSystemObject,
};
use objc2_core_audio_types::AudioValueTranslation;
use objc2_core_foundation::{CFRetained, CFString};

use crate::audio::io::enumerate::DeviceDirection;

const TRANSPORT_TYPE_AUTO_AGGREGATE: u32 = 0x6667_7270;
const USB_VID_PID_LEN: usize = 9;

const TRANSPORT_NAMES: [(u32, &str); 13] = [
    (kAudioDeviceTransportTypeBuiltIn, "Built-in"),
    (kAudioDeviceTransportTypeAggregate, "Aggregate"),
    (TRANSPORT_TYPE_AUTO_AGGREGATE, "AutoAggregate"),
    (kAudioDeviceTransportTypeVirtual, "Virtual"),
    (kAudioDeviceTransportTypePCI, "PCI"),
    (kAudioDeviceTransportTypeFireWire, "FireWire"),
    (kAudioDeviceTransportTypeBluetooth, "Bluetooth"),
    (kAudioDeviceTransportTypeBluetoothLE, "Bluetooth LE"),
    (kAudioDeviceTransportTypeHDMI, "HDMI"),
    (kAudioDeviceTransportTypeDisplayPort, "DisplayPort"),
    (kAudioDeviceTransportTypeAirPlay, "AirPlay"),
    (kAudioDeviceTransportTypeAVB, "AVB"),
    (kAudioDeviceTransportTypeThunderbolt, "Thunderbolt"),
];

pub(crate) fn chromium_device_label(uid: &str, direction: DeviceDirection) -> Option<String> {
    let device = translate_uid(uid)?;
    let scope = match direction {
        DeviceDirection::Input => kAudioObjectPropertyScopeInput,
        DeviceDirection::Output => kAudioObjectPropertyScopeOutput,
    };
    let base = chromium_base(data_source_name(device, scope).or_else(|| {
        string_property(
            device,
            kAudioObjectPropertyName,
            kAudioObjectPropertyScopeGlobal,
        )
    }))?;
    let transport = scalar_property::<u32>(
        device,
        kAudioDevicePropertyTransportType,
        kAudioObjectPropertyScopeGlobal,
    );
    let model = if transport == Some(kAudioDeviceTransportTypeUSB) {
        string_property(
            device,
            kAudioDevicePropertyModelUID,
            kAudioObjectPropertyScopeGlobal,
        )
    } else {
        None
    };
    Some(labelled(&base, transport, model.as_deref()))
}

fn chromium_base(name: Option<String>) -> Option<String> {
    name.filter(|name| !name.is_empty())
}

pub(crate) fn labelled(base: &str, transport: Option<u32>, model: Option<&str>) -> String {
    let suffix = match transport {
        Some(transport) if transport == kAudioDeviceTransportTypeUSB => model.and_then(usb_vid_pid),
        Some(transport) => transport_name(transport).map(str::to_owned),
        None => None,
    };
    match suffix {
        Some(suffix) => format!("{base} ({suffix})"),
        None => base.to_owned(),
    }
}

fn transport_name(transport: u32) -> Option<&'static str> {
    TRANSPORT_NAMES
        .iter()
        .find(|(value, _)| *value == transport)
        .map(|(_, name)| *name)
}

fn usb_vid_pid(model: &str) -> Option<String> {
    let bytes = model.as_bytes();
    let len = bytes.len();
    if len <= USB_VID_PID_LEN + 1 || bytes[len - 5] != b':' || bytes[len - 10] != b':' {
        return None;
    }
    let tail = model.get(len - USB_VID_PID_LEN..)?;
    Some(tail.to_ascii_lowercase())
}

fn address(
    selector: AudioObjectPropertySelector,
    scope: AudioObjectPropertyScope,
) -> AudioObjectPropertyAddress {
    AudioObjectPropertyAddress {
        mSelector: selector,
        mScope: scope,
        mElement: kAudioObjectPropertyElementMain,
    }
}

fn translate_uid(uid: &str) -> Option<AudioObjectID> {
    let uid = CFString::from_str(uid);
    let uid_ref: *const CFString = &*uid;
    let address = address(
        kAudioHardwarePropertyTranslateUIDToDevice,
        kAudioObjectPropertyScopeGlobal,
    );
    let mut device: AudioObjectID = 0;
    let mut data_size = size_of::<AudioObjectID>() as u32;
    let status = unsafe {
        AudioObjectGetPropertyData(
            kAudioObjectSystemObject as AudioObjectID,
            NonNull::from(&address),
            size_of::<*const CFString>() as u32,
            (&raw const uid_ref).cast(),
            NonNull::from(&mut data_size),
            NonNull::from(&mut device).cast(),
        )
    };
    (status == 0 && device != 0 && data_size == size_of::<AudioObjectID>() as u32).then_some(device)
}

fn scalar_property<T: Copy>(
    device: AudioObjectID,
    selector: AudioObjectPropertySelector,
    scope: AudioObjectPropertyScope,
) -> Option<T> {
    let address = address(selector, scope);
    let mut value = MaybeUninit::<T>::uninit();
    let mut data_size = size_of::<T>() as u32;
    let status = unsafe {
        AudioObjectGetPropertyData(
            device,
            NonNull::from(&address),
            0,
            null(),
            NonNull::from(&mut data_size),
            NonNull::new(value.as_mut_ptr().cast())?,
        )
    };
    (status == 0 && data_size == size_of::<T>() as u32).then(|| unsafe { value.assume_init() })
}

fn string_property(
    device: AudioObjectID,
    selector: AudioObjectPropertySelector,
    scope: AudioObjectPropertyScope,
) -> Option<String> {
    let raw = scalar_property::<*mut CFString>(device, selector, scope)?;
    let owned = unsafe { CFRetained::from_raw(NonNull::new(raw)?) };
    Some(owned.to_string())
}

fn data_source_name(device: AudioObjectID, scope: AudioObjectPropertyScope) -> Option<String> {
    let mut source = scalar_property::<u32>(device, kAudioDevicePropertyDataSource, scope)?;
    let mut name: *mut CFString = std::ptr::null_mut();
    let mut translation = AudioValueTranslation {
        mInputData: NonNull::from(&mut source).cast::<c_void>(),
        mInputDataSize: size_of::<u32>() as u32,
        mOutputData: NonNull::from(&mut name).cast::<c_void>(),
        mOutputDataSize: size_of::<*mut CFString>() as u32,
    };
    let address = address(kAudioDevicePropertyDataSourceNameForIDCFString, scope);
    let mut data_size = size_of::<AudioValueTranslation>() as u32;
    let status = unsafe {
        AudioObjectGetPropertyData(
            device,
            NonNull::from(&address),
            0,
            null(),
            NonNull::from(&mut data_size),
            NonNull::from(&mut translation).cast(),
        )
    };
    if status != 0 {
        return None;
    }
    let owned = unsafe { CFRetained::from_raw(NonNull::new(name)?) };
    Some(owned.to_string())
}
