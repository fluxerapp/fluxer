// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::OnceLock;
use windows::Win32::Devices::Display::{
    DISPLAYCONFIG_DEVICE_INFO_GET_SDR_WHITE_LEVEL, DISPLAYCONFIG_DEVICE_INFO_GET_SOURCE_NAME,
    DISPLAYCONFIG_DEVICE_INFO_HEADER, DISPLAYCONFIG_MODE_INFO, DISPLAYCONFIG_PATH_INFO,
    DISPLAYCONFIG_SDR_WHITE_LEVEL, DISPLAYCONFIG_SOURCE_DEVICE_NAME, DisplayConfigGetDeviceInfo,
    GetDisplayConfigBufferSizes, QDC_ONLY_ACTIVE_PATHS, QueryDisplayConfig,
};
use windows::Win32::Foundation::{ERROR_INSUFFICIENT_BUFFER, ERROR_SUCCESS};
use windows::Win32::Graphics::Direct3D::Fxc::{D3DCOMPILE_OPTIMIZATION_LEVEL3, D3DCompile};
use windows::Win32::Graphics::Direct3D::{D3D_PRIMITIVE_TOPOLOGY_TRIANGLELIST, ID3DBlob};
use windows::Win32::Graphics::Direct3D11::{
    D3D11_BIND_CONSTANT_BUFFER, D3D11_BIND_RENDER_TARGET, D3D11_BIND_SHADER_RESOURCE,
    D3D11_BUFFER_DESC, D3D11_SUBRESOURCE_DATA, D3D11_TEXTURE2D_DESC, D3D11_USAGE_DEFAULT,
    D3D11_USAGE_IMMUTABLE, D3D11_VIEWPORT, ID3D11Buffer, ID3D11Device, ID3D11DeviceContext,
    ID3D11PixelShader, ID3D11RenderTargetView, ID3D11ShaderResourceView, ID3D11Texture2D,
    ID3D11VertexShader,
};
use windows::Win32::Graphics::Dxgi::Common::{DXGI_FORMAT, DXGI_SAMPLE_DESC};
use windows::Win32::Graphics::Gdi::{GetMonitorInfoW, HMONITOR, MONITORINFO, MONITORINFOEXW};
use windows::core::{PCSTR, s};

pub(super) use crate::capture::tone_map::SDR_WHITE_NITS_DEFAULT;
use crate::capture::tone_map::TONE_MAP_KNEE;

const SCRGB_UNIT_NITS: f32 = 80.0;
const SDR_WHITE_LEVEL_UNIT: f32 = 1000.0;
const SDR_WHITE_NITS_MIN: f32 = 80.0;
const SDR_WHITE_NITS_MAX: f32 = 1000.0;
const DISPLAY_CONFIG_QUERY_ATTEMPTS: u32 = 3;
const DISPLAY_CONFIG_PATH_LIMIT: u32 = 64;

const TONE_MAP_SHADER: &str = r"
Texture2D<float4> source_texture : register(t0);
cbuffer tone_map : register(b0) {
    float sdr_scale;
    float knee;
    float2 padding;
};
struct vs_output {
    float4 position : SV_Position;
};
vs_output vs_main(uint vertex_id : SV_VertexID) {
    vs_output output;
    float2 corner = float2((vertex_id << 1) & 2, vertex_id & 2);
    output.position = float4(corner * float2(2.0, -2.0) + float2(-1.0, 1.0), 0.0, 1.0);
    return output;
}
float4 ps_main(vs_output input) : SV_Target {
    float3 colour = max(source_texture.Load(int3(input.position.xy, 0)).rgb * sdr_scale, 0.0);
    float peak = max(colour.r, max(colour.g, colour.b));
    if (peak > knee) {
        float excess = peak - knee;
        float range = 1.0 - knee;
        float mapped = knee + range * excess / (excess + range);
        colour *= mapped / peak;
    }
    return float4(colour, 1.0);
}
";

struct ToneMapBytecode {
    vertex: Vec<u8>,
    pixel: Vec<u8>,
}

static TONE_MAP_BYTECODE: OnceLock<Result<ToneMapBytecode, String>> = OnceLock::new();

pub(super) fn sdr_scale(sdr_white_nits: f32) -> f32 {
    assert!(sdr_white_nits.is_finite());
    let nits = sdr_white_nits.clamp(SDR_WHITE_NITS_MIN, SDR_WHITE_NITS_MAX);
    SCRGB_UNIT_NITS / nits
}

pub(super) fn sdr_white_nits(monitor: HMONITOR) -> Result<f32, String> {
    assert!(!monitor.is_invalid());
    let mut info = MONITORINFOEXW::default();
    info.monitorInfo.cbSize = size_of::<MONITORINFOEXW>() as u32;
    let found = unsafe {
        GetMonitorInfoW(
            monitor,
            (&mut info as *mut MONITORINFOEXW).cast::<MONITORINFO>(),
        )
    };
    if !found.as_bool() {
        return Err("GetMonitorInfoW failed for the SDR white level".to_owned());
    }
    let paths = active_display_paths()?;
    for path in &paths {
        let mut source = DISPLAYCONFIG_SOURCE_DEVICE_NAME {
            header: DISPLAYCONFIG_DEVICE_INFO_HEADER {
                r#type: DISPLAYCONFIG_DEVICE_INFO_GET_SOURCE_NAME,
                size: size_of::<DISPLAYCONFIG_SOURCE_DEVICE_NAME>() as u32,
                adapterId: path.sourceInfo.adapterId,
                id: path.sourceInfo.id,
            },
            ..Default::default()
        };
        if unsafe { DisplayConfigGetDeviceInfo(&mut source.header) } != ERROR_SUCCESS.0 as i32 {
            continue;
        }
        if !gdi_names_match(&source.viewGdiDeviceName, &info.szDevice) {
            continue;
        }
        let mut white = DISPLAYCONFIG_SDR_WHITE_LEVEL {
            header: DISPLAYCONFIG_DEVICE_INFO_HEADER {
                r#type: DISPLAYCONFIG_DEVICE_INFO_GET_SDR_WHITE_LEVEL,
                size: size_of::<DISPLAYCONFIG_SDR_WHITE_LEVEL>() as u32,
                adapterId: path.targetInfo.adapterId,
                id: path.targetInfo.id,
            },
            SDRWhiteLevel: 0,
        };
        let status = unsafe { DisplayConfigGetDeviceInfo(&mut white.header) };
        if status != ERROR_SUCCESS.0 as i32 {
            return Err(format!(
                "DisplayConfigGetDeviceInfo(SDR white level) failed with {status}"
            ));
        }
        if white.SDRWhiteLevel == 0 {
            return Err("the display reported an SDR white level of zero".to_owned());
        }
        return Ok(white.SDRWhiteLevel as f32 / SDR_WHITE_LEVEL_UNIT * SCRGB_UNIT_NITS);
    }
    Err("no active display path matches the capture monitor".to_owned())
}

fn gdi_names_match(left: &[u16; 32], right: &[u16; 32]) -> bool {
    let trimmed =
        |name: &[u16; 32]| -> usize { name.iter().position(|unit| *unit == 0).unwrap_or(32) };
    left[..trimmed(left)] == right[..trimmed(right)]
}

fn active_display_paths() -> Result<Vec<DISPLAYCONFIG_PATH_INFO>, String> {
    for _ in 0..DISPLAY_CONFIG_QUERY_ATTEMPTS {
        let mut path_count = 0u32;
        let mut mode_count = 0u32;
        let sized = unsafe {
            GetDisplayConfigBufferSizes(QDC_ONLY_ACTIVE_PATHS, &mut path_count, &mut mode_count)
        };
        if sized != ERROR_SUCCESS {
            return Err(format!(
                "GetDisplayConfigBufferSizes failed with {}",
                sized.0
            ));
        }
        if path_count > DISPLAY_CONFIG_PATH_LIMIT || mode_count > DISPLAY_CONFIG_PATH_LIMIT * 2 {
            return Err(format!(
                "the display configuration reports {path_count} paths and {mode_count} modes"
            ));
        }
        let mut paths = vec![DISPLAYCONFIG_PATH_INFO::default(); path_count as usize];
        let mut modes = vec![DISPLAYCONFIG_MODE_INFO::default(); mode_count as usize];
        let queried = unsafe {
            QueryDisplayConfig(
                QDC_ONLY_ACTIVE_PATHS,
                &mut path_count,
                paths.as_mut_ptr(),
                &mut mode_count,
                modes.as_mut_ptr(),
                None,
            )
        };
        if queried == ERROR_INSUFFICIENT_BUFFER {
            continue;
        }
        if queried != ERROR_SUCCESS {
            return Err(format!("QueryDisplayConfig failed with {}", queried.0));
        }
        paths.truncate(path_count as usize);
        return Ok(paths);
    }
    Err("the display configuration kept changing while it was queried".to_owned())
}

fn compile_stage(entry: PCSTR, target: PCSTR) -> Result<Vec<u8>, String> {
    let mut code: Option<ID3DBlob> = None;
    let mut errors: Option<ID3DBlob> = None;
    let compiled = unsafe {
        D3DCompile(
            TONE_MAP_SHADER.as_ptr().cast(),
            TONE_MAP_SHADER.len(),
            s!("fluxer-voice-tone-map"),
            None,
            None,
            entry,
            target,
            D3DCOMPILE_OPTIMIZATION_LEVEL3,
            0,
            &mut code,
            Some(&mut errors),
        )
    };
    if let Err(error) = compiled {
        let detail = errors.map(|blob| blob_bytes(&blob)).unwrap_or_default();
        return Err(format!(
            "D3DCompile of the tone mapping shader failed: {error}: {}",
            String::from_utf8_lossy(&detail).trim()
        ));
    }
    let code = code.ok_or_else(|| "D3DCompile returned no tone mapping bytecode".to_owned())?;
    Ok(blob_bytes(&code))
}

fn blob_bytes(blob: &ID3DBlob) -> Vec<u8> {
    let size = unsafe { blob.GetBufferSize() };
    let pointer = unsafe { blob.GetBufferPointer() };
    if pointer.is_null() || size == 0 {
        return Vec::new();
    }
    unsafe { std::slice::from_raw_parts(pointer.cast::<u8>(), size) }.to_vec()
}

fn tone_map_bytecode() -> Result<&'static ToneMapBytecode, String> {
    TONE_MAP_BYTECODE
        .get_or_init(|| {
            Ok(ToneMapBytecode {
                vertex: compile_stage(s!("vs_main"), s!("vs_4_0"))?,
                pixel: compile_stage(s!("ps_main"), s!("ps_4_0"))?,
            })
        })
        .as_ref()
        .map_err(Clone::clone)
}

#[repr(C)]
struct ToneMapConstants {
    sdr_scale: f32,
    knee: f32,
    padding: [f32; 2],
}

const _: () = assert!(size_of::<ToneMapConstants>() == 16);

pub(super) struct ToneMapPass {
    vertex_shader: ID3D11VertexShader,
    pixel_shader: ID3D11PixelShader,
    constants: ID3D11Buffer,
    input_view: ID3D11ShaderResourceView,
    output: ID3D11Texture2D,
    output_view: ID3D11RenderTargetView,
    width: u32,
    height: u32,
}

impl ToneMapPass {
    pub(super) fn new(
        device: &ID3D11Device,
        input: &ID3D11Texture2D,
        width: u32,
        height: u32,
        sdr_white_nits: f32,
        output_format: DXGI_FORMAT,
    ) -> Result<Self, String> {
        assert!(width >= 2 && height >= 2);
        let bytecode = tone_map_bytecode()?;
        let mut vertex_shader = None;
        unsafe { device.CreateVertexShader(&bytecode.vertex, None, Some(&mut vertex_shader)) }
            .map_err(|error| format!("CreateVertexShader for HDR tone mapping: {error}"))?;
        let mut pixel_shader = None;
        unsafe { device.CreatePixelShader(&bytecode.pixel, None, Some(&mut pixel_shader)) }
            .map_err(|error| format!("CreatePixelShader for HDR tone mapping: {error}"))?;
        let constants = ToneMapConstants {
            sdr_scale: sdr_scale(sdr_white_nits),
            knee: TONE_MAP_KNEE,
            padding: [0.0; 2],
        };
        let buffer_desc = D3D11_BUFFER_DESC {
            ByteWidth: size_of::<ToneMapConstants>() as u32,
            Usage: D3D11_USAGE_IMMUTABLE,
            BindFlags: D3D11_BIND_CONSTANT_BUFFER.0 as u32,
            CPUAccessFlags: 0,
            MiscFlags: 0,
            StructureByteStride: 0,
        };
        let initial = D3D11_SUBRESOURCE_DATA {
            pSysMem: (&constants as *const ToneMapConstants).cast(),
            SysMemPitch: 0,
            SysMemSlicePitch: 0,
        };
        let mut constant_buffer = None;
        unsafe { device.CreateBuffer(&buffer_desc, Some(&initial), Some(&mut constant_buffer)) }
            .map_err(|error| format!("CreateBuffer for HDR tone mapping: {error}"))?;
        let mut input_view = None;
        unsafe { device.CreateShaderResourceView(input, None, Some(&mut input_view)) }
            .map_err(|error| format!("CreateShaderResourceView for HDR tone mapping: {error}"))?;
        let output_desc = D3D11_TEXTURE2D_DESC {
            Width: width,
            Height: height,
            MipLevels: 1,
            ArraySize: 1,
            Format: output_format,
            SampleDesc: DXGI_SAMPLE_DESC {
                Count: 1,
                Quality: 0,
            },
            Usage: D3D11_USAGE_DEFAULT,
            BindFlags: (D3D11_BIND_RENDER_TARGET.0 | D3D11_BIND_SHADER_RESOURCE.0) as u32,
            CPUAccessFlags: 0,
            MiscFlags: 0,
        };
        let mut output = None;
        unsafe { device.CreateTexture2D(&output_desc, None, Some(&mut output)) }
            .map_err(|error| format!("CreateTexture2D for HDR tone mapping: {error}"))?;
        let output = output.ok_or("the HDR tone mapping target was not returned")?;
        let mut output_view = None;
        unsafe { device.CreateRenderTargetView(&output, None, Some(&mut output_view)) }
            .map_err(|error| format!("CreateRenderTargetView for HDR tone mapping: {error}"))?;
        Ok(Self {
            vertex_shader: vertex_shader
                .ok_or("the tone mapping vertex shader was not returned")?,
            pixel_shader: pixel_shader.ok_or("the tone mapping pixel shader was not returned")?,
            constants: constant_buffer.ok_or("the tone mapping constants were not returned")?,
            input_view: input_view.ok_or("the tone mapping input view was not returned")?,
            output,
            output_view: output_view.ok_or("the tone mapping target view was not returned")?,
            width,
            height,
        })
    }

    pub(super) fn output(&self) -> &ID3D11Texture2D {
        &self.output
    }

    pub(super) fn run(&self, context: &ID3D11DeviceContext) {
        let viewport = D3D11_VIEWPORT {
            TopLeftX: 0.0,
            TopLeftY: 0.0,
            Width: self.width as f32,
            Height: self.height as f32,
            MinDepth: 0.0,
            MaxDepth: 1.0,
        };
        unsafe {
            context.IASetInputLayout(None);
            context.IASetPrimitiveTopology(D3D_PRIMITIVE_TOPOLOGY_TRIANGLELIST);
            context.VSSetShader(&self.vertex_shader, None);
            context.PSSetShader(&self.pixel_shader, None);
            context.PSSetConstantBuffers(0, Some(&[Some(self.constants.clone())]));
            context.PSSetShaderResources(0, Some(&[Some(self.input_view.clone())]));
            context.OMSetRenderTargets(Some(&[Some(self.output_view.clone())]), None);
            context.RSSetViewports(Some(&[viewport]));
            context.Draw(3, 0);
            context.OMSetRenderTargets(None, None);
            context.PSSetShaderResources(0, Some(&[None]));
        }
    }
}
