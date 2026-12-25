// SPDX-License-Identifier: AGPL-3.0-or-later

export interface FluxerVoiceAssets {
	readonly libfluxvoiceWasmUrl: string;
	readonly libfluxplayoutWasmUrl: string;
	readonly libdaveWasmUrl: string;
	readonly deepFilterModelUrl: string;
}

export const FluxerVoiceAssets: FluxerVoiceAssets = Object.freeze({
	libfluxvoiceWasmUrl: new URL('../../generated/libfluxvoice/libfluxvoice_bg.wasm', import.meta.url).href,
	libfluxplayoutWasmUrl: new URL('../../generated/libfluxplayout/libfluxplayout.wasm', import.meta.url).href,
	libdaveWasmUrl: new URL('../../wasm/libdave/libdave.wasm', import.meta.url).href,
	deepFilterModelUrl: new URL('../../wasm/deepfilternet3/DeepFilterNet3_ll_onnx.tar.gz', import.meta.url).href,
});
