# fluxer-voice-client-core licenses

The voice engine compiles these third-party crates for audio processing into
its web and desktop builds, together with every crate those crates depend on.
The DeepFilterNet3 model weights the desktop build bundles and the web build
downloads come with `deep_filter` under the same MIT or Apache-2.0 terms.
Each keeps its upstream license. Targets says which builds compile the crate.

The engine also contains libwebrtc's random FEC packet mask tables
(https://webrtc.googlesource.com/src), ported to Rust in `fluxer-voice-protocol`
as `src/rtp/fec_masks.rs`. They are BSD-3-Clause, and their license is in
`fluxer_voice/protocol/LICENSE-WEBRTC.txt`.

| Crate | Version | Source | License (SPDX) | Targets |
| --- | --- | --- | --- | --- |
| `sonora` | 0.2.0 | https://github.com/dignifiedquire/sonora | BSD-3-Clause | All |
| `sonora-aec3` | 0.2.0 | https://github.com/dignifiedquire/sonora | BSD-3-Clause | All |
| `sonora-agc2` | 0.2.0 | https://github.com/dignifiedquire/sonora | BSD-3-Clause | All |
| `sonora-common-audio` | 0.2.0 | https://github.com/dignifiedquire/sonora | BSD-3-Clause | All |
| `sonora-fft` | 0.2.0 | https://github.com/dignifiedquire/sonora | BSD-3-Clause | All |
| `sonora-ns` | 0.2.0 | https://github.com/dignifiedquire/sonora | BSD-3-Clause | All |
| `sonora-simd` | 0.2.0 | https://github.com/dignifiedquire/sonora | BSD-3-Clause | All |
| `nnnoiseless` | 0.5.2 | https://github.com/jneem/nnnoiseless | BSD-3-Clause | All |
| `deep_filter` | 0.5.7-pre | vendored in `fluxer_voice/third-party/deep_filter/libDF` from https://github.com/Rikorose/DeepFilterNet | MIT OR Apache-2.0 | All |
| `realfft` | 3.5.1 | https://github.com/HEnquist/realfft | MIT | All |
| `rustfft` | 6.4.1 | https://github.com/ejmahler/RustFFT | MIT OR Apache-2.0 | All |
| `num-integer` | 0.1.47 | https://github.com/rust-num/num-integer | MIT OR Apache-2.0 | All |
| `primal-check` | 0.3.4 | https://github.com/huonw/primal | MIT OR Apache-2.0 | All |
| `strength_reduce` | 0.2.4 | https://github.com/ejmahler/strength_reduce | MIT OR Apache-2.0 | All |
| `transpose` | 0.2.3 | https://github.com/ejmahler/transpose | MIT OR Apache-2.0 | All |
| `biquad` | 0.6.0 | https://github.com/korken89/biquad-rs | MIT OR Apache-2.0 | All |
| `num-complex` | 0.4.6 | https://github.com/rust-num/num-complex | MIT OR Apache-2.0 | All |
| `bytemuck` | 1.25.2 | https://github.com/Lokathor/bytemuck | Zlib OR Apache-2.0 OR MIT | All |
| `libm` | 0.2.16 | https://github.com/rust-lang/compiler-builtins | MIT | All |
| `num-traits` | 0.2.19 | https://github.com/rust-num/num-traits | MIT OR Apache-2.0 | All |
| `derive_more` | 2.1.1 | https://github.com/JelteF/derive_more | MIT | All |
| `tracing` | 0.1.44 | https://github.com/tokio-rs/tracing | MIT | All |
| `tracing-core` | 0.1.36 | https://github.com/tokio-rs/tracing | MIT | All |
| `pin-project-lite` | 0.2.19 | https://github.com/taiki-e/pin-project-lite | Apache-2.0 OR MIT | All |
| `once_cell` | 1.21.4 | https://github.com/matklad/once_cell | MIT OR Apache-2.0 | All |
| `cpufeatures` | 0.3.1 | https://github.com/RustCrypto/utils | MIT OR Apache-2.0 | x86_64 |
| `adler2` | 2.0.1 | https://github.com/oyvindln/adler2 | 0BSD OR MIT OR Apache-2.0 | All |
| `allocator-api2` | 0.2.22 | https://github.com/zakarumych/allocator-api2 | MIT OR Apache-2.0 | All |
| `anyhow` | 1.0.105 | https://github.com/dtolnay/anyhow | MIT OR Apache-2.0 | All |
| `anymap3` | 1.1.0 | https://github.com/reivilibre/anymap3 | BlueOak-1.0.0 OR MIT OR Apache-2.0 | All |
| `bit-set` | 0.10.0 | https://github.com/contain-rs/bit-set | Apache-2.0 OR MIT | All |
| `bit-vec` | 0.9.1 | https://github.com/contain-rs/bit-vec | Apache-2.0 OR MIT | All |
| `block-buffer` | 0.12.2 | https://github.com/RustCrypto/utils | MIT OR Apache-2.0 | All |
| `bumpalo` | 3.20.4 | https://github.com/fitzgen/bumpalo | MIT OR Apache-2.0 | All |
| `byteorder` | 1.5.1 | https://github.com/BurntSushi/byteorder | Unlicense OR MIT | All |
| `bytes` | 1.12.2 | https://github.com/tokio-rs/bytes | MIT | All |
| `cfg-if` | 1.0.5 | https://github.com/rust-lang/cfg-if | MIT OR Apache-2.0 | All |
| `chacha20` | 0.10.2 | https://github.com/RustCrypto/stream-ciphers | MIT OR Apache-2.0 | All |
| `cipher` | 0.5.2 | https://github.com/RustCrypto/traits | MIT OR Apache-2.0 | All |
| `const-random` | 0.1.18 | https://github.com/tkaitchuck/constrandom | MIT OR Apache-2.0 | All |
| `crc32fast` | 1.5.6 | https://github.com/srijs/rust-crc32fast | MIT OR Apache-2.0 | All |
| `critical-section` | 1.2.0 | https://github.com/rust-embedded/critical-section | MIT OR Apache-2.0 | All |
| `crossbeam-channel` | 0.5.17 | https://github.com/crossbeam-rs/crossbeam | MIT OR Apache-2.0 | All |
| `crossbeam-utils` | 0.8.23 | https://github.com/crossbeam-rs/crossbeam | MIT OR Apache-2.0 | All |
| `crunchy` | 0.2.4 | https://github.com/eira-fransham/crunchy | MIT | All |
| `crypto-common` | 0.2.2 | https://github.com/RustCrypto/traits | MIT OR Apache-2.0 | All |
| `dlv-list` | 0.5.2 | https://github.com/sgodwincs/dlv-list-rs | MIT OR Apache-2.0 | All |
| `downcast-rs` | 2.0.2 | https://github.com/marcianx/downcast-rs | MIT OR Apache-2.0 | All |
| `dyn-clone` | 1.0.20 | https://github.com/dtolnay/dyn-clone | MIT OR Apache-2.0 | All |
| `dyn-eq` | 0.1.3 | https://github.com/Rayzeq/dyn-eq | MPL-2.0 | All |
| `dyn-hash` | 1.0.0 | https://github.com/dtolnay/dyn-hash | MIT OR Apache-2.0 | All |
| `either` | 1.19.0 | https://github.com/rayon-rs/either | MIT OR Apache-2.0 | All |
| `equivalent` | 1.0.3 | https://github.com/indexmap-rs/equivalent | Apache-2.0 OR MIT | All |
| `erased-serde` | 0.4.11 | https://github.com/dtolnay/erased-serde | MIT OR Apache-2.0 | All |
| `fastrand` | 2.5.0 | https://github.com/smol-rs/fastrand | Apache-2.0 OR MIT | All |
| `filetime` | 0.2.30 | https://github.com/alexcrichton/filetime | MIT OR Apache-2.0 | All |
| `flate2` | 1.1.11 | https://github.com/rust-lang/flate2-rs | MIT OR Apache-2.0 | All |
| `float-ord` | 0.3.2 | https://github.com/notriddle/rust-float-ord | MIT  OR  Apache-2.0 | All |
| `foldhash` | 0.2.0 | https://github.com/orlp/foldhash | Zlib | All |
| `getrandom` | 0.2.17 | https://github.com/rust-random/getrandom | MIT OR Apache-2.0 | All |
| `getrandom` | 0.4.4 | https://github.com/rust-random/getrandom | MIT OR Apache-2.0 | All |
| `half` | 2.7.1 | https://github.com/VoidStarKat/half-rs | MIT OR Apache-2.0 | All |
| `hashbrown` | 0.14.5 | https://github.com/rust-lang/hashbrown | MIT OR Apache-2.0 | All |
| `hashbrown` | 0.16.1 | https://github.com/rust-lang/hashbrown | MIT OR Apache-2.0 | All |
| `hashbrown` | 0.17.2 | https://github.com/rust-lang/hashbrown | MIT OR Apache-2.0 | All |
| `hybrid-array` | 0.4.15 | https://github.com/RustCrypto/hybrid-array | MIT OR Apache-2.0 | All |
| `indexmap` | 2.14.2 | https://github.com/indexmap-rs/indexmap | Apache-2.0 OR MIT | All |
| `inout` | 0.2.6 | https://github.com/RustCrypto/utils | MIT OR Apache-2.0 | All |
| `inventory` | 0.3.25 | https://github.com/dtolnay/inventory | MIT OR Apache-2.0 | All |
| `itertools` | 0.12.1 | https://github.com/rust-itertools/itertools | MIT OR Apache-2.0 | All |
| `itertools` | 0.14.0 | https://github.com/rust-itertools/itertools | MIT OR Apache-2.0 | All |
| `itoa` | 1.0.19 | https://github.com/dtolnay/itoa | MIT OR Apache-2.0 | All |
| `lazy_static` | 1.5.1 | https://github.com/rust-lang-nursery/lazy-static.rs | MIT OR Apache-2.0 | All |
| `libc` | 0.2.191 | https://github.com/rust-lang/libc | MIT OR Apache-2.0 | All |
| `lock_api` | 0.4.14 | https://github.com/Amanieu/parking_lot | MIT OR Apache-2.0 | All |
| `log` | 0.4.35 | https://github.com/rust-lang/log | MIT OR Apache-2.0 | All |
| `maplit` | 1.0.2 | https://github.com/bluss/maplit | MIT OR Apache-2.0 | All |
| `matrixmultiply` | 0.3.11 | https://github.com/bluss/matrixmultiply/ | MIT OR Apache-2.0 | All |
| `memchr` | 2.8.4 | https://github.com/BurntSushi/memchr | Unlicense OR MIT | All |
| `memmap2` | 0.9.12 | https://github.com/RazrFalcon/memmap2-rs | MIT OR Apache-2.0 | All |
| `memo-map` | 0.3.4 | https://github.com/mitsuhiko/memo-map | Apache-2.0 | All |
| `minijinja` | 2.24.0 | https://github.com/mitsuhiko/minijinja | Apache-2.0 | All |
| `miniz_oxide` | 0.9.1 | https://github.com/Frommi/miniz_oxide/tree/master/miniz_oxide | MIT OR Zlib OR Apache-2.0 | All |
| `ndarray` | 0.17.2 | https://github.com/rust-ndarray/ndarray | MIT OR Apache-2.0 | All |
| `nom` | 8.0.0 | https://github.com/rust-bakery/nom | MIT | All |
| `nom-language` | 0.1.0 | https://github.com/rust-bakery/nom | MIT | All |
| `ordered-multimap` | 0.7.3 | https://github.com/sgodwincs/ordered-multimap-rs | MIT | All |
| `parking_lot` | 0.12.5 | https://github.com/Amanieu/parking_lot | MIT OR Apache-2.0 | All |
| `parking_lot_core` | 0.9.12 | https://github.com/Amanieu/parking_lot | MIT OR Apache-2.0 | All |
| `portable-atomic` | 1.15.0 | https://github.com/taiki-e/portable-atomic | Apache-2.0 OR MIT | All |
| `prost` | 0.14.4 | https://github.com/tokio-rs/prost | Apache-2.0 | All |
| `quote` | 1.0.47 | https://github.com/dtolnay/quote | MIT OR Apache-2.0 | All |
| `rand` | 0.10.4 | https://github.com/rust-random/rand | MIT OR Apache-2.0 | All |
| `rand_core` | 0.10.1 | https://github.com/rust-random/rand_core | MIT OR Apache-2.0 | All |
| `rand_distr` | 0.6.0 | https://github.com/rust-random/rand_distr | MIT OR Apache-2.0 | All |
| `rawpointer` | 0.2.1 | https://github.com/bluss/rawpointer/ | MIT OR Apache-2.0 | All |
| `rubato` | 0.14.1 | https://github.com/HEnquist/rubato | MIT | All |
| `rust-ini` | 0.21.3 | https://github.com/zonyitoo/rust-ini | MIT | All |
| `safetensors` | 0.8.0 | https://github.com/huggingface/safetensors | Apache-2.0 | All |
| `same-file` | 1.0.6 | https://github.com/BurntSushi/same-file | Unlicense OR MIT | All |
| `scan_fmt` | 0.2.6 | https://github.com/wlentz/scan_fmt | MIT | All |
| `scopeguard` | 1.2.0 | https://github.com/bluss/scopeguard | MIT OR Apache-2.0 | All |
| `serde` | 1.0.230 | https://github.com/serde-rs/serde | MIT OR Apache-2.0 | All |
| `serde_core` | 1.0.230 | https://github.com/serde-rs/serde | MIT OR Apache-2.0 | All |
| `serde_json` | 1.0.157 | https://github.com/serde-rs/json | MIT OR Apache-2.0 | All |
| `simd-adler32` | 0.3.10 | https://github.com/mcountryman/simd-adler32 | MIT | All |
| `smallvec` | 1.16.6 | https://github.com/smallvec/smallvec | MIT OR Apache-2.0 | All |
| `string-interner` | 0.20.0 | https://github.com/robbepop/string-interner | MIT OR Apache-2.0 | All |
| `subtle` | 2.6.1 | https://github.com/dalek-cryptography/subtle | BSD-3-Clause | All |
| `syn` | 2.0.119 | https://github.com/dtolnay/syn | MIT OR Apache-2.0 | All |
| `syn` | 3.0.10 | https://github.com/dtolnay/syn | MIT OR Apache-2.0 | All |
| `tar` | 0.4.46 | https://github.com/composefs/tar-rs | MIT OR Apache-2.0 | All |
| `tempfile` | 3.27.0 | https://github.com/Stebalien/tempfile | MIT OR Apache-2.0 | All |
| `thiserror` | 1.0.69 | https://github.com/dtolnay/thiserror | MIT OR Apache-2.0 | All |
| `tiny-keccak` | 2.0.2 | https://crates.io/crates/tiny-keccak | CC0-1.0 | All |
| `tract-core` | 0.23.4 | https://github.com/snipsco/tract | MIT OR Apache-2.0 | All |
| `tract-data` | 0.23.4 | https://github.com/snipsco/tract | MIT OR Apache-2.0 | All |
| `tract-extra` | 0.23.4 | https://github.com/snipsco/tract | MIT OR Apache-2.0 | All |
| `tract-hir` | 0.23.4 | https://github.com/snipsco/tract | MIT OR Apache-2.0 | All |
| `tract-linalg` | 0.23.4 | https://github.com/snipsco/tract | MIT OR Apache-2.0 | All |
| `tract-nnef` | 0.23.4 | https://github.com/snipsco/tract | MIT OR Apache-2.0 | All |
| `tract-onnx` | 0.23.4 | https://github.com/snipsco/tract | MIT OR Apache-2.0 | All |
| `tract-onnx-opl` | 0.23.4 | https://github.com/snipsco/tract | MIT OR Apache-2.0 | All |
| `tract-pulse` | 0.23.4 | https://github.com/snipsco/tract | MIT OR Apache-2.0 | All |
| `tract-pulse-opl` | 0.23.4 | https://github.com/snipsco/tract | MIT OR Apache-2.0 | All |
| `tract-transformers` | 0.23.4 | https://github.com/snipsco/tract | MIT OR Apache-2.0 | All |
| `typeid` | 1.0.3 | https://github.com/dtolnay/typeid | MIT OR Apache-2.0 | All |
| `typenum` | 1.20.1 | https://github.com/paholg/typenum | MIT OR Apache-2.0 | All |
| `unicode-ident` | 1.0.27 | https://github.com/dtolnay/unicode-ident | (MIT OR Apache-2.0) AND Unicode-3.0 | All |
| `walkdir` | 2.5.1 | https://github.com/BurntSushi/walkdir | Unlicense OR MIT | All |
| `wasm-bindgen` | 0.2.130 | https://github.com/wasm-bindgen/wasm-bindgen | MIT OR Apache-2.0 | All |
| `wasm-bindgen-macro-support` | 0.2.130 | https://github.com/wasm-bindgen/wasm-bindgen/tree/main/crates/macro-support | MIT OR Apache-2.0 | All |
| `wasm-bindgen-shared` | 0.2.130 | https://github.com/wasm-bindgen/wasm-bindgen/tree/master/crates/shared | MIT OR Apache-2.0 | All |
| `zerocopy` | 0.8.66 | https://github.com/google/zerocopy | BSD-2-Clause OR Apache-2.0 OR MIT | All |
| `zeroize` | 1.9.2 | https://github.com/RustCrypto/utils | Apache-2.0 OR MIT | All |
| `zlib-rs` | 0.6.9 | https://github.com/trifectatechfoundation/zlib-rs | Zlib | All |
| `zmij` | 1.0.23 | https://github.com/dtolnay/zmij | MIT | All |

No Fluxer license notice grants rights to third-party trademarks or brand names.
