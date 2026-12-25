// SPDX-License-Identifier: AGPL-3.0-or-later

#pragma once

#include <array>
#include <atomic>
#include <chrono>
#include <memory>
#include <mutex>

#include <dave/dave_interfaces.h>

#include "dave_ext.h"
#include "cryptor.h"
#include "frame_processors.h"

namespace fluxer {
namespace dave {

enum class OutboundLane : uint8_t { Microphone, ScreenAudio, CameraVideo, ScreenVideo };

constexpr size_t kOutboundGenerationCount = DAVE_EXT_OUTBOUND_GENERATION_COUNT;

enum class OutboundEncryptResult : uint8_t {
    Success,
    EncryptionFailure,
    MissingKeyRatchet,
    MissingCryptor,
    TooManyAttempts,
    Busy,
    GenerationWindowExhausted,
};

enum class OutboundFrameBuffers : uint8_t { Reserved, OnDemand };

class OutboundEncryptor final {
public:
    explicit OutboundEncryptor(OutboundFrameBuffers frameBuffers = OutboundFrameBuffers::Reserved);
    ~OutboundEncryptor() noexcept = default;

    bool SetFluxerKeyRatchet(std::unique_ptr<::discord::dave::IKeyRatchet> keyRatchet);
    OutboundEncryptResult EncryptLane(OutboundLane lane,
                                      ::discord::dave::Codec codec,
                                      uint32_t ssrc,
                                      ::discord::dave::ArrayView<const uint8_t> frame,
                                      ::discord::dave::ArrayView<uint8_t> encryptedFrame,
                                      size_t* bytesWritten);

    size_t GetMaxCiphertextByteSize(::discord::dave::MediaType mediaType,
                                    size_t frameSize);
    ::discord::dave::EncryptorStats GetStats(
      ::discord::dave::MediaType mediaType) const;

private:
    static constexpr size_t kKeyDigestBytes = 32;
    using TimePoint = std::chrono::time_point<std::chrono::steady_clock>;
    using LaneCryptors =
      std::array<std::unique_ptr<::discord::dave::ICryptor>, kOutboundGenerationCount>;

    struct LaneState {
        explicit LaneState(size_t frameBytesCapacity);

        mutable std::mutex gate;
        ::discord::dave::OutboundFrameProcessor frameProcessor;
        LaneCryptors cryptors{};
        ::discord::dave::EncryptorStats stats{};
    };

    struct StagedBank {
        LaneCryptors microphone{};
        LaneCryptors screenAudio{};
        LaneCryptors cameraVideo{};
        LaneCryptors screenVideo{};
        std::array<uint8_t, kKeyDigestBytes> firstKeyDigest{};
    };

    struct PreparedFrame {
        size_t frameSize;
        uint8_t unencryptedRangesSize;
    };

    struct ReservedNonce {
        ::discord::dave::TruncatedSyncNonce nonce;
        size_t generation;
    };

    LaneState& StateForLane(OutboundLane lane);
    static bool LaneAccepts(OutboundLane lane,
                            ::discord::dave::Codec codec,
                            size_t frameSize);
    bool StageCryptorBank(::discord::dave::IKeyRatchet& keyRatchet, StagedBank& staged);
    void PublishCryptorBank(StagedBank staged);
    bool FirstKeyDigestMatches(const StagedBank& staged) const;
    OutboundEncryptResult EncryptLocked(LaneState& state,
                                        ::discord::dave::Codec codec,
                                        ::discord::dave::ArrayView<const uint8_t> frame,
                                        ::discord::dave::ArrayView<uint8_t> encryptedFrame,
                                        size_t* bytesWritten);
    OutboundEncryptResult PrepareFrameEncryption(
      LaneState& state,
      ::discord::dave::Codec codec,
      ::discord::dave::ArrayView<const uint8_t> frame,
      ::discord::dave::ArrayView<uint8_t> encryptedFrame,
      PreparedFrame& prepared);
    OutboundEncryptResult EncryptAttempts(LaneState& state,
                                          const PreparedFrame& prepared,
                                          ::discord::dave::ArrayView<uint8_t> encryptedFrame,
                                          size_t* bytesWritten);
    OutboundEncryptResult EncryptAttempt(LaneState& state,
                                         ::discord::dave::ICryptor& cryptor,
                                         ::discord::dave::TruncatedSyncNonce nonce,
                                         const PreparedFrame& prepared,
                                         ::discord::dave::ArrayView<uint8_t> encryptedFrame,
                                         size_t* bytesWritten,
                                         uint64_t attempt);
    OutboundEncryptResult WriteFrameMetadata(
      ::discord::dave::OutboundFrameProcessor& frameProcessor,
      const PreparedFrame& prepared,
      ::discord::dave::ArrayView<uint8_t> encryptedFrame,
      ::discord::dave::TruncatedSyncNonce nonce,
      size_t& encryptedFrameBytes);
    bool CalculateRangesSize(const ::discord::dave::OutboundRanges& ranges,
                             uint8_t& rangesSize) const;
    bool ReserveNonce(ReservedNonce& reserved);
    void SettleStats(LaneState& state, TimePoint started, OutboundEncryptResult result);
    static ::discord::dave::EncryptorStats AddStats(
      ::discord::dave::EncryptorStats first,
      const ::discord::dave::EncryptorStats& second);
    static ::discord::dave::EncryptorStats SnapshotStats(const LaneState& state);

    LaneState microphone_;
    LaneState screenAudio_;
    LaneState cameraVideo_;
    LaneState screenVideo_;

    std::mutex nonceMutex_;
    uint64_t nextNonce_{0};
    std::mutex controlMutex_;
    std::array<uint8_t, kKeyDigestBytes> activeFirstKeyDigest_{};
    bool activeFirstKeyDigestSet_{false};
    std::atomic_bool bankReady_{false};
};

}
}
