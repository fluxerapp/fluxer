// SPDX-License-Identifier: AGPL-3.0-or-later

#include "dave_outbound_encryptor.h"

#include <algorithm>
#include <cassert>
#include <cstdlib>
#include <cstring>
#include <limits>

#include <openssl/crypto.h>
#include <openssl/evp.h>

#include <bytes/bytes.h>

#include "codec_utils.h"
#include "common.h"
#include "utils/leb128.h"

namespace fluxer {
namespace dave {

using ::discord::dave::ArrayView;
using ::discord::dave::Codec;
using ::discord::dave::EncryptorStats;
using ::discord::dave::ICryptor;
using ::discord::dave::MakeArrayView;
using ::discord::dave::MediaType;
using ::discord::dave::OutboundFrameProcessor;
using ::discord::dave::OutboundRanges;
using ::discord::dave::TruncatedSyncNonce;

constexpr size_t kAudioFrameBytesMax = DAVE_EXT_AUDIO_FRAME_BYTES_MAX;
constexpr size_t kVideoFrameBytesMax = DAVE_EXT_VIDEO_FRAME_BYTES_MAX;
constexpr uint64_t kMaxCiphertextValidationAttempts = 10;
constexpr size_t kMaximumFrameOverhead =
  ::discord::dave::kSupplementalBytes + ::discord::dave::kTransformPaddingBytes;
static_assert(kMaximumFrameOverhead == DAVE_EXT_PROTECTION_OVERHEAD_BYTES_MAX);
static_assert(::discord::dave::kRatchetGenerationShiftBits <
              std::numeric_limits<uint64_t>::digits);
constexpr uint64_t kNonceGenerationSize =
  uint64_t{1} << ::discord::dave::kRatchetGenerationShiftBits;
static_assert(kOutboundGenerationCount > 0);
static_assert(kNonceGenerationSize > 0);
static_assert(kOutboundGenerationCount <=
              std::numeric_limits<uint64_t>::max() / kNonceGenerationSize);
constexpr uint64_t kNonceBudget = kOutboundGenerationCount * kNonceGenerationSize;
constexpr uint64_t kTruncatedNonceValueCount =
  uint64_t{std::numeric_limits<TruncatedSyncNonce>::max()} + 1;

static_assert(::discord::dave::kOutboundUnencryptedRangesMax * 2 <=
              ::discord::dave::kUnencryptedRangesBytesMax);
static_assert(::discord::dave::kUnencryptedRangesBytesMax <=
              std::numeric_limits<uint8_t>::max());
static_assert(kMaximumFrameOverhead <=
              std::numeric_limits<::discord::dave::SupplementalBytesSize>::max());
static_assert(kOutboundGenerationCount - 1 <=
              std::numeric_limits<::discord::dave::KeyGeneration>::max());
static_assert(kNonceBudget <= kTruncatedNonceValueCount);
static_assert(((kNonceBudget - 1) >> ::discord::dave::kRatchetGenerationShiftBits) <
              kOutboundGenerationCount);

void SaturatingIncrement(uint64_t& value)
{
    if (value != std::numeric_limits<uint64_t>::max()) {
        ++value;
    }
}

void SaturatingAdd(uint64_t& value, uint64_t added)
{
    constexpr auto maximum = std::numeric_limits<uint64_t>::max();
    value += std::min(added, maximum - value);
}

OutboundEncryptor::LaneState::LaneState(size_t frameBytesCapacity)
  : frameProcessor(frameBytesCapacity)
{
}

size_t ReservedFrameBytes(OutboundFrameBuffers frameBuffers, size_t frameBytesMax)
{
    return frameBuffers == OutboundFrameBuffers::Reserved ? frameBytesMax : 0;
}

OutboundEncryptor::OutboundEncryptor(OutboundFrameBuffers frameBuffers)
  : microphone_(ReservedFrameBytes(frameBuffers, kAudioFrameBytesMax))
  , screenAudio_(ReservedFrameBytes(frameBuffers, kAudioFrameBytesMax))
  , cameraVideo_(ReservedFrameBytes(frameBuffers, kVideoFrameBytesMax))
  , screenVideo_(ReservedFrameBytes(frameBuffers, kVideoFrameBytesMax))
{
}

bool OutboundEncryptor::SetFluxerKeyRatchet(
  std::unique_ptr<::discord::dave::IKeyRatchet> keyRatchet)
{
    if (!keyRatchet) {
        return false;
    }
    std::lock_guard<std::mutex> controlLock(controlMutex_);
    StagedBank staged{};
    if (!StageCryptorBank(*keyRatchet, staged)) {
        return false;
    }
    if (FirstKeyDigestMatches(staged)) {
        return false;
    }
    PublishCryptorBank(std::move(staged));
    return true;
}

bool OutboundEncryptor::StageCryptorBank(::discord::dave::IKeyRatchet& keyRatchet,
                                         StagedBank& staged)
{
    for (size_t generation = 0; generation < kOutboundGenerationCount; ++generation) {
        auto key = keyRatchet.GetKey(static_cast<::discord::dave::KeyGeneration>(generation));
        if (key.size() != ::discord::dave::kAesGcm256KeyBytes) {
            return false;
        }
        if (generation == 0) {
            unsigned int digestSize = 0;
            auto digested = EVP_Digest(key.data(),
                                       ::discord::dave::kAesGcm256KeyBytes,
                                       staged.firstKeyDigest.data(),
                                       &digestSize,
                                       EVP_sha256(),
                                       nullptr);
            if (digested != 1) {
                return false;
            }
            if (digestSize != staged.firstKeyDigest.size()) {
                return false;
            }
        }
        staged.microphone[generation] = ::discord::dave::CreateCryptor(key);
        staged.screenAudio[generation] = ::discord::dave::CreateCryptor(key);
        staged.cameraVideo[generation] = ::discord::dave::CreateCryptor(key);
        staged.screenVideo[generation] = ::discord::dave::CreateCryptor(key);
        if (!staged.microphone[generation]) {
            return false;
        }
        if (!staged.screenAudio[generation]) {
            return false;
        }
        if (!staged.cameraVideo[generation]) {
            return false;
        }
        if (!staged.screenVideo[generation]) {
            return false;
        }
    }
    return true;
}

bool OutboundEncryptor::FirstKeyDigestMatches(const StagedBank& staged) const
{
    if (!activeFirstKeyDigestSet_) {
        return false;
    }
    return CRYPTO_memcmp(staged.firstKeyDigest.data(),
                         activeFirstKeyDigest_.data(),
                         activeFirstKeyDigest_.size()) == 0;
}

void OutboundEncryptor::PublishCryptorBank(StagedBank staged)
{
    std::scoped_lock laneLocks(
      microphone_.gate, screenAudio_.gate, cameraVideo_.gate, screenVideo_.gate);
    std::lock_guard<std::mutex> nonceLock(nonceMutex_);
    bankReady_.store(false, std::memory_order_release);
    microphone_.cryptors.swap(staged.microphone);
    screenAudio_.cryptors.swap(staged.screenAudio);
    cameraVideo_.cryptors.swap(staged.cameraVideo);
    screenVideo_.cryptors.swap(staged.screenVideo);
    activeFirstKeyDigest_ = staged.firstKeyDigest;
    activeFirstKeyDigestSet_ = true;
    nextNonce_ = 0;
    bankReady_.store(true, std::memory_order_release);
}

OutboundEncryptResult OutboundEncryptor::EncryptLane(OutboundLane lane,
                                                      Codec codec,
                                                      uint32_t ssrc,
                                                      ArrayView<const uint8_t> frame,
                                                      ArrayView<uint8_t> encryptedFrame,
                                                      size_t* bytesWritten)
{
    if (bytesWritten == nullptr) {
        return OutboundEncryptResult::EncryptionFailure;
    }
    *bytesWritten = 0;
    if (ssrc == 0) {
        return OutboundEncryptResult::EncryptionFailure;
    }
    if (!LaneAccepts(lane, codec, frame.size())) {
        return OutboundEncryptResult::EncryptionFailure;
    }
    auto& state = StateForLane(lane);
    std::unique_lock<std::mutex> laneLock(state.gate, std::try_to_lock);
    if (!laneLock.owns_lock()) {
        return OutboundEncryptResult::Busy;
    }
    return EncryptLocked(state, codec, frame, encryptedFrame, bytesWritten);
}

OutboundEncryptResult OutboundEncryptor::EncryptLocked(LaneState& state,
                                                        Codec codec,
                                                        ArrayView<const uint8_t> frame,
                                                        ArrayView<uint8_t> encryptedFrame,
                                                        size_t* bytesWritten)
{
    auto started = std::chrono::steady_clock::now();
    if (!bankReady_.load(std::memory_order_acquire)) {
        SaturatingIncrement(state.stats.encryptMissingKeyCount);
        SettleStats(state, started, OutboundEncryptResult::MissingKeyRatchet);
        return OutboundEncryptResult::MissingKeyRatchet;
    }
    PreparedFrame prepared{};
    auto result = PrepareFrameEncryption(state, codec, frame, encryptedFrame, prepared);
    if (result == OutboundEncryptResult::Success) {
        result = EncryptAttempts(state, prepared, encryptedFrame, bytesWritten);
    }
    SettleStats(state, started, result);
    return result;
}

OutboundEncryptResult OutboundEncryptor::PrepareFrameEncryption(
  LaneState& state,
  Codec codec,
  ArrayView<const uint8_t> frame,
  ArrayView<uint8_t> encryptedFrame,
  PreparedFrame& prepared)
{
    if (!state.frameProcessor.ProcessFrame(frame, codec)) {
        return OutboundEncryptResult::EncryptionFailure;
    }
    const auto& authenticated = state.frameProcessor.GetUnencryptedBytes();
    const auto& plaintext = state.frameProcessor.GetEncryptedBytes();
    uint8_t rangesSize = 0;
    if (!CalculateRangesSize(state.frameProcessor.GetUnencryptedRanges(), rangesSize)) {
        return OutboundEncryptResult::EncryptionFailure;
    }
    if (plaintext.size() > std::numeric_limits<size_t>::max() - authenticated.size()) {
        return OutboundEncryptResult::EncryptionFailure;
    }
    auto frameSize = plaintext.size() + authenticated.size();
    if (frameSize > std::numeric_limits<size_t>::max() - kMaximumFrameOverhead) {
        return OutboundEncryptResult::EncryptionFailure;
    }
    if (frameSize + kMaximumFrameOverhead > encryptedFrame.size()) {
        return OutboundEncryptResult::EncryptionFailure;
    }
    prepared = PreparedFrame{frameSize, rangesSize};
    return OutboundEncryptResult::Success;
}

OutboundEncryptResult OutboundEncryptor::EncryptAttempts(LaneState& state,
                                                          const PreparedFrame& prepared,
                                                          ArrayView<uint8_t> encryptedFrame,
                                                          size_t* bytesWritten)
{
    for (uint64_t attempt = 1; attempt <= kMaxCiphertextValidationAttempts; ++attempt) {
        ReservedNonce reserved{};
        if (!ReserveNonce(reserved)) {
            return OutboundEncryptResult::GenerationWindowExhausted;
        }
        auto* cryptor = state.cryptors[reserved.generation].get();
        if (cryptor == nullptr) {
            SaturatingIncrement(state.stats.encryptMissingKeyCount);
            return OutboundEncryptResult::MissingCryptor;
        }
        auto result = EncryptAttempt(
          state, *cryptor, reserved.nonce, prepared, encryptedFrame, bytesWritten, attempt);
        if (result == OutboundEncryptResult::Success) {
            return result;
        }
        if (result != OutboundEncryptResult::TooManyAttempts) {
            return result;
        }
    }
    return OutboundEncryptResult::TooManyAttempts;
}

OutboundEncryptResult OutboundEncryptor::EncryptAttempt(
  LaneState& state,
  ICryptor& cryptor,
  TruncatedSyncNonce nonce,
  const PreparedFrame& prepared,
  ArrayView<uint8_t> encryptedFrame,
  size_t* bytesWritten,
  uint64_t attempt)
{
    auto& processor = state.frameProcessor;
    const auto& authenticated = processor.GetUnencryptedBytes();
    const auto& plaintext = processor.GetEncryptedBytes();
    auto& ciphertext = processor.GetCiphertextBytes();
    auto tag = MakeArrayView(
      encryptedFrame.data() + prepared.frameSize, ::discord::dave::kAesGcmTagBytes);
    std::array<uint8_t, ::discord::dave::kAesGcmNonceBytes> nonceBytes{};
    memcpy(nonceBytes.data() + ::discord::dave::kAesGcmTruncatedSyncNonceOffset,
           &nonce,
           ::discord::dave::kAesGcmTruncatedSyncNonceBytes);
    bool encrypted = cryptor.Encrypt(MakeArrayView(ciphertext),
                                     MakeArrayView(plaintext.data(), plaintext.size()),
                                     MakeArrayView<const uint8_t>(nonceBytes.data(), nonceBytes.size()),
                                     MakeArrayView(authenticated.data(), authenticated.size()),
                                     tag);
    SaturatingIncrement(state.stats.encryptAttempts);
    state.stats.encryptMaxAttempts = std::max(state.stats.encryptMaxAttempts, attempt);
    if (!encrypted) {
        return OutboundEncryptResult::EncryptionFailure;
    }
    size_t encryptedFrameBytes = 0;
    auto result =
      WriteFrameMetadata(processor, prepared, encryptedFrame, nonce, encryptedFrameBytes);
    if (result != OutboundEncryptResult::Success) {
        return result;
    }
    auto completed = MakeArrayView(encryptedFrame.data(), encryptedFrameBytes);
    if (!::discord::dave::codec_utils::ValidateEncryptedFrame(processor, completed)) {
        return OutboundEncryptResult::TooManyAttempts;
    }
    *bytesWritten = encryptedFrameBytes;
    return OutboundEncryptResult::Success;
}

OutboundEncryptResult OutboundEncryptor::WriteFrameMetadata(
  OutboundFrameProcessor& frameProcessor,
  const PreparedFrame& prepared,
  ArrayView<uint8_t> encryptedFrame,
  TruncatedSyncNonce nonce,
  size_t& encryptedFrameBytes)
{
    auto reconstructedSize = frameProcessor.ReconstructFrame(encryptedFrame);
    if (reconstructedSize != prepared.frameSize) {
        return OutboundEncryptResult::EncryptionFailure;
    }
    auto nonceSize = ::discord::dave::Leb128Size(nonce);
    if (nonceSize > ::discord::dave::kTruncatedNonceLeb128BytesMax) {
        return OutboundEncryptResult::EncryptionFailure;
    }
    if (nonceSize >
        ::discord::dave::kTransformPaddingBytes - prepared.unencryptedRangesSize) {
        return OutboundEncryptResult::EncryptionFailure;
    }
    auto tagEnd = encryptedFrame.data() + prepared.frameSize +
      ::discord::dave::kAesGcmTagBytes;
    auto nonceBuffer = MakeArrayView(tagEnd, nonceSize);
    auto rangesBuffer =
      MakeArrayView(nonceBuffer.end(), prepared.unencryptedRangesSize);
    auto sizeBuffer =
      MakeArrayView(rangesBuffer.end(), sizeof(::discord::dave::SupplementalBytesSize));
    auto markerBuffer =
      MakeArrayView(sizeBuffer.end(), sizeof(::discord::dave::MagicMarker));
    if (::discord::dave::WriteLeb128(nonce, nonceBuffer.begin()) != nonceSize) {
        return OutboundEncryptResult::EncryptionFailure;
    }
    auto rangesWritten = ::discord::dave::SerializeUnencryptedRanges(
      frameProcessor.GetUnencryptedRanges(), rangesBuffer.begin(), rangesBuffer.size());
    if (rangesWritten != prepared.unencryptedRangesSize) {
        return OutboundEncryptResult::EncryptionFailure;
    }
    auto supplementalSize = static_cast<::discord::dave::SupplementalBytesSize>(
      ::discord::dave::kSupplementalBytes + nonceSize + prepared.unencryptedRangesSize);
    memcpy(sizeBuffer.data(), &supplementalSize, sizeof(supplementalSize));
    memcpy(markerBuffer.data(), &::discord::dave::kMarkerBytes, sizeof(::discord::dave::MagicMarker));
    encryptedFrameBytes = reconstructedSize + ::discord::dave::kAesGcmTagBytes +
      nonceSize + prepared.unencryptedRangesSize + sizeof(supplementalSize) +
      sizeof(::discord::dave::MagicMarker);
    return OutboundEncryptResult::Success;
}

bool OutboundEncryptor::CalculateRangesSize(const OutboundRanges& ranges,
                                            uint8_t& rangesSize) const
{
    size_t checkedSize = 0;
    for (const auto& range : ranges) {
        auto offsetBytes = ::discord::dave::Leb128Size(range.offset);
        auto sizeBytes = ::discord::dave::Leb128Size(range.size);
        if (offsetBytes > ::discord::dave::kUnencryptedRangesBytesMax) {
            return false;
        }
        if (sizeBytes > ::discord::dave::kUnencryptedRangesBytesMax - offsetBytes) {
            return false;
        }
        auto rangeBytes = offsetBytes + sizeBytes;
        if (checkedSize > ::discord::dave::kUnencryptedRangesBytesMax - rangeBytes) {
            return false;
        }
        checkedSize += rangeBytes;
    }
    rangesSize = static_cast<uint8_t>(checkedSize);
    return true;
}

bool OutboundEncryptor::ReserveNonce(ReservedNonce& reserved)
{
    std::lock_guard<std::mutex> nonceLock(nonceMutex_);
    if (nextNonce_ >= kNonceBudget) {
        return false;
    }
    reserved.nonce = static_cast<TruncatedSyncNonce>(nextNonce_);
    reserved.generation = static_cast<size_t>(nextNonce_ >>
                                              ::discord::dave::kRatchetGenerationShiftBits);
    ++nextNonce_;
    return true;
}

bool OutboundEncryptor::LaneAccepts(OutboundLane lane, Codec codec, size_t frameSize)
{
    if (frameSize == 0) {
        return false;
    }
    switch (lane) {
    case OutboundLane::Microphone:
    case OutboundLane::ScreenAudio:
        if (codec != Codec::Opus) {
            return false;
        }
        return frameSize <= kAudioFrameBytesMax;
    case OutboundLane::CameraVideo:
    case OutboundLane::ScreenVideo:
        switch (codec) {
        case Codec::VP8:
        case Codec::VP9:
        case Codec::H264:
        case Codec::H265:
        case Codec::AV1:
            return frameSize <= kVideoFrameBytesMax;
        default:
            return false;
        }
    }
    return false;
}

OutboundEncryptor::LaneState& OutboundEncryptor::StateForLane(OutboundLane lane)
{
    switch (lane) {
    case OutboundLane::Microphone:
        return microphone_;
    case OutboundLane::ScreenAudio:
        return screenAudio_;
    case OutboundLane::CameraVideo:
        return cameraVideo_;
    case OutboundLane::ScreenVideo:
        return screenVideo_;
    }
    std::abort();
}

void OutboundEncryptor::SettleStats(LaneState& state,
                                    TimePoint started,
                                    OutboundEncryptResult result)
{
    auto elapsed = std::chrono::duration_cast<std::chrono::microseconds>(
                     std::chrono::steady_clock::now() - started)
                     .count();
    uint64_t duration = 0;
    if (elapsed > 0) {
        duration = static_cast<uint64_t>(elapsed);
    }
    SaturatingAdd(state.stats.encryptDuration, duration);
    if (result == OutboundEncryptResult::Success) {
        SaturatingIncrement(state.stats.encryptSuccessCount);
        return;
    }
    SaturatingIncrement(state.stats.encryptFailureCount);
}

EncryptorStats OutboundEncryptor::SnapshotStats(const LaneState& state)
{
    std::lock_guard<std::mutex> laneLock(state.gate);
    return state.stats;
}

EncryptorStats OutboundEncryptor::AddStats(EncryptorStats first,
                                           const EncryptorStats& second)
{
    SaturatingAdd(first.passthroughCount, second.passthroughCount);
    SaturatingAdd(first.encryptSuccessCount, second.encryptSuccessCount);
    SaturatingAdd(first.encryptFailureCount, second.encryptFailureCount);
    SaturatingAdd(first.encryptDuration, second.encryptDuration);
    SaturatingAdd(first.encryptAttempts, second.encryptAttempts);
    first.encryptMaxAttempts = std::max(first.encryptMaxAttempts, second.encryptMaxAttempts);
    SaturatingAdd(first.encryptMissingKeyCount, second.encryptMissingKeyCount);
    return first;
}

size_t OutboundEncryptor::GetMaxCiphertextByteSize(MediaType mediaType, size_t frameSize)
{
    if (mediaType != MediaType::Audio) {
        if (mediaType != MediaType::Video) {
            return 0;
        }
    }
    if (frameSize == 0) {
        return 0;
    }
    if (frameSize > std::numeric_limits<size_t>::max() - kMaximumFrameOverhead) {
        return 0;
    }
    return frameSize + kMaximumFrameOverhead;
}

EncryptorStats OutboundEncryptor::GetStats(MediaType mediaType) const
{
    if (mediaType == MediaType::Audio) {
        return AddStats(SnapshotStats(microphone_), SnapshotStats(screenAudio_));
    }
    if (mediaType == MediaType::Video) {
        return AddStats(SnapshotStats(cameraVideo_), SnapshotStats(screenVideo_));
    }
    return {};
}

}
}
