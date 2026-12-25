#include "encryptor.h"

#include <algorithm>
#include <cstring>
#include <limits>

#include <bytes/bytes.h>
#include <dave/array_view.h>
#include <dave/logger.h>

#include "codec_utils.h"
#include "common.h"
#include "cryptor_manager.h"
#include "utils/leb128.h"
#include "utils/scope_exit.h"

using namespace std::chrono_literals;

namespace discord {
namespace dave {

constexpr auto kStatsInterval = 10s;

std::unique_ptr<IEncryptor> CreateEncryptor()
{
    return std::make_unique<Encryptor>();
}

void Encryptor::SetKeyRatchet(std::unique_ptr<IKeyRatchet> keyRatchet)
{
    std::lock_guard<std::mutex> lock(keyGenMutex_);
    keyRatchet_ = std::move(keyRatchet);
    cryptor_ = nullptr;
    currentKeyGeneration_ = 0;
    truncatedNonce_ = 0;
}

void Encryptor::SetPassthroughMode(bool passthroughMode)
{
    passthroughMode_ = passthroughMode;
    UpdateCurrentProtocolVersion(passthroughMode ? 0 : MaxSupportedProtocolVersion());
}

Encryptor::ResultCode Encryptor::Encrypt(MediaType mediaType,
                                         uint32_t ssrc,
                                         ArrayView<const uint8_t> frame,
                                         ArrayView<uint8_t> encryptedFrame,
                                         size_t* bytesWritten)
{
    if (mediaType != Audio && mediaType != Video) {
        DISCORD_LOG(LS_WARNING) << "Encrypt failed, invalid media type: "
                                << static_cast<int>(mediaType);
        return ResultCode::EncryptionFailure;
    }
    auto& stats = stats_[mediaType];

    if (passthroughMode_) {
        auto copySize = std::min(encryptedFrame.size(), frame.size());
        memcpy(encryptedFrame.data(), frame.data(), copySize);
        *bytesWritten = copySize;
        stats.passthroughCount++;
        return ResultCode::Success;
    }

    {
        std::lock_guard<std::mutex> lock(keyGenMutex_);
        if (!keyRatchet_) {
            stats.encryptFailureCount++;
            stats.encryptMissingKeyCount++;
            return ResultCode::MissingKeyRatchet;
        }
    }

    auto start = std::chrono::steady_clock::now();
    auto result = ResultCode::Success;

    auto codec = CodecForSsrc(ssrc);

    auto frameProcessor = GetOrCreateFrameProcessor();
    ScopeExit cleanup([&] { ReturnFrameProcessor(std::move(frameProcessor)); });

    if (!frameProcessor->ProcessFrame(frame, codec)) {
        stats.encryptFailureCount++;
        return ResultCode::EncryptionFailure;
    }

    const auto& unencryptedBytes = frameProcessor->GetUnencryptedBytes();
    const auto& encryptedBytes = frameProcessor->GetEncryptedBytes();
    auto& ciphertextBytes = frameProcessor->GetCiphertextBytes();

    const auto& unencryptedRanges = frameProcessor->GetUnencryptedRanges();
    auto unencryptedRangesSize = UnencryptedRangesSize(unencryptedRanges);

    auto additionalData = MakeArrayView(unencryptedBytes.data(), unencryptedBytes.size());
    auto plaintextBuffer = MakeArrayView(encryptedBytes.data(), encryptedBytes.size());
    auto ciphertextBuffer = MakeArrayView(ciphertextBytes.data(), ciphertextBytes.size());

    auto frameSize = encryptedBytes.size() + unencryptedBytes.size();
    auto tagBuffer = MakeArrayView(encryptedFrame.data() + frameSize, kAesGcmTagBytes);

    auto nonceBuffer = std::array<uint8_t, kAesGcmNonceBytes>();
    auto nonceBufferView = MakeArrayView<const uint8_t>(nonceBuffer.data(), nonceBuffer.size());

    constexpr auto MAX_CIPHERTEXT_VALIDATION_RETRIES = 10;


    for (auto attempt = 1; attempt <= MAX_CIPHERTEXT_VALIDATION_RETRIES; ++attempt) {
        auto [cryptor, truncatedNonce] = GetNextCryptorAndNonce();

        if (!cryptor) {
            stats.encryptMissingKeyCount++;
            result = ResultCode::MissingCryptor;
            break;
        }

        memcpy(nonceBuffer.data() + kAesGcmTruncatedSyncNonceOffset,
               &truncatedNonce,
               kAesGcmTruncatedSyncNonceBytes);

        bool success = cryptor->Encrypt(
          ciphertextBuffer, plaintextBuffer, nonceBufferView, additionalData, tagBuffer);

        stats.encryptAttempts++;
        stats.encryptMaxAttempts = std::max(stats.encryptMaxAttempts, (uint64_t)attempt);

        if (!success) {
            assert(false && "Failed to encrypt frame");
            result = ResultCode::EncryptionFailure;
            break;
        }

        auto reconstructedFrameSize = frameProcessor->ReconstructFrame(encryptedFrame);
        assert(reconstructedFrameSize == frameSize && "Failed to reconstruct frame");

        auto nonceSize = Leb128Size(truncatedNonce);

        auto truncatedNonceBuffer = MakeArrayView(tagBuffer.end(), nonceSize);
        auto unencryptedRangesBuffer =
          MakeArrayView(truncatedNonceBuffer.end(), unencryptedRangesSize);
        auto supplementalBytesBuffer =
          MakeArrayView(unencryptedRangesBuffer.end(), sizeof(SupplementalBytesSize));
        auto markerBytesBuffer = MakeArrayView(supplementalBytesBuffer.end(), sizeof(MagicMarker));

        auto res = WriteLeb128(truncatedNonce, truncatedNonceBuffer.begin());
        if (res != nonceSize) {
            assert(false && "Failed to write truncated nonce");
            result = ResultCode::EncryptionFailure;
            break;
        }

        res = SerializeUnencryptedRanges(
          unencryptedRanges, unencryptedRangesBuffer.begin(), unencryptedRangesBuffer.size());
        if (res != unencryptedRangesSize) {
            assert(false && "Failed to write unencrypted ranges");
            result = ResultCode::EncryptionFailure;
            break;
        }

        uint64_t supplementalBytesLarge = kSupplementalBytes + nonceSize + unencryptedRangesSize;

        if (supplementalBytesLarge > std::numeric_limits<SupplementalBytesSize>::max()) {
            assert(false && "Supplemental bytes size too large");
            result = ResultCode::EncryptionFailure;
            break;
        }

        SupplementalBytesSize supplementalBytes =
          static_cast<SupplementalBytesSize>(supplementalBytesLarge);
        memcpy(supplementalBytesBuffer.data(), &supplementalBytes, sizeof(SupplementalBytesSize));

        memcpy(markerBytesBuffer.data(), &kMarkerBytes, sizeof(MagicMarker));

        auto encryptedFrameBytes = reconstructedFrameSize + kAesGcmTagBytes +
          nonceSize + unencryptedRangesSize + sizeof(SupplementalBytesSize) + sizeof(MagicMarker);

        if (codec_utils::ValidateEncryptedFrame(
              *frameProcessor, MakeArrayView(encryptedFrame.data(), encryptedFrameBytes))) {
            *bytesWritten = encryptedFrameBytes;
            break;
        }
        else if (attempt >= MAX_CIPHERTEXT_VALIDATION_RETRIES) {
            assert(false && "Failed to validate encrypted section for codec");
            result = ResultCode::TooManyAttempts;
            break;
        }
    }

    auto now = std::chrono::steady_clock::now();
    stats.encryptDuration +=
      std::chrono::duration_cast<std::chrono::microseconds>(now - start).count();
    if (result == ResultCode::Success) {
        stats.encryptSuccessCount++;
    }
    else {
        stats.encryptFailureCount++;
    }

    if (now > lastStatsTime_ + kStatsInterval) {
        lastStatsTime_ = now;
        DISCORD_LOG(LS_INFO) << "Encrypted audio: " << stats_[Audio].encryptSuccessCount
                             << ", video: " << stats_[Video].encryptSuccessCount
                             << ". Failed audio: " << stats_[Audio].encryptFailureCount
                             << ", video: " << stats_[Video].encryptFailureCount;
        DISCORD_LOG(LS_INFO) << "Last encrypted frame, type: "
                             << (mediaType == Audio ? "audio" : "video") << ", ssrc: " << ssrc
                             << ", size: " << frame.size();
    }

    return result;
}

size_t Encryptor::GetMaxCiphertextByteSize([[maybe_unused]] MediaType mediaType, size_t frameSize)
{
    return frameSize + kSupplementalBytes + kTransformPaddingBytes;
}

void Encryptor::AssignSsrcToCodec(uint32_t ssrc, Codec codecType)
{
    assert(ssrcCodecPairCount_ <= kSsrcCodecPairsMax);
    auto pairsEnd = ssrcCodecPairs_.begin() + ssrcCodecPairCount_;
    auto existingCodecIt = std::find_if(
      ssrcCodecPairs_.begin(), pairsEnd, [ssrc](const SsrcCodecPair& pair) {
          return pair.first == ssrc;
      });

    if (existingCodecIt != pairsEnd) {
        existingCodecIt->second = codecType;
        return;
    }
    if (ssrcCodecPairCount_ < kSsrcCodecPairsMax) {
        ssrcCodecPairs_[ssrcCodecPairCount_] = {ssrc, codecType};
        ++ssrcCodecPairCount_;
        assert(ssrcCodecPairCount_ <= kSsrcCodecPairsMax);
        return;
    }
    assert(ssrcCodecReplacementIndex_ < kSsrcCodecPairsMax);
    ssrcCodecPairs_[ssrcCodecReplacementIndex_] = {ssrc, codecType};
    ssrcCodecReplacementIndex_ = (ssrcCodecReplacementIndex_ + 1) % kSsrcCodecPairsMax;
    assert(ssrcCodecReplacementIndex_ < kSsrcCodecPairsMax);
}

Codec Encryptor::CodecForSsrc(uint32_t ssrc)
{
    assert(ssrcCodecPairCount_ <= kSsrcCodecPairsMax);
    auto pairsEnd = ssrcCodecPairs_.begin() + ssrcCodecPairCount_;
    auto existingCodecIt = std::find_if(
      ssrcCodecPairs_.begin(), pairsEnd, [ssrc](const SsrcCodecPair& pair) {
          return pair.first == ssrc;
      });

    if (existingCodecIt != pairsEnd) {
        return existingCodecIt->second;
    }
    else {
        return Codec::Unknown;
    }
}

std::unique_ptr<OutboundFrameProcessor> Encryptor::GetOrCreateFrameProcessor()
{
    std::lock_guard<std::mutex> lock(frameProcessorsMutex_);
    if (frameProcessors_.empty()) {
        return std::make_unique<OutboundFrameProcessor>();
    }
    auto frameProcessor = std::move(frameProcessors_.back());
    frameProcessors_.pop_back();
    return frameProcessor;
}

void Encryptor::ReturnFrameProcessor(std::unique_ptr<OutboundFrameProcessor> frameProcessor)
{
    std::lock_guard<std::mutex> lock(frameProcessorsMutex_);
    frameProcessors_.push_back(std::move(frameProcessor));
}

Encryptor::CryptorAndNonce Encryptor::GetNextCryptorAndNonce()
{
    std::lock_guard<std::mutex> lock(keyGenMutex_);
    if (!keyRatchet_) {
        return {nullptr, 0};
    }

    auto generation = ComputeWrappedGeneration(currentKeyGeneration_,
                                               ++truncatedNonce_ >> kRatchetGenerationShiftBits);

    if (generation != currentKeyGeneration_ || !cryptor_) {
        currentKeyGeneration_ = generation;

        auto encryptionKey = keyRatchet_->GetKey(currentKeyGeneration_);
        cryptor_ = CreateCryptor(encryptionKey);
    }

    return {cryptor_, truncatedNonce_};
}

void Encryptor::UpdateCurrentProtocolVersion(ProtocolVersion version)
{
    if (version == currentProtocolVersion_) {
        return;
    }

    currentProtocolVersion_ = version;
    if (protocolVersionChangedCallback_) {
        protocolVersionChangedCallback_();
    }
}

}
}
