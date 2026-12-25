#include "decryptor.h"

#include <cstring>

#include <bytes/bytes.h>
#include <dave/logger.h>

#include "common.h"
#include "utils/leb128.h"
#include "utils/scope_exit.h"

using namespace std::chrono_literals;

namespace discord {
namespace dave {

constexpr auto kStatsInterval = 10s;

std::unique_ptr<IDecryptor> CreateDecryptor()
{
    return std::make_unique<Decryptor>();
}

void Decryptor::TransitionToKeyRatchet(std::unique_ptr<IKeyRatchet> keyRatchet,
                                       Duration transitionExpiry)
{
    assert(cryptorManagers_.size() <= kCryptorManagersMax);
    DISCORD_LOG(LS_INFO) << "Transitioning to new key ratchet: " << keyRatchet.get()
                         << ", expiry: " << transitionExpiry.count();

    CleanupExpiredCryptorManagers();
    UpdateCryptorManagerExpiry(transitionExpiry);

    if (keyRatchet) {
        if (cryptorManagers_.size() == kCryptorManagersMax) {
            DISCORD_LOG(LS_INFO) << "Removing oldest cryptor manager at transition capacity.";
            cryptorManagers_.pop_front();
        }
        cryptorManagers_.emplace_back(clock_, std::move(keyRatchet));
        assert(cryptorManagers_.size() <= kCryptorManagersMax);
    }
}

void Decryptor::TransitionToPassthroughMode(bool passthroughMode, Duration transitionExpiry)
{
    if (passthroughMode) {
        allowPassThroughUntil_ = TimePoint::max();
    }
    else {
        auto maxExpiry = clock_.Now() + transitionExpiry;
        allowPassThroughUntil_ = std::min(allowPassThroughUntil_, maxExpiry);
    }
}

Decryptor::ResultCode Decryptor::Decrypt(MediaType mediaType,
                                         ArrayView<const uint8_t> encryptedFrame,
                                         ArrayView<uint8_t> frame,
                                         size_t* bytesWritten)
{
    if (mediaType != Audio && mediaType != Video) {
        DISCORD_LOG(LS_WARNING) << "Decrypt failed, invalid media type: "
                                << static_cast<int>(mediaType);
        *bytesWritten = 0;
        return ResultCode::DecryptionFailure;
    }
    auto& stats = stats_[mediaType];

    auto start = clock_.Now();

    auto localFrame = GetOrCreateFrameProcessor();
    ScopeExit cleanup([&] { ReturnFrameProcessor(std::move(localFrame)); });

    if (mediaType == Audio && encryptedFrame.size() == kOpusSilencePacket.size() &&
        memcmp(encryptedFrame.data(), kOpusSilencePacket.data(), kOpusSilencePacket.size()) == 0) {
        DISCORD_LOG(LS_VERBOSE) << "Decrypt skipping silence of size: " << encryptedFrame.size();
        auto copySize = std::min(frame.size(), encryptedFrame.size());
        if (encryptedFrame.data() != frame.data()) {
            memcpy(frame.data(), encryptedFrame.data(), copySize);
        }
        *bytesWritten = copySize;
        return ResultCode::Success;
    }

    CleanupExpiredCryptorManagers();

    localFrame->ParseFrame(encryptedFrame);

    bool canUsePassThrough = allowPassThroughUntil_ > start;
    if (!localFrame->IsEncrypted() && canUsePassThrough) {
        auto copySize = std::min(frame.size(), encryptedFrame.size());
        if (encryptedFrame.data() != frame.data()) {
            memcpy(frame.data(), encryptedFrame.data(), copySize);
        }
        stats_[mediaType].passthroughCount++;
        *bytesWritten = copySize;
        return ResultCode::Success;
    }

    if (!localFrame->IsEncrypted()) {
        DISCORD_LOG(LS_INFO)
          << "Decrypt failed, frame is not encrypted and pass through is disabled";
        stats_[mediaType].decryptFailureCount++;
        *bytesWritten = 0;
        return ResultCode::DecryptionFailure;
    }
    if (localFrame->Size() > frame.size()) {
        DISCORD_LOG(LS_WARNING) << "Decrypt failed, plaintext output is undersized";
        stats.decryptFailureCount++;
        *bytesWritten = 0;
        return ResultCode::DecryptionFailure;
    }

    auto result = ResultCode::MissingKeyRatchet;
    for (auto it = cryptorManagers_.rbegin(); it != cryptorManagers_.rend(); ++it) {
        auto& cryptorManager = *it;
        result = DecryptImpl(cryptorManager, mediaType, *localFrame, frame);
        if (result == ResultCode::Success) {
            break;
        }
    }

    size_t reconstructedFrameSize = 0;
    if (result == ResultCode::Success) {
        reconstructedFrameSize = localFrame->ReconstructFrame(frame);
        if (reconstructedFrameSize != localFrame->Size()) {
            reconstructedFrameSize = 0;
            result = ResultCode::DecryptionFailure;
        }
    }
    if (result == ResultCode::Success) {
        stats.decryptSuccessCount++;
    }
    else {
        stats.decryptFailureCount++;
        DISCORD_LOG(LS_WARNING) << "Decrypt failed, no valid cryptor found, type: "
                                << (mediaType ? "video" : "audio")
                                << ", encrypted frame size: " << encryptedFrame.size()
                                << ", plaintext frame size: " << frame.size()
                                << ", number of cryptor managers: " << cryptorManagers_.size()
                                << ", pass through enabled: " << (canUsePassThrough ? "yes" : "no");

        if (result == ResultCode::InvalidNonce) {
            stats.decryptInvalidNonceCount++;
        }
        else if (result == ResultCode::MissingKeyRatchet) {
            stats.decryptMissingKeyCount++;
        }
    }

    auto end = clock_.Now();
    if (end > lastStatsTime_ + kStatsInterval) {
        lastStatsTime_ = end;
        DISCORD_LOG(LS_INFO) << "Decrypted audio: " << stats_[Audio].decryptSuccessCount
                             << ", video: " << stats_[Video].decryptSuccessCount
                             << ". Failed audio: " << stats_[Audio].decryptFailureCount
                             << ", video: " << stats_[Video].decryptFailureCount;
    }
    stats.decryptDuration +=
      std::chrono::duration_cast<std::chrono::microseconds>(end - start).count();

    *bytesWritten = reconstructedFrameSize;
    return result;
}

Decryptor::ResultCode Decryptor::DecryptImpl(CryptorManager& cryptorManager,
                                             MediaType mediaType,
                                             InboundFrameProcessor& encryptedFrame,
                                             ArrayView<uint8_t> frame)
{
    auto tag = encryptedFrame.GetTag();
    auto truncatedNonce = encryptedFrame.GetTruncatedNonce();

    auto authenticatedData = encryptedFrame.GetAuthenticatedData();
    auto ciphertext = encryptedFrame.GetCiphertext();
    if (ciphertext.size() > frame.size()) {
        return ResultCode::DecryptionFailure;
    }
    auto plaintext = MakeArrayView(frame.data(), ciphertext.size());

    auto nonceBuffer = std::array<uint8_t, kAesGcmNonceBytes>();
    memcpy(nonceBuffer.data() + kAesGcmTruncatedSyncNonceOffset,
           &truncatedNonce,
           kAesGcmTruncatedSyncNonceBytes);

    auto nonceBufferView = MakeArrayView<const uint8_t>(nonceBuffer.data(), nonceBuffer.size());

    auto generation =
      cryptorManager.ComputeWrappedGeneration(truncatedNonce >> kRatchetGenerationShiftBits);

    if (!cryptorManager.CanProcessNonce(generation, truncatedNonce)) {
        DISCORD_LOG(LS_INFO) << "Decrypt failed, cannot process nonce: " << truncatedNonce;
        return ResultCode::InvalidNonce;
    }

    ICryptor* cryptor = cryptorManager.GetCryptor(generation);

    if (!cryptor) {
        DISCORD_LOG(LS_INFO) << "Decrypt failed, no cryptor found for generation: " << generation;
        return ResultCode::MissingCryptor;
    }

    bool success = cryptor->Decrypt(plaintext, ciphertext, tag, nonceBufferView, authenticatedData);
    stats_[mediaType].decryptAttempts++;

    if (success) {
        cryptorManager.ReportCryptorSuccess(generation, truncatedNonce);
    }

    return success ? ResultCode::Success : ResultCode::DecryptionFailure;
}

size_t Decryptor::GetMaxPlaintextByteSize([[maybe_unused]] MediaType mediaType,
                                          size_t encryptedFrameSize)
{
    return encryptedFrameSize;
}

void Decryptor::UpdateCryptorManagerExpiry(Duration expiry)
{
    auto maxExpiryTime = clock_.Now() + expiry;
    for (auto& cryptorManager : cryptorManagers_) {
        cryptorManager.UpdateExpiry(maxExpiryTime);
    }
}

void Decryptor::CleanupExpiredCryptorManagers()
{
    while (!cryptorManagers_.empty() && cryptorManagers_.front().IsExpired()) {
        DISCORD_LOG(LS_INFO) << "Removing expired cryptor manager.";
        cryptorManagers_.pop_front();
    }
}

std::unique_ptr<InboundFrameProcessor> Decryptor::GetOrCreateFrameProcessor()
{
    std::lock_guard<std::mutex> lock(frameProcessorsMutex_);
    if (frameProcessors_.empty()) {
        return std::make_unique<InboundFrameProcessor>();
    }
    auto frameProcessor = std::move(frameProcessors_.back());
    frameProcessors_.pop_back();
    return frameProcessor;
}

void Decryptor::ReturnFrameProcessor(std::unique_ptr<InboundFrameProcessor> frameProcessor)
{
    std::lock_guard<std::mutex> lock(frameProcessorsMutex_);
    frameProcessors_.push_back(std::move(frameProcessor));
}

}
}
