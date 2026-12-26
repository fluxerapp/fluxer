#include "frame_processors.h"

#include <cassert>
#include <cstring>
#include <limits>
#include <optional>

#include <dave/array_view.h>
#include <dave/logger.h>

#include "codec_utils.h"
#include "utils/leb128.h"

#if defined(_MSC_VER)
#include <intrin.h>
#endif

namespace discord {
namespace dave {

template <typename RangeCollection>
uint8_t SerializeRanges(const RangeCollection& unencryptedRanges,
                        uint8_t* buffer,
                        size_t bufferSize);

bool DeserializeCanonicalSize(const uint8_t*& readAt, const uint8_t* end, size_t& value)
{
    const auto* valueBuffer = readAt;
    const auto decodedValue = ReadLeb128(readAt, end);
    if (readAt == nullptr) {
        return false;
    }
    if (decodedValue > std::numeric_limits<size_t>::max()) {
        return false;
    }
    assert(valueBuffer <= readAt);
    assert(readAt <= end);
    const auto valueBytesSize = static_cast<size_t>(readAt - valueBuffer);
    if (valueBytesSize != Leb128Size(decodedValue)) {
        return false;
    }
    value = static_cast<size_t>(decodedValue);
    return true;
}

std::pair<bool, size_t> OverflowAdd(size_t a, size_t b)
{
    size_t res;
#if defined(_MSC_VER) && defined(_M_X64)
    bool didOverflow = _addcarry_u64(0, a, b, &res);
#elif defined(_MSC_VER) && defined(_M_IX86)
    bool didOverflow = _addcarry_u32(0, a, b, &res);
#elif defined(_MSC_VER)
    res = a + b;
    bool didOverflow = res < a;
#else
    bool didOverflow = __builtin_add_overflow(a, b, &res);
#endif
    return {didOverflow, res};
}

uint8_t UnencryptedRangesSize(const Ranges& unencryptedRanges)
{
    size_t size = 0;
    for (const auto& range : unencryptedRanges) {
        size += Leb128Size(range.offset);
        size += Leb128Size(range.size);
    }
    assert(size <= std::numeric_limits<uint8_t>::max() &&
           "Unencrypted ranges size exceeds 255 bytes");
    return static_cast<uint8_t>(size);
}

uint8_t UnencryptedRangesSize(const OutboundRanges& unencryptedRanges)
{
    size_t size = 0;
    for (const auto& range : unencryptedRanges) {
        size += Leb128Size(range.offset);
        size += Leb128Size(range.size);
    }
    assert(size <= std::numeric_limits<uint8_t>::max() &&
           "Unencrypted ranges size exceeds 255 bytes");
    return static_cast<uint8_t>(size);
}

uint8_t SerializeUnencryptedRanges(const Ranges& unencryptedRanges,
                                   uint8_t* buffer,
                                   size_t bufferSize)
{
    return SerializeRanges(unencryptedRanges, buffer, bufferSize);
}

uint8_t SerializeUnencryptedRanges(const OutboundRanges& unencryptedRanges,
                                   uint8_t* buffer,
                                   size_t bufferSize)
{
    return SerializeRanges(unencryptedRanges, buffer, bufferSize);
}

template <typename RangeCollection>
uint8_t SerializeRanges(const RangeCollection& unencryptedRanges,
                        uint8_t* buffer,
                        size_t bufferSize)
{
    auto writeAt = buffer;
    auto end = buffer + bufferSize;
    for (const auto& range : unencryptedRanges) {
        auto rangeSize = Leb128Size(range.offset) + Leb128Size(range.size);
        if (rangeSize > static_cast<size_t>(end - writeAt)) {
            assert(false && "Buffer is too small to serialize unencrypted ranges");
            break;
        }

        writeAt += WriteLeb128(range.offset, writeAt);
        writeAt += WriteLeb128(range.size, writeAt);
    }

    assert(writeAt >= buffer);
    return static_cast<uint8_t>(writeAt - buffer);
}

uint8_t DeserializeUnencryptedRanges(const uint8_t*& readAt,
                                     const uint8_t bufferSize,
                                     Ranges& unencryptedRanges)
{
    auto start = readAt;
    auto end = readAt + bufferSize;
    while (readAt < end) {
        size_t offset = 0;
        if (!DeserializeCanonicalSize(readAt, end, offset)) {
            readAt = nullptr;
            break;
        }
        size_t size = 0;
        if (!DeserializeCanonicalSize(readAt, end, size)) {
            readAt = nullptr;
            break;
        }
        unencryptedRanges.push_back({offset, size});
    }

    if (readAt != end) {
        DISCORD_LOG(LS_WARNING) << "Failed to deserialize unencrypted ranges";
        unencryptedRanges.clear();
        readAt = nullptr;
        return 0;
    }

    return static_cast<uint8_t>(readAt - start);
}

bool DeserializeTruncatedNonce(const uint8_t*& readAt,
                               const uint8_t* end,
                               TruncatedSyncNonce& truncatedNonce)
{
    const auto* nonceBuffer = readAt;
    const auto decodedNonce = ReadLeb128(readAt, end);
    if (readAt == nullptr) {
        DISCORD_LOG(LS_WARNING) << "Failed to read truncated nonce";
        return false;
    }
    if (decodedNonce > std::numeric_limits<TruncatedSyncNonce>::max()) {
        DISCORD_LOG(LS_WARNING) << "Truncated nonce exceeds its wire type";
        return false;
    }
    assert(nonceBuffer <= readAt);
    assert(readAt <= end);
    const auto nonceBytesSize = static_cast<size_t>(readAt - nonceBuffer);
    if (nonceBytesSize > kTruncatedNonceLeb128BytesMax) {
        DISCORD_LOG(LS_WARNING) << "Truncated nonce encoding exceeds its wire bound";
        return false;
    }
    if (nonceBytesSize != Leb128Size(decodedNonce)) {
        DISCORD_LOG(LS_WARNING) << "Truncated nonce encoding is not canonical";
        return false;
    }
    truncatedNonce = static_cast<TruncatedSyncNonce>(decodedNonce);
    return true;
}

bool ValidateUnencryptedRanges(const Ranges& unencryptedRanges, size_t frameSize)
{
    if (unencryptedRanges.empty()) {
        return true;
    }

    for (auto i = 0u; i < unencryptedRanges.size(); ++i) {
        auto current = unencryptedRanges[i];
        if (current.size == 0) {
            DISCORD_LOG(LS_WARNING) << "Unencrypted range is empty";
            return false;
        }
        auto [didOverflow, currentEnd] = OverflowAdd(current.offset, current.size);
        if (didOverflow) {
            DISCORD_LOG(LS_WARNING) << "Unencrypted range end overflows its wire type";
            return false;
        }
        const bool hasNextRange = i + 1 < unencryptedRanges.size();
        size_t maxEnd = frameSize;
        if (hasNextRange) {
            maxEnd = unencryptedRanges[i + 1].offset;
        }
        if (currentEnd > maxEnd) {
            DISCORD_LOG(LS_WARNING)
              << "Unencrypted range may overlap or be out of order: current offset: "
              << current.offset << ", current size: " << current.size << ", maximum end: " << maxEnd
              << ", frame size: " << frameSize;
            return false;
        }
        if (hasNextRange) {
            if (currentEnd == maxEnd) {
                DISCORD_LOG(LS_WARNING) << "Adjacent unencrypted ranges are not canonical";
                return false;
            }
        }
    }

    return true;
}

template <typename RangeCollection>
size_t Reconstruct(const RangeCollection& ranges,
                   const std::vector<uint8_t>& rangeBytes,
                   const std::vector<uint8_t>& otherBytes,
                   const ArrayView<uint8_t>& output)
{
    size_t frameIndex = 0;
    size_t rangeBytesIndex = 0;
    size_t otherBytesIndex = 0;

    const auto CopyRangeBytes = [&](size_t size) {
        assert(rangeBytesIndex + size <= rangeBytes.size());
        assert(frameIndex + size <= output.size());
        if ((rangeBytes.size() - rangeBytesIndex < size) || (output.size() - frameIndex < size)) {
            return;
        }
        memcpy(output.data() + frameIndex, rangeBytes.data() + rangeBytesIndex, size);
        rangeBytesIndex += size;
        frameIndex += size;
    };

    const auto CopyOtherBytes = [&](size_t size) {
        assert(otherBytesIndex + size <= otherBytes.size());
        assert(frameIndex + size <= output.size());
        if ((otherBytes.size() - otherBytesIndex < size) || (output.size() - frameIndex < size)) {
            return;
        }
        memcpy(output.data() + frameIndex, otherBytes.data() + otherBytesIndex, size);
        otherBytesIndex += size;
        frameIndex += size;
    };

    for (const auto& range : ranges) {
        if (range.offset > frameIndex) {
            CopyOtherBytes(range.offset - frameIndex);
        }

        CopyRangeBytes(range.size);
    }

    if (otherBytesIndex < otherBytes.size()) {
        CopyOtherBytes(otherBytes.size() - otherBytesIndex);
    }

    assert(rangeBytesIndex == rangeBytes.size());
    assert(otherBytesIndex == otherBytes.size());
    assert(frameIndex <= output.size());

    return frameIndex;
}

size_t ReconstructInboundFrame(const Ranges& ranges,
                               const std::vector<uint8_t>& packedFrame,
                               size_t authenticatedBytesSize,
                               const ArrayView<uint8_t>& output)
{
    if (authenticatedBytesSize > packedFrame.size()) {
        return 0;
    }
    const auto frameSize = packedFrame.size();
    if (frameSize == 0 || frameSize > output.size()) {
        return 0;
    }
    size_t frameIndex = frameSize;
    size_t authenticatedIndex = authenticatedBytesSize;
    size_t plaintextIndex = frameSize - authenticatedBytesSize;
    for (auto range = ranges.rbegin(); range != ranges.rend(); ++range) {
        auto [rangeEndOverflowed, rangeEnd] = OverflowAdd(range->offset, range->size);
        if (rangeEndOverflowed || rangeEnd > frameIndex) {
            return 0;
        }
        const auto trailingPlaintextBytes = frameIndex - rangeEnd;
        if (trailingPlaintextBytes > plaintextIndex) {
            return 0;
        }
        const auto plaintextStart = plaintextIndex - trailingPlaintextBytes;
        memmove(output.data() + rangeEnd,
                output.data() + plaintextStart,
                trailingPlaintextBytes);
        plaintextIndex = plaintextStart;
        if (range->size > authenticatedIndex) {
            return 0;
        }
        authenticatedIndex -= range->size;
        memcpy(output.data() + range->offset,
               packedFrame.data() + authenticatedIndex,
               range->size);
        frameIndex = range->offset;
    }
    if (frameIndex != plaintextIndex || authenticatedIndex != 0) {
        return 0;
    }
    return frameSize;
}

void InboundFrameProcessor::Clear()
{
    isEncrypted_ = false;
    originalSize_ = 0;
    authenticatedBytesSize_ = 0;
    tag_ = {};
    truncatedNonce_ = std::numeric_limits<TruncatedSyncNonce>::max();
    unencryptedRanges_.clear();
    frameBytes_.clear();
}

void InboundFrameProcessor::ParseFrame(ArrayView<const uint8_t> frame)
{
    Clear();
    size_t frameSize = 0;
    if (!ParseSupplementalMetadata(frame, frameSize)) {
        return;
    }
    if (!PackFrameBytes(frame, frameSize)) {
        return;
    }
    isEncrypted_ = true;
}

bool InboundFrameProcessor::ParseSupplementalMetadata(ArrayView<const uint8_t> frame,
                                                      size_t& frameSize)
{
    constexpr auto MinSupplementalBytesSize =
      kAesGcmTagBytes + sizeof(SupplementalBytesSize) + sizeof(MagicMarker);
    if (frame.size() < MinSupplementalBytesSize) {
        DISCORD_LOG(LS_WARNING) << "Encrypted frame is too small to contain min supplemental bytes";
        return false;
    }
    auto magicMarkerBuffer = frame.end() - sizeof(MagicMarker);
    if (memcmp(magicMarkerBuffer, &kMarkerBytes, sizeof(MagicMarker)) != 0) {
        return false;
    }
    SupplementalBytesSize supplementalBytesSize;
    auto supplementalBytesSizeBuffer = magicMarkerBuffer - sizeof(SupplementalBytesSize);
    memcpy(&supplementalBytesSize, supplementalBytesSizeBuffer, sizeof(SupplementalBytesSize));
    if (frame.size() < supplementalBytesSize) {
        DISCORD_LOG(LS_WARNING) << "Encrypted frame is too small to contain supplemental bytes";
        return false;
    }
    if (supplementalBytesSize < MinSupplementalBytesSize) {
        DISCORD_LOG(LS_WARNING)
          << "Supplemental bytes size is too small to contain supplemental bytes";
        return false;
    }
    constexpr auto MaxSupplementalBytesSize = kSupplementalBytes + kTransformPaddingBytes;
    static_assert(MaxSupplementalBytesSize <=
                  std::numeric_limits<SupplementalBytesSize>::max());
    if (supplementalBytesSize > MaxSupplementalBytesSize) {
        DISCORD_LOG(LS_WARNING) << "Supplemental bytes size exceeds the protocol maximum";
        return false;
    }
    frameSize = frame.size() - supplementalBytesSize;
    if (frameSize == 0) {
        DISCORD_LOG(LS_WARNING) << "Encrypted frame has an empty media body";
        return false;
    }
    auto supplementalBytesBuffer = frame.end() - supplementalBytesSize;
    tag_ = MakeArrayView(supplementalBytesBuffer, kAesGcmTagBytes);
    auto nonceBuffer = supplementalBytesBuffer + kAesGcmTagBytes;
    auto readAt = nonceBuffer;
    auto end = supplementalBytesSizeBuffer;
    if (!DeserializeTruncatedNonce(readAt, end, truncatedNonce_)) {
        return false;
    }
    assert(end - readAt <= std::numeric_limits<uint8_t>::max());
    auto unencryptedRangesSize = static_cast<uint8_t>(end - readAt);
    DeserializeUnencryptedRanges(readAt, unencryptedRangesSize, unencryptedRanges_);
    if (readAt == nullptr) {
        DISCORD_LOG(LS_WARNING) << "Failed to read unencrypted ranges";
        return false;
    }
    if (!ValidateUnencryptedRanges(unencryptedRanges_, frameSize)) {
        DISCORD_LOG(LS_WARNING) << "Invalid unencrypted ranges";
        return false;
    }
    return true;
}

bool InboundFrameProcessor::PackFrameBytes(ArrayView<const uint8_t> frame, size_t frameSize)
{
    size_t authenticatedBytes = 0;
    for (const auto& range : unencryptedRanges_) {
        if (range.size > frameSize - authenticatedBytes) {
            return false;
        }
        authenticatedBytes += range.size;
    }
    frameBytes_.clear();
    frameBytes_.reserve(frameSize);
    for (const auto& range : unencryptedRanges_) {
        frameBytes_.insert(frameBytes_.end(),
                           frame.data() + range.offset,
                           frame.data() + range.offset + range.size);
    }
    if (frameBytes_.size() != authenticatedBytes) {
        return false;
    }
    size_t frameIndex = 0;
    for (const auto& range : unencryptedRanges_) {
        frameBytes_.insert(
          frameBytes_.end(), frame.data() + frameIndex, frame.data() + range.offset);
        frameIndex = range.offset + range.size;
    }
    frameBytes_.insert(
      frameBytes_.end(), frame.data() + frameIndex, frame.data() + frameSize);
    if (frameBytes_.size() != frameSize) {
        return false;
    }
    originalSize_ = frameSize;
    authenticatedBytesSize_ = authenticatedBytes;
    return true;
}

size_t InboundFrameProcessor::ReconstructFrame(ArrayView<uint8_t> frame) const
{
    if (!isEncrypted_) {
        DISCORD_LOG(LS_WARNING) << "Cannot reconstruct an invalid encrypted frame";
        return 0;
    }

    return ReconstructInboundFrame(
      unencryptedRanges_, frameBytes_, authenticatedBytesSize_, frame);
}

void OutboundFrameProcessor::Reset()
{
    codec_ = Codec::Unknown;
    frameIndex_ = 0;
    valid_ = true;
    unencryptedBytes_.clear();
    encryptedBytes_.clear();
    unencryptedRanges_.clear();
}

OutboundFrameProcessor::OutboundFrameProcessor(size_t frameBytesCapacity)
  : frameBytesCapacity_(frameBytesCapacity)
{
    if (frameBytesCapacity_ == 0) {
        return;
    }
    unencryptedBytes_.reserve(frameBytesCapacity_);
    encryptedBytes_.reserve(frameBytesCapacity_);
    ciphertextBytes_.reserve(frameBytesCapacity_);
}

bool OutboundFrameProcessor::ProcessFrame(ArrayView<const uint8_t> frame, Codec codec)
{
    Reset();

    if (frame.size() == 0) {
        return false;
    }
    if (frameBytesCapacity_ != 0 && frame.size() > frameBytesCapacity_) {
        return false;
    }

    codec_ = codec;
    unencryptedBytes_.reserve(frame.size());
    encryptedBytes_.reserve(frame.size());

    bool success = false;
    switch (codec) {
    case Codec::Opus:
        success = codec_utils::ProcessFrameOpus(*this, frame);
        break;
    case Codec::VP8:
        success = codec_utils::ProcessFrameVp8(*this, frame);
        break;
    case Codec::VP9:
        success = codec_utils::ProcessFrameVp9(*this, frame);
        break;
    case Codec::H264:
        success = codec_utils::ProcessFrameH264(*this, frame);
        break;
    case Codec::H265:
        success = codec_utils::ProcessFrameH265(*this, frame);
        break;
    case Codec::AV1:
        success = codec_utils::ProcessFrameAv1(*this, frame);
        break;
    default:
        assert(false && "Unsupported codec for frame encryption");
        break;
    }

    if (!success || !valid_) {
        Reset();
        codec_ = codec;
        AddEncryptedBytes(frame.data(), frame.size());
    }

    if (!valid_) {
        return false;
    }

    ciphertextBytes_.resize(encryptedBytes_.size());
    return true;
}

size_t OutboundFrameProcessor::ReconstructFrame(ArrayView<uint8_t> frame)
{
    if (unencryptedBytes_.size() + ciphertextBytes_.size() > frame.size()) {
        DISCORD_LOG(LS_WARNING) << "Frame is too small to contain the encrypted frame";
        return 0;
    }

    return Reconstruct(unencryptedRanges_, unencryptedBytes_, ciphertextBytes_, frame);
}

void OutboundFrameProcessor::AddUnencryptedBytes(const uint8_t* bytes, size_t size)
{
    if (!valid_ || !CanAppend(unencryptedBytes_.size(), size) ||
        !CanAppend(frameIndex_, size)) {
        valid_ = false;
        return;
    }
    bool extendLastRange = false;
    if (!unencryptedRanges_.empty()) {
        const auto& last = unencryptedRanges_.back();
        if (last.offset <= std::numeric_limits<size_t>::max() - last.size) {
            extendLastRange = last.offset + last.size == frameIndex_;
        }
    }
    if (extendLastRange) {
        if (unencryptedRanges_.back().size > std::numeric_limits<size_t>::max() - size) {
            valid_ = false;
            return;
        }
        unencryptedRanges_.back().size += size;
    }
    else if (!unencryptedRanges_.push_back({frameIndex_, size})) {
        valid_ = false;
        return;
    }

    unencryptedBytes_.resize(unencryptedBytes_.size() + size);
    memcpy(unencryptedBytes_.data() + unencryptedBytes_.size() - size, bytes, size);
    frameIndex_ += size;
}

void OutboundFrameProcessor::AddEncryptedBytes(const uint8_t* bytes, size_t size)
{
    if (!valid_ || !CanAppend(encryptedBytes_.size(), size) ||
        !CanAppend(frameIndex_, size)) {
        valid_ = false;
        return;
    }
    encryptedBytes_.resize(encryptedBytes_.size() + size);
    memcpy(encryptedBytes_.data() + encryptedBytes_.size() - size, bytes, size);
    frameIndex_ += size;
}

bool OutboundFrameProcessor::CanAppend(size_t currentSize, size_t addedSize) const
{
    if (currentSize > std::numeric_limits<size_t>::max() - addedSize) {
        return false;
    }
    if (frameBytesCapacity_ == 0) {
        return true;
    }
    return currentSize + addedSize <= frameBytesCapacity_;
}

}
}
