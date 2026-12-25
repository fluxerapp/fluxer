#pragma once

#include <array>
#include <cstdint>
#include <limits>
#include <string>
#include <utility>
#include <vector>

#include <dave/array_view.h>
#include <dave/dave_interfaces.h>

#include "common.h"

namespace discord {
namespace dave {

struct Range {
    size_t offset;
    size_t size;
};
using Ranges = std::vector<Range>;

constexpr size_t kTruncatedNonceLeb128BytesMax =
  (std::numeric_limits<TruncatedSyncNonce>::digits + 6) / 7;
constexpr size_t kUnencryptedRangesBytesMax =
  kTransformPaddingBytes - kTruncatedNonceLeb128BytesMax;
constexpr size_t kOutboundUnencryptedRangesMax = kUnencryptedRangesBytesMax / 2;
static_assert(kTransformPaddingBytes >= kTruncatedNonceLeb128BytesMax);
static_assert(kOutboundUnencryptedRangesMax == 29);

class OutboundRanges {
public:
    bool empty() const { return size_ == 0; }
    size_t size() const { return size_; }
    void clear() { size_ = 0; }

    const Range& back() const { return ranges_[size_ - 1]; }
    Range& back() { return ranges_[size_ - 1]; }
    const Range& operator[](size_t index) const { return ranges_[index]; }
    const Range* begin() const { return ranges_.data(); }
    const Range* end() const { return ranges_.data() + size_; }

    bool push_back(Range range)
    {
        if (size_ == ranges_.size()) {
            return false;
        }
        ranges_[size_] = range;
        ++size_;
        return true;
    }

private:
    std::array<Range, kOutboundUnencryptedRangesMax> ranges_{};
    size_t size_{0};
};

uint8_t UnencryptedRangesSize(const Ranges& unencryptedRanges);
uint8_t UnencryptedRangesSize(const OutboundRanges& unencryptedRanges);
uint8_t SerializeUnencryptedRanges(const Ranges& unencryptedRanges,
                                   uint8_t* buffer,
                                   size_t bufferSize);
uint8_t SerializeUnencryptedRanges(const OutboundRanges& unencryptedRanges,
                                   uint8_t* buffer,
                                   size_t bufferSize);
uint8_t DeserializeUnencryptedRanges(const uint8_t*& buffer,
                                     const uint8_t bufferSize,
                                     Ranges& unencryptedRanges);
bool ValidateUnencryptedRanges(const Ranges& unencryptedRanges, size_t frameSize);

class InboundFrameProcessor {
public:
    void ParseFrame(ArrayView<const uint8_t> frame);
    size_t ReconstructFrame(ArrayView<uint8_t> frame) const;

    bool IsEncrypted() const { return isEncrypted_; }
    size_t Size() const { return originalSize_; }
    void Clear();

    ArrayView<const uint8_t> GetTag() const { return tag_; }
    TruncatedSyncNonce GetTruncatedNonce() const { return truncatedNonce_; }
    ArrayView<const uint8_t> GetAuthenticatedData() const
    {
        return MakeArrayView(frameBytes_.data(), authenticatedBytesSize_);
    }
    ArrayView<const uint8_t> GetCiphertext() const
    {
        return MakeArrayView(frameBytes_.data() + authenticatedBytesSize_,
                             frameBytes_.size() - authenticatedBytesSize_);
    }

private:
    bool ParseSupplementalMetadata(ArrayView<const uint8_t> frame, size_t& frameSize);
    bool PackFrameBytes(ArrayView<const uint8_t> frame, size_t frameSize);

    bool isEncrypted_{false};
    size_t originalSize_{0};
    size_t authenticatedBytesSize_{0};
    ArrayView<const uint8_t> tag_;
    TruncatedSyncNonce truncatedNonce_;
    Ranges unencryptedRanges_;
    std::vector<uint8_t> frameBytes_;
};

class OutboundFrameProcessor {
public:
    explicit OutboundFrameProcessor(size_t frameBytesCapacity = 0);

    bool ProcessFrame(ArrayView<const uint8_t> frame, Codec codec);
    size_t ReconstructFrame(ArrayView<uint8_t> frame);

    Codec GetCodec() const { return codec_; }
    const std::vector<uint8_t>& GetUnencryptedBytes() const { return unencryptedBytes_; }
    const std::vector<uint8_t>& GetEncryptedBytes() const { return encryptedBytes_; }
    std::vector<uint8_t>& GetCiphertextBytes() { return ciphertextBytes_; }
    const OutboundRanges& GetUnencryptedRanges() const { return unencryptedRanges_; }

    void Reset();
    void AddUnencryptedBytes(const uint8_t* bytes, size_t size);
    void AddEncryptedBytes(const uint8_t* bytes, size_t size);

private:
    bool CanAppend(size_t currentSize, size_t addedSize) const;

    Codec codec_{Codec::Unknown};
    size_t frameIndex_{0};
    size_t frameBytesCapacity_{0};
    bool valid_{true};
    std::vector<uint8_t> unencryptedBytes_;
    std::vector<uint8_t> encryptedBytes_;
    std::vector<uint8_t> ciphertextBytes_;
    OutboundRanges unencryptedRanges_;
};

}
}
