#include "codec_utils.h"

#include <cassert>
#include <limits>
#include <optional>

#include <dave/logger.h>

#include "common.h"
#include "utils/leb128.h"

namespace discord {
namespace dave {
namespace codec_utils {

UnencryptedFrameHeaderSize BytesCoveringH264PPS(const uint8_t* payload,
                                                const uint64_t sizeRemaining)
{

    constexpr uint8_t kEmulationPreventionByte = 0x03;

    uint64_t payloadBitIndex = 0;
    auto zeroBitCount = 0;
    auto parsedExpGolombValues = 0;

    while (payloadBitIndex < sizeRemaining * 8 && parsedExpGolombValues < 3) {
        auto bitIndex = payloadBitIndex % 8;
        auto byteIndex = payloadBitIndex / 8;
        auto payloadByte = payload[byteIndex];

        if (bitIndex == 0) {
            if (byteIndex >= 2 && payloadByte == kEmulationPreventionByte &&
                payload[byteIndex - 1] == 0 && payload[byteIndex - 2] == 0) {
                payloadBitIndex += 8;
                continue;
            }
        }

        if ((payloadByte & (1 << (7 - bitIndex))) == 0) {
            ++zeroBitCount;
            ++payloadBitIndex;

            if (zeroBitCount >= 32) {
                assert(false && "Unexpectedly large exponential golomb encoded value");
                return 0;
            }
        }
        else {
            parsedExpGolombValues += 1;
            payloadBitIndex += 1 + zeroBitCount;
            zeroBitCount = 0;
        }
    }

    auto result = (payloadBitIndex / 8) + 1;
    if (result > std::numeric_limits<UnencryptedFrameHeaderSize>::max()) {
        DISCORD_LOG(LS_WARNING)
          << "BytesCoveringH264PPS result cannot fit in UnencryptedFrameHeaderSize";
        return 0;
    }
    else {
        return static_cast<UnencryptedFrameHeaderSize>(result);
    }
}

const uint8_t kH26XNaluLongStartCode[] = {0, 0, 0, 1};
constexpr uint8_t kH26XNaluShortStartSequenceSize = 3;

using IndexStartCodeSizePair = std::pair<size_t, size_t>;

std::optional<IndexStartCodeSizePair> FindNextH26XNaluIndex(const uint8_t* buffer,
                                                            const size_t bufferSize,
                                                            const size_t searchStartIndex = 0)
{
    constexpr uint8_t kH26XStartCodeHighestPossibleValue = 1;
    constexpr uint8_t kH26XStartCodeEndByteValue = 1;
    constexpr uint8_t kH26XStartCodeLeadingBytesValue = 0;

    if (bufferSize < kH26XNaluShortStartSequenceSize) {
        return std::nullopt;
    }

    for (size_t i = searchStartIndex; i < bufferSize - kH26XNaluShortStartSequenceSize;) {
        if (buffer[i + 2] > kH26XStartCodeHighestPossibleValue) {
            i += kH26XNaluShortStartSequenceSize;
        }
        else if (buffer[i + 2] == kH26XStartCodeEndByteValue) {
            if (buffer[i + 1] == kH26XStartCodeLeadingBytesValue &&
                buffer[i] == kH26XStartCodeLeadingBytesValue) {
                auto nalUnitStartIndex = i + kH26XNaluShortStartSequenceSize;

                if (i >= 1 && buffer[i - 1] == kH26XStartCodeLeadingBytesValue) {
                    return std::optional<IndexStartCodeSizePair>({nalUnitStartIndex, 4});
                }
                else {
                    return std::optional<IndexStartCodeSizePair>({nalUnitStartIndex, 3});
                }
            }

            i += kH26XNaluShortStartSequenceSize;
        }
        else {
            ++i;
        }
    }

    return std::nullopt;
}

bool ProcessFrameOpus(OutboundFrameProcessor& processor, ArrayView<const uint8_t> frame)
{
    processor.AddEncryptedBytes(frame.data(), frame.size());
    return true;
}

bool ProcessFrameVp8(OutboundFrameProcessor& processor, ArrayView<const uint8_t> frame)
{
    constexpr uint8_t kVP8KeyFrameUnencryptedBytes = 10;
    constexpr uint8_t kVP8DeltaFrameUnencryptedBytes = 1;




    size_t unencryptedHeaderBytes = 0;
    if ((frame.data()[0] & 0x01) == 0) {
        unencryptedHeaderBytes = kVP8KeyFrameUnencryptedBytes;
    }
    else {
        unencryptedHeaderBytes = kVP8DeltaFrameUnencryptedBytes;
    }
    if (frame.size() < unencryptedHeaderBytes) {
        return false;
    }

    processor.AddUnencryptedBytes(frame.data(), unencryptedHeaderBytes);
    processor.AddEncryptedBytes(frame.data() + unencryptedHeaderBytes,
                                frame.size() - unencryptedHeaderBytes);
    return true;
}

bool ProcessFrameVp9(OutboundFrameProcessor& processor, ArrayView<const uint8_t> frame)
{
    processor.AddEncryptedBytes(frame.data(), frame.size());
    return true;
}

bool ProcessFrameH264(OutboundFrameProcessor& processor, ArrayView<const uint8_t> frame)
{

    constexpr uint8_t kH264NalHeaderTypeMask = 0x1F;
    constexpr uint8_t kH264NalTypeSlice = 1;
    constexpr uint8_t kH264NalTypeIdr = 5;
    constexpr uint8_t kH264NalUnitHeaderSize = 1;

    if (frame.size() < kH26XNaluShortStartSequenceSize + kH264NalUnitHeaderSize) {
        assert(false && "H264 frame is too small to contain a NAL unit");
        DISCORD_LOG(LS_WARNING) << "H264 frame is too small to contain a NAL unit";
        return false;
    }

    auto naluIndexPair = FindNextH26XNaluIndex(frame.data(), frame.size());
    if (!naluIndexPair) {
        return false;
    }
    while (naluIndexPair) {
        auto [nalUnitStartIndex, startCodeSize] = *naluIndexPair;
        if (nalUnitStartIndex >= frame.size()) {
            return false;
        }
        auto nextNaluIndexPair =
          FindNextH26XNaluIndex(frame.data(), frame.size(), nalUnitStartIndex);
        auto nextNaluStart = nextNaluIndexPair.has_value()
          ? nextNaluIndexPair->first - nextNaluIndexPair->second
          : frame.size();
        if (nextNaluStart < nalUnitStartIndex) {
            return false;
        }
        auto nalUnitBytes = nextNaluStart - nalUnitStartIndex;
        if (nalUnitBytes < kH264NalUnitHeaderSize) {
            return false;
        }

        auto nalType = frame.data()[nalUnitStartIndex] & kH264NalHeaderTypeMask;
        processor.AddUnencryptedBytes(kH26XNaluLongStartCode, sizeof(kH26XNaluLongStartCode));

        if (nalType == kH264NalTypeSlice || nalType == kH264NalTypeIdr) {
            auto nalUnitPayloadStart = nalUnitStartIndex + kH264NalUnitHeaderSize;
            auto nalUnitPayloadBytes = nalUnitBytes - kH264NalUnitHeaderSize;
            auto nalUnitPPSBytes = BytesCoveringH264PPS(frame.data() + nalUnitPayloadStart,
                                                        nalUnitPayloadBytes);
            if (nalUnitPPSBytes == 0) {
                return false;
            }
            if (nalUnitPPSBytes > nalUnitPayloadBytes) {
                return false;
            }

            processor.AddUnencryptedBytes(frame.data() + nalUnitStartIndex,
                                          kH264NalUnitHeaderSize + nalUnitPPSBytes);
            processor.AddEncryptedBytes(
              frame.data() + nalUnitStartIndex + kH264NalUnitHeaderSize + nalUnitPPSBytes,
              nalUnitPayloadBytes - nalUnitPPSBytes);
        }
        else {
            processor.AddUnencryptedBytes(frame.data() + nalUnitStartIndex, nalUnitBytes);
        }

        naluIndexPair = nextNaluIndexPair;
    }

    return true;
}

bool ProcessFrameH265(OutboundFrameProcessor& processor, ArrayView<const uint8_t> frame)
{

    constexpr uint8_t kH265NalHeaderTypeMask = 0x7E;
    constexpr uint8_t kH265NalTypeVclCutoff = 32;
    constexpr uint8_t kH265NalUnitHeaderSize = 2;

    if (frame.size() < kH26XNaluShortStartSequenceSize + kH265NalUnitHeaderSize) {
        assert(false && "H265 frame is too small to contain a NAL unit");
        DISCORD_LOG(LS_WARNING) << "H265 frame is too small to contain a NAL unit";
        return false;
    }

    auto naluIndexPair = FindNextH26XNaluIndex(frame.data(), frame.size());
    if (!naluIndexPair) {
        return false;
    }
    while (naluIndexPair) {
        auto [nalUnitStartIndex, startCodeSize] = *naluIndexPair;
        if (nalUnitStartIndex >= frame.size()) {
            return false;
        }
        auto nextNaluIndexPair =
          FindNextH26XNaluIndex(frame.data(), frame.size(), nalUnitStartIndex);
        auto nextNaluStart = nextNaluIndexPair.has_value()
          ? nextNaluIndexPair->first - nextNaluIndexPair->second
          : frame.size();
        if (nextNaluStart < nalUnitStartIndex) {
            return false;
        }
        auto nalUnitBytes = nextNaluStart - nalUnitStartIndex;
        if (nalUnitBytes < kH265NalUnitHeaderSize) {
            return false;
        }

        uint8_t nalType = (frame.data()[nalUnitStartIndex] & kH265NalHeaderTypeMask) >> 1;
        processor.AddUnencryptedBytes(kH26XNaluLongStartCode, sizeof(kH26XNaluLongStartCode));

        if (nalType < kH265NalTypeVclCutoff) {
            processor.AddUnencryptedBytes(frame.data() + nalUnitStartIndex, kH265NalUnitHeaderSize);
            processor.AddEncryptedBytes(frame.data() + nalUnitStartIndex + kH265NalUnitHeaderSize,
                                        nalUnitBytes - kH265NalUnitHeaderSize);
        }
        else {
            processor.AddUnencryptedBytes(frame.data() + nalUnitStartIndex, nalUnitBytes);
        }

        naluIndexPair = nextNaluIndexPair;
    }

    return true;
}

bool ProcessFrameAv1(OutboundFrameProcessor& processor, ArrayView<const uint8_t> frame)
{
    constexpr uint8_t kAv1ObuHeaderHasExtensionMask = 0b0'0000'100;
    constexpr uint8_t kAv1ObuHeaderHasSizeMask = 0b0'0000'010;
    constexpr uint8_t kAv1ObuHeaderTypeMask = 0b0'1111'000;
    constexpr uint8_t kObuTypeTemporalDelimiter = 2;
    constexpr uint8_t kObuTypeTileList = 8;
    constexpr uint8_t kObuTypePadding = 15;
    constexpr uint8_t kObuExtensionSizeBytes = 1;

    size_t i = 0;
    while (i < frame.size()) {
        size_t obuHeaderIndex = i;
        uint8_t obuHeader = frame.data()[obuHeaderIndex];
        i += sizeof(obuHeader);

        bool obuHasExtension = obuHeader & kAv1ObuHeaderHasExtensionMask;
        bool obuHasSize = obuHeader & kAv1ObuHeaderHasSizeMask;
        int obuType = (obuHeader & kAv1ObuHeaderTypeMask) >> 3;

        if (obuHasExtension) {
            i += kObuExtensionSizeBytes;
        }

        if (i >= frame.size()) {
            assert(false && "Malformed AV1 frame: header overflows frame");
            DISCORD_LOG(LS_WARNING) << "Malformed AV1 frame: header overflows frame";
            return false;
        }

        size_t obuPayloadSize = 0;
        if (obuHasSize) {
            const uint8_t* start = frame.data() + i;
            const uint8_t* ptr = start;
            const uint64_t decodedPayloadSize = ReadLeb128(ptr, frame.end());
            if (!ptr) {
                assert(false && "Malformed AV1 frame: invalid LEB128 size");
                DISCORD_LOG(LS_WARNING) << "Malformed AV1 frame: invalid LEB128 size";
                return false;
            }
            if (decodedPayloadSize > frame.size()) {
                assert(false && "Malformed AV1 frame: invalid LEB128 size");
                DISCORD_LOG(LS_WARNING) << "Malformed AV1 frame: invalid LEB128 size";
                return false;
            }
            obuPayloadSize = static_cast<size_t>(decodedPayloadSize);
            i += ptr - start;
        }
        else {
            obuPayloadSize = frame.size() - i;
        }

        const auto obuPayloadIndex = i;

        if (obuPayloadSize > frame.size() - i) {
            assert(false && "Malformed AV1 frame: payload overflows frame");
            DISCORD_LOG(LS_WARNING) << "Malformed AV1 frame: payload overflows frame";
            return false;
        }

        i += obuPayloadSize;

        if (obuType != kObuTypeTemporalDelimiter && obuType != kObuTypeTileList &&
            obuType != kObuTypePadding) {
            bool rewrittenWithoutSize = false;

            if (i == frame.size() && obuHasSize) {
                obuHeader &= ~kAv1ObuHeaderHasSizeMask;
                rewrittenWithoutSize = true;
            }

            processor.AddUnencryptedBytes(&obuHeader, sizeof(obuHeader));
            if (obuHasExtension) {
                processor.AddUnencryptedBytes(frame.data() + obuHeaderIndex + sizeof(obuHeader),
                                              kObuExtensionSizeBytes);
            }

            if (obuHasSize && !rewrittenWithoutSize) {
                uint8_t leb128Buffer[Leb128MaxSize];
                size_t additionalBytesToWrite = WriteLeb128(obuPayloadSize, leb128Buffer);
                processor.AddUnencryptedBytes(leb128Buffer, additionalBytesToWrite);
            }

            processor.AddEncryptedBytes(frame.data() + obuPayloadIndex, obuPayloadSize);
        }
    }

    return true;
}

bool ValidateEncryptedFrame(OutboundFrameProcessor& processor, ArrayView<uint8_t> frame)
{
    auto codec = processor.GetCodec();
    if (codec != Codec::H264 && codec != Codec::H265) {
        return true;
    }

    static_assert(kH26XNaluShortStartSequenceSize - 1 >= 0, "Padding will overflow!");
    constexpr size_t Padding = kH26XNaluShortStartSequenceSize - 1;

    const auto& unencryptedRanges = processor.GetUnencryptedRanges();

    size_t encryptedSectionStart = 0;
    for (auto& range : unencryptedRanges) {
        if (encryptedSectionStart == range.offset) {
            encryptedSectionStart += range.size;
            continue;
        }

        auto start = encryptedSectionStart - std::min(encryptedSectionStart, size_t{Padding});
        auto end = std::min(range.offset + Padding, frame.size());
        if (FindNextH26XNaluIndex(frame.data() + start, end - start)) {
            return false;
        }

        encryptedSectionStart = range.offset + range.size;
    }

    if (encryptedSectionStart == frame.size()) {
        return true;
    }

    auto start = encryptedSectionStart - std::min(encryptedSectionStart, size_t{Padding});
    auto end = frame.size();
    if (FindNextH26XNaluIndex(frame.data() + start, end - start)) {
        return false;
    }

    return true;
}

}
}
}
