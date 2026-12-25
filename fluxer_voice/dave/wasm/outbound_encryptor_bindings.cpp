// SPDX-License-Identifier: AGPL-3.0-or-later

#include <cstddef>
#include <cstdint>
#include <memory>

#include <emscripten/bind.h>
#include <emscripten/val.h>

#include "common.h"
#include "dave_cipher_suites.h"
#include "dave_outbound_encryptor.h"
#include "mls_key_ratchet.h"

namespace discord {
namespace dave {

std::unique_ptr<MlsKeyRatchet> MlsKeyRatchetFromJS(emscripten::val keyRatchet);

}
}

namespace fluxer {
namespace dave {

class OutboundEncryptorWrapper {
public:
    OutboundEncryptorWrapper()
      : encryptor_(std::make_unique<OutboundEncryptor>(OutboundFrameBuffers::OnDemand))
    {
    }

    bool SetKeyRatchet(emscripten::val keyRatchet)
    {
        return encryptor_->SetFluxerKeyRatchet(::discord::dave::MlsKeyRatchetFromJS(keyRatchet));
    }

    size_t GetMaxCiphertextByteSize(::discord::dave::MediaType mediaType, size_t frameLength)
    {
        return encryptor_->GetMaxCiphertextByteSize(mediaType, frameLength);
    }

    size_t Encrypt(OutboundLane lane,
                   ::discord::dave::Codec codec,
                   uint32_t ssrc,
                   uintptr_t framePtr,
                   size_t frameLength,
                   size_t frameCapacity)
    {
        auto* frame = reinterpret_cast<uint8_t*>(framePtr);
        if (frame == nullptr || frameLength == 0 || frameCapacity < frameLength) {
            return 0;
        }
        if (frameCapacity < GetMaxCiphertextByteSize(MediaTypeOf(lane), frameLength)) {
            return 0;
        }
        size_t bytesWritten = 0;
        auto result = encryptor_->EncryptLane(
          lane,
          codec,
          ssrc,
          ::discord::dave::MakeArrayView(const_cast<const uint8_t*>(frame), frameLength),
          ::discord::dave::MakeArrayView(frame, frameCapacity),
          &bytesWritten);
        if (result != OutboundEncryptResult::Success) {
            return 0;
        }
        return bytesWritten;
    }

private:
    static ::discord::dave::MediaType MediaTypeOf(OutboundLane lane)
    {
        if (lane == OutboundLane::Microphone || lane == OutboundLane::ScreenAudio) {
            return ::discord::dave::MediaType::Audio;
        }
        return ::discord::dave::MediaType::Video;
    }

    std::unique_ptr<OutboundEncryptor> encryptor_;
};

}
}

EMSCRIPTEN_BINDINGS(fluxer_dave_outbound)
{
    emscripten::enum_<fluxer::dave::OutboundLane>("OutboundLane")
      .value("Microphone", fluxer::dave::OutboundLane::Microphone)
      .value("ScreenAudio", fluxer::dave::OutboundLane::ScreenAudio)
      .value("CameraVideo", fluxer::dave::OutboundLane::CameraVideo)
      .value("ScreenVideo", fluxer::dave::OutboundLane::ScreenVideo);

    emscripten::class_<fluxer::dave::OutboundEncryptorWrapper>("OutboundEncryptor")
      .constructor<>()
      .function("SetKeyRatchet", &fluxer::dave::OutboundEncryptorWrapper::SetKeyRatchet)
      .function("GetMaxCiphertextByteSize",
                &fluxer::dave::OutboundEncryptorWrapper::GetMaxCiphertextByteSize)
      .function("Encrypt",
                &fluxer::dave::OutboundEncryptorWrapper::Encrypt,
                emscripten::allow_raw_pointers());

    emscripten::function("CipherSuiteSupported", &fluxer::dave::CipherSuiteSupported);
}
