// SPDX-License-Identifier: AGPL-3.0-or-later

#include "dave_ext.h"
#include "dave_cipher_suites.h"
#include "dave_outbound_encryptor.h"

#include <algorithm>
#include <climits>
#include <cstdlib>
#include <cstring>
#include <memory>
#include <optional>
#include <set>
#include <string>
#include <vector>

#include <bytes/bytes.h>
#include <openssl/rand.h>
#include <dave/dave_interfaces.h>
#include <dave/version.h>
#include <mls/crypto.h>
#include <mls/messages.h>
#include <mls/core_types.h>

#include "mls/parameters.h"
#include "mls/user_credential.h"
#include "mls/util.h"
#include "mls_key_ratchet.h"

#if !defined(WITH_PQ)
#error "mlspp must be built with WITH_PQ, which needs OpenSSL 3.5 or later"
#endif

namespace {

constexpr uint32_t kExternalSenderIndex = 0;
constexpr size_t kMlsInputBytesMax = DAVE_EXT_MLS_INPUT_BYTES_MAX;
constexpr size_t kMlsTransitionInputBytesMax = DAVE_EXT_MLS_TRANSITION_INPUT_BYTES_MAX;
constexpr size_t kProposalSetsMax = DAVE_EXT_PROPOSAL_SETS_MAX;
constexpr size_t kMlsReferenceBytes = 48;
constexpr size_t kSignaturePrivateKeyBytesMax = 83;
constexpr size_t kAudioProtocolFrameBytesMax =
  DAVE_EXT_AUDIO_FRAME_BYTES_MAX + DAVE_EXT_PROTECTION_OVERHEAD_BYTES_MAX;
constexpr size_t kVideoProtocolFrameBytesMax =
  DAVE_EXT_VIDEO_FRAME_BYTES_MAX + DAVE_EXT_PROTECTION_OVERHEAD_BYTES_MAX;

struct ExternalSenderState {
    uint16_t version;
    ::mlspp::CipherSuite suite;
    ::mlspp::SignaturePrivateKey signer;
    ::mlspp::ExternalSender external_sender;
};

struct SignatureKeyState {
    uint16_t version = 0;
    std::shared_ptr<::mlspp::SignaturePrivateKey> key;
};

SignatureKeyState* signature_key(DaveExtSignatureKeyHandle handle)
{
    return reinterpret_cast<SignatureKeyState*>(handle);
}

bool signature_key_version_valid(uint16_t version)
{
    return version == discord::dave::MaxSupportedProtocolVersion();
}

bool is_media_type(DAVEMediaType media_type)
{
    switch (media_type) {
    case DAVE_MEDIA_TYPE_AUDIO:
    case DAVE_MEDIA_TYPE_VIDEO:
        return true;
    default:
        return false;
    }
}

bool inbound_frame_size_valid(DAVEMediaType media_type, size_t frame_size)
{
    if (frame_size == 0) {
        return false;
    }
    switch (media_type) {
    case DAVE_MEDIA_TYPE_AUDIO:
        return frame_size <= kAudioProtocolFrameBytesMax;
    case DAVE_MEDIA_TYPE_VIDEO:
        return frame_size <= kVideoProtocolFrameBytesMax;
    default:
        return false;
    }
}

bool is_codec(DAVECodec codec)
{
    switch (codec) {
    case DAVE_CODEC_OPUS:
    case DAVE_CODEC_VP8:
    case DAVE_CODEC_VP9:
    case DAVE_CODEC_H264:
    case DAVE_CODEC_H265:
    case DAVE_CODEC_AV1:
        return true;
    default:
        return false;
    }
}

fluxer::dave::OutboundEncryptor* outbound_encryptor(DaveExtOutboundEncryptorHandle handle)
{
    return reinterpret_cast<fluxer::dave::OutboundEncryptor*>(handle);
}

std::unique_ptr<discord::dave::IKeyRatchet> copy_key_ratchet(DAVEKeyRatchetHandle handle)
{
    auto* source = reinterpret_cast<discord::dave::MlsKeyRatchet*>(handle);
    if (source == nullptr) {
        return nullptr;
    }
    auto hash_ratchet = source->GetHashRatchet();
    return std::make_unique<discord::dave::MlsKeyRatchet>(
      hash_ratchet.suite, std::move(hash_ratchet.next_secret));
}

bool outbound_lane(DaveExtOutboundLane value, fluxer::dave::OutboundLane& lane)
{
    switch (value) {
    case DAVE_EXT_OUTBOUND_LANE_MICROPHONE:
        lane = fluxer::dave::OutboundLane::Microphone;
        return true;
    case DAVE_EXT_OUTBOUND_LANE_SCREEN_AUDIO:
        lane = fluxer::dave::OutboundLane::ScreenAudio;
        return true;
    case DAVE_EXT_OUTBOUND_LANE_CAMERA_VIDEO:
        lane = fluxer::dave::OutboundLane::CameraVideo;
        return true;
    case DAVE_EXT_OUTBOUND_LANE_SCREEN_VIDEO:
        lane = fluxer::dave::OutboundLane::ScreenVideo;
        return true;
    default:
        return false;
    }
}

DaveExtEncryptorResultCode outbound_encrypt_result(fluxer::dave::OutboundEncryptResult result)
{
    switch (result) {
    case fluxer::dave::OutboundEncryptResult::Success:
        return DAVE_EXT_ENCRYPTOR_RESULT_CODE_SUCCESS;
    case fluxer::dave::OutboundEncryptResult::EncryptionFailure:
        return DAVE_EXT_ENCRYPTOR_RESULT_CODE_ENCRYPTION_FAILURE;
    case fluxer::dave::OutboundEncryptResult::MissingKeyRatchet:
        return DAVE_EXT_ENCRYPTOR_RESULT_CODE_MISSING_KEY_RATCHET;
    case fluxer::dave::OutboundEncryptResult::MissingCryptor:
        return DAVE_EXT_ENCRYPTOR_RESULT_CODE_MISSING_CRYPTOR;
    case fluxer::dave::OutboundEncryptResult::TooManyAttempts:
        return DAVE_EXT_ENCRYPTOR_RESULT_CODE_TOO_MANY_ATTEMPTS;
    case fluxer::dave::OutboundEncryptResult::Busy:
        return DAVE_EXT_ENCRYPTOR_RESULT_CODE_BUSY;
    case fluxer::dave::OutboundEncryptResult::GenerationWindowExhausted:
        return DAVE_EXT_ENCRYPTOR_RESULT_CODE_GENERATION_WINDOW_EXHAUSTED;
    }
    std::abort();
}

::mlspp::bytes_ns::bytes secret_bytes(const uint8_t* data, size_t length)
{
    ::mlspp::bytes_ns::bytes secret(length);
    std::copy(data, data + length, secret.begin());
    return secret;
}

bool copy_to_output(const std::vector<uint8_t>& vector, uint8_t** data, size_t* length)
{
    if (data == nullptr || length == nullptr) {
        return false;
    }
    *data = nullptr;
    *length = 0;
    if (vector.empty()) {
        return true;
    }
    auto* buffer = reinterpret_cast<uint8_t*>(malloc(vector.size()));
    if (buffer == nullptr) {
        return false;
    }
    memcpy(buffer, vector.data(), vector.size());
    *data = buffer;
    *length = vector.size();
    return true;
}

bool copy_to_outputs(const std::vector<uint8_t>& first_vector,
                     uint8_t** first_data,
                     size_t* first_length,
                     const std::vector<uint8_t>& second_vector,
                     uint8_t** second_data,
                     size_t* second_length)
{
    if (!copy_to_output(first_vector, first_data, first_length)) {
        return false;
    }
    if (copy_to_output(second_vector, second_data, second_length)) {
        return true;
    }
    free(*first_data);
    *first_data = nullptr;
    *first_length = 0;
    return false;
}

void free_output(uint8_t** data, size_t* length)
{
    free(*data);
    *data = nullptr;
    *length = 0;
}

std::vector<uint8_t> flatten_refs(const std::set<::mlspp::bytes_ns::bytes>& refs,
                                  size_t expected_size)
{
    auto flattened = std::vector<uint8_t>();
    flattened.reserve(refs.size() * expected_size);
    for (const auto& ref : refs) {
        if (ref.size() != expected_size) {
            return {};
        }
        flattened.insert(flattened.end(), ref.begin(), ref.end());
    }
    return flattened;
}

std::vector<uint8_t> wrap_external_proposal(const ::mlspp::MLSMessage& message)
{
    auto out = ::mlspp::tls::ostream();
    out << false;
    out << std::vector<::mlspp::MLSMessage>{ message };
    return out.bytes();
}

std::vector<uint8_t> wrap_external_proposals(const std::vector<::mlspp::MLSMessage>& messages)
{
    auto out = ::mlspp::tls::ostream();
    out << false;
    out << messages;
    return out.bytes();
}

std::vector<uint8_t> wrap_empty_proposals()
{
    auto out = ::mlspp::tls::ostream();
    out << false;
    out << std::vector<::mlspp::MLSMessage>{};
    return out.bytes();
}

bool parse_key_package(const uint8_t* data, size_t length, ::mlspp::KeyPackage& keyPackage)
{
    if (data == nullptr || length == 0 || length > kMlsInputBytesMax) {
        return false;
    }
    auto buffer = std::vector<uint8_t>(data, data + length);
    ::mlspp::tls::istream stream(buffer);
    stream >> keyPackage;
    return stream.empty() && ::mlspp::tls::marshal(keyPackage) == buffer;
}

bool lists_cipher_suite(const ::mlspp::Capabilities& capabilities,
                        const ::mlspp::CipherSuite& suite)
{
    return std::find(capabilities.cipher_suites.begin(),
                     capabilities.cipher_suites.end(),
                     suite.cipher_suite()) != capabilities.cipher_suites.end();
}

bool lists_basic_credential(const ::mlspp::Capabilities& capabilities)
{
    return std::find(capabilities.credentials.begin(),
                     capabilities.credentials.end(),
                     ::mlspp::CredentialType::basic) != capabilities.credentials.end();
}

std::vector<::mlspp::Extension::Type> extension_types(const ::mlspp::ExtensionList& list)
{
    auto types = std::vector<::mlspp::Extension::Type>();
    types.reserve(list.extensions.size());
    for (const auto& extension : list.extensions) {
        types.push_back(extension.type);
    }
    return types;
}

::mlspp::ExtensionList dave_group_extension_types()
{
    auto extensions = ::mlspp::ExtensionList{};
    extensions.add(::mlspp::ExternalSendersExtension{});
    return extensions;
}

bool leaf_node_valid(const ::mlspp::LeafNode& leaf,
                     const ::mlspp::CipherSuite& suite,
                     const ::mlspp::ExtensionList& groupExtensions,
                     ::mlspp::LeafNodeSource source,
                     const std::optional<::mlspp::LeafNode::MemberBinding>& binding)
{
    return leaf.source() == source &&
           leaf.credential.type() == ::mlspp::CredentialType::basic &&
           lists_cipher_suite(leaf.capabilities, suite) &&
           lists_basic_credential(leaf.capabilities) &&
           leaf.verify_extension_support(groupExtensions) &&
           leaf.verify_extension_support(leaf.extensions) && leaf.verify(suite, binding);
}

bool key_package_valid(const ExternalSenderState& state, const ::mlspp::KeyPackage& keyPackage)
{
    const auto& leaf = keyPackage.leaf_node;
    const auto groupExtensions =
      discord::dave::mls::GroupExtensionsForProtocolVersion(state.version, state.external_sender);
    return keyPackage.version == ::mlspp::ProtocolVersion::mls10 &&
           keyPackage.cipher_suite == state.suite && keyPackage.init_key != leaf.encryption_key &&
           leaf_node_valid(
             leaf, state.suite, groupExtensions, ::mlspp::LeafNodeSource::key_package, std::nullopt) &&
           leaf.capabilities.extensions_supported(extension_types(keyPackage.extensions)) &&
           keyPackage.verify();
}

uint64_t basic_user_id(const ::mlspp::Credential& credential)
{
    if (credential.type() != ::mlspp::CredentialType::basic) {
        return 0;
    }
    const auto& identity = credential.get<::mlspp::BasicCredential>().identity;
    if (identity.size() != sizeof(uint64_t)) {
        return 0;
    }
    return discord::dave::mls::FromBigEndianBytes(identity);
}

struct Output {
    const std::vector<uint8_t>* vector;
    uint8_t** data;
    size_t* length;
};

bool copy_all_outputs(std::initializer_list<Output> outputs)
{
    for (const auto& output : outputs) {
        if (output.data == nullptr || output.length == nullptr) {
            return false;
        }
        *output.data = nullptr;
        *output.length = 0;
    }
    for (const auto& output : outputs) {
        if (!copy_to_output(*output.vector, output.data, output.length)) {
            for (const auto& written : outputs) {
                free_output(written.data, written.length);
            }
            return false;
        }
    }
    return true;
}


}

extern "C" {

DaveExtOutboundEncryptorHandle daveExtEncryptorCreate(void)
try {
    auto encryptor = std::make_unique<fluxer::dave::OutboundEncryptor>();
    return reinterpret_cast<DaveExtOutboundEncryptorHandle>(encryptor.release());
}
catch (...) {
    return nullptr;
}

void daveExtEncryptorDestroy(DaveExtOutboundEncryptorHandle encryptor)
{
    delete outbound_encryptor(encryptor);
}

int daveExtEncryptorSetKeyRatchet(DaveExtOutboundEncryptorHandle encryptor,
                                  DAVEKeyRatchetHandle keyRatchet)
try {
    if (encryptor == nullptr) {
        return -1;
    }
    if (keyRatchet == nullptr) {
        return -1;
    }
    auto ratchet = copy_key_ratchet(keyRatchet);
    return outbound_encryptor(encryptor)->SetFluxerKeyRatchet(std::move(ratchet)) ? 0 : -1;
}
catch (...) {
    return -1;
}

size_t daveExtEncryptorGetMaxCiphertextByteSize(DaveExtOutboundEncryptorHandle encryptor,
                                                DAVEMediaType mediaType,
                                                size_t frameLength)
try {
    if (encryptor == nullptr) {
        return 0;
    }
    if (!is_media_type(mediaType)) {
        return 0;
    }
    if (frameLength == 0) {
        return 0;
    }
    return outbound_encryptor(encryptor)->GetMaxCiphertextByteSize(
      static_cast<discord::dave::MediaType>(mediaType), frameLength);
}
catch (...) {
    return 0;
}

DaveExtEncryptorResultCode daveExtEncryptorEncrypt(DaveExtOutboundEncryptorHandle encryptor,
                                                   DaveExtOutboundLane lane,
                                                   DAVECodec codec,
                                                   uint32_t ssrc,
                                                   const uint8_t* frame,
                                                   size_t frameLength,
                                                   uint8_t* encryptedFrame,
                                                   size_t encryptedFrameCapacity,
                                                   size_t* bytesWritten)
try {
    if (bytesWritten == nullptr) {
        return DAVE_EXT_ENCRYPTOR_RESULT_CODE_ENCRYPTION_FAILURE;
    }
    *bytesWritten = 0;
    if (encryptor == nullptr) {
        return DAVE_EXT_ENCRYPTOR_RESULT_CODE_ENCRYPTION_FAILURE;
    }
    fluxer::dave::OutboundLane encrypt_lane{};
    if (!outbound_lane(lane, encrypt_lane)) {
        return DAVE_EXT_ENCRYPTOR_RESULT_CODE_ENCRYPTION_FAILURE;
    }
    if (!is_codec(codec)) {
        return DAVE_EXT_ENCRYPTOR_RESULT_CODE_ENCRYPTION_FAILURE;
    }
    if (ssrc == 0) {
        return DAVE_EXT_ENCRYPTOR_RESULT_CODE_ENCRYPTION_FAILURE;
    }
    if (frame == nullptr) {
        return DAVE_EXT_ENCRYPTOR_RESULT_CODE_ENCRYPTION_FAILURE;
    }
    if (frameLength == 0) {
        return DAVE_EXT_ENCRYPTOR_RESULT_CODE_ENCRYPTION_FAILURE;
    }
    if (encryptedFrame == nullptr) {
        return DAVE_EXT_ENCRYPTOR_RESULT_CODE_ENCRYPTION_FAILURE;
    }
    if (encryptedFrameCapacity == 0) {
        return DAVE_EXT_ENCRYPTOR_RESULT_CODE_ENCRYPTION_FAILURE;
    }
    auto frame_view = discord::dave::MakeArrayView(frame, frameLength);
    auto encrypted_view = discord::dave::MakeArrayView(encryptedFrame, encryptedFrameCapacity);
    auto result = outbound_encryptor(encryptor)->EncryptLane(
      encrypt_lane,
      static_cast<discord::dave::Codec>(codec),
      ssrc,
      frame_view,
      encrypted_view,
      bytesWritten);
    return outbound_encrypt_result(result);
}
catch (...) {
    if (bytesWritten != nullptr) {
        *bytesWritten = 0;
    }
    return DAVE_EXT_ENCRYPTOR_RESULT_CODE_ENCRYPTION_FAILURE;
}

DAVEDecryptorHandle daveExtDecryptorCreate(void)
try {
    return daveDecryptorCreate();
}
catch (...) {
    return nullptr;
}

int daveExtDecryptorTransitionToKeyRatchet(DAVEDecryptorHandle decryptor,
                                           DAVEKeyRatchetHandle keyRatchet)
try {
    if (decryptor == nullptr) {
        return -1;
    }
    if (keyRatchet == nullptr) {
        return -1;
    }
    daveDecryptorTransitionToKeyRatchet(decryptor, keyRatchet);
    return 0;
}
catch (...) {
    return -1;
}

size_t daveExtDecryptorGetMaxPlaintextByteSize(DAVEDecryptorHandle decryptor,
                                               DAVEMediaType mediaType,
                                               size_t encryptedFrameLength)
try {
    if (decryptor == nullptr) {
        return 0;
    }
    if (!is_media_type(mediaType)) {
        return 0;
    }
    if (!inbound_frame_size_valid(mediaType, encryptedFrameLength)) {
        return 0;
    }
    return daveDecryptorGetMaxPlaintextByteSize(decryptor, mediaType, encryptedFrameLength);
}
catch (...) {
    return 0;
}

DAVEDecryptorResultCode daveExtDecryptorDecrypt(DAVEDecryptorHandle decryptor,
                                                DAVEMediaType mediaType,
                                                const uint8_t* encryptedFrame,
                                                size_t encryptedFrameLength,
                                                uint8_t* frame,
                                                size_t frameCapacity,
                                                size_t* bytesWritten)
try {
    if (bytesWritten == nullptr) {
        return DAVE_DECRYPTOR_RESULT_CODE_DECRYPTION_FAILURE;
    }
    *bytesWritten = 0;
    if (decryptor == nullptr) {
        return DAVE_DECRYPTOR_RESULT_CODE_DECRYPTION_FAILURE;
    }
    if (!is_media_type(mediaType)) {
        return DAVE_DECRYPTOR_RESULT_CODE_DECRYPTION_FAILURE;
    }
    if (encryptedFrame == nullptr) {
        return DAVE_DECRYPTOR_RESULT_CODE_DECRYPTION_FAILURE;
    }
    if (!inbound_frame_size_valid(mediaType, encryptedFrameLength)) {
        return DAVE_DECRYPTOR_RESULT_CODE_DECRYPTION_FAILURE;
    }
    if (frame == nullptr) {
        return DAVE_DECRYPTOR_RESULT_CODE_DECRYPTION_FAILURE;
    }
    if (frameCapacity == 0) {
        return DAVE_DECRYPTOR_RESULT_CODE_DECRYPTION_FAILURE;
    }
    if (frameCapacity < encryptedFrameLength) {
        return DAVE_DECRYPTOR_RESULT_CODE_DECRYPTION_FAILURE;
    }
    return daveDecryptorDecrypt(decryptor,
                                mediaType,
                                encryptedFrame,
                                encryptedFrameLength,
                                frame,
                                frameCapacity,
                                bytesWritten);
}
catch (...) {
    if (bytesWritten != nullptr) {
        *bytesWritten = 0;
    }
    return DAVE_DECRYPTOR_RESULT_CODE_DECRYPTION_FAILURE;
}

DAVEKeyRatchetHandle daveExtKeyRatchetCreate(uint16_t version,
                                             const uint8_t* baseSecret,
                                             size_t baseSecretLength)
try {
    if (!signature_key_version_valid(version) || baseSecret == nullptr ||
        baseSecretLength != DAVE_EXT_KEY_RATCHET_SECRET_BYTES) {
        return nullptr;
    }
    auto suite = discord::dave::mls::CiphersuiteForProtocolVersion(version);
    auto secret = secret_bytes(baseSecret, baseSecretLength);
    auto ratchet = std::make_unique<discord::dave::MlsKeyRatchet>(suite, std::move(secret));
    return reinterpret_cast<DAVEKeyRatchetHandle>(ratchet.release());
}
catch (...) {
    return nullptr;
}

DAVEKeyRatchetHandle daveExtKeyRatchetCreateForSuite(uint16_t cipherSuite,
                                                     const uint8_t* baseSecret,
                                                     size_t baseSecretLength)
try {
    if (baseSecret == nullptr || baseSecretLength != DAVE_EXT_KEY_RATCHET_SECRET_BYTES) {
        return nullptr;
    }
    auto suite = discord::dave::mls::CiphersuiteForProtocolVersion(
      discord::dave::MaxSupportedProtocolVersion());
    if (static_cast<uint16_t>(suite.cipher_suite()) != cipherSuite) {
        return nullptr;
    }
    auto secret = secret_bytes(baseSecret, baseSecretLength);
    auto ratchet = std::make_unique<discord::dave::MlsKeyRatchet>(suite, std::move(secret));
    return reinterpret_cast<DAVEKeyRatchetHandle>(ratchet.release());
}
catch (...) {
    return nullptr;
}

int daveExtKeyRatchetExport(DAVEKeyRatchetHandle keyRatchet,
                            uint16_t* cipherSuite,
                            uint8_t* baseSecret,
                            size_t baseSecretLength)
try {
    if (keyRatchet == nullptr || cipherSuite == nullptr || baseSecret == nullptr ||
        baseSecretLength != DAVE_EXT_KEY_RATCHET_SECRET_BYTES) {
        return -1;
    }
    auto* ratchet = reinterpret_cast<discord::dave::MlsKeyRatchet*>(keyRatchet);
    auto const& hash = ratchet->GetHashRatchet();
    if (hash.next_generation != 0 || hash.next_secret.size() != baseSecretLength) {
        return -1;
    }
    *cipherSuite = static_cast<uint16_t>(hash.suite.cipher_suite());
    std::copy(hash.next_secret.begin(), hash.next_secret.end(), baseSecret);
    return 0;
}
catch (...) {
    return -1;
}

static DaveExtExternalSenderHandle external_sender_handle(uint16_t version,
                                                          uint64_t userId,
                                                          ::mlspp::SignaturePrivateKey signer)
{
    auto suite = discord::dave::mls::CiphersuiteForProtocolVersion(version);
    auto credential =
      discord::dave::mls::CreateUserCredential(std::to_string(userId), version);
    auto public_key = signer.public_key;
    auto state = std::make_unique<ExternalSenderState>(ExternalSenderState{
      version,
      suite,
      std::move(signer),
      ::mlspp::ExternalSender{ std::move(public_key), credential },
    });
    return reinterpret_cast<DaveExtExternalSenderHandle>(state.release());
}

DaveExtExternalSenderHandle daveExtExternalSenderCreate(uint16_t version, uint64_t userId)
try {
    auto suite = discord::dave::mls::CiphersuiteForProtocolVersion(version);
    return external_sender_handle(version, userId, ::mlspp::SignaturePrivateKey::generate(suite));
}
catch (...) {
    return nullptr;
}

int daveExtExternalSenderExport(DaveExtExternalSenderHandle handle,
                                uint8_t** privateKey,
                                size_t* privateKeyLength)
try {
    if (privateKey == nullptr || privateKeyLength == nullptr) {
        return -1;
    }
    *privateKey = nullptr;
    *privateKeyLength = 0;
    const auto* state = reinterpret_cast<ExternalSenderState*>(handle);
    if (state == nullptr || state->signer.data.empty() ||
        state->signer.data.size() > kSignaturePrivateKeyBytesMax) {
        return -1;
    }
    auto* buffer = reinterpret_cast<uint8_t*>(malloc(state->signer.data.size()));
    if (buffer == nullptr) {
        return -1;
    }
    std::copy(state->signer.data.begin(), state->signer.data.end(), buffer);
    *privateKey = buffer;
    *privateKeyLength = state->signer.data.size();
    return 0;
}
catch (...) {
    return -1;
}

DaveExtExternalSenderHandle daveExtExternalSenderImport(uint16_t version,
                                                        uint64_t userId,
                                                        const uint8_t* privateKey,
                                                        size_t privateKeyLength)
try {
    if (!signature_key_version_valid(version) || userId == 0 || privateKey == nullptr ||
        privateKeyLength == 0 || privateKeyLength > kSignaturePrivateKeyBytesMax) {
        return nullptr;
    }
    auto suite = discord::dave::mls::CiphersuiteForProtocolVersion(version);
    auto data = secret_bytes(privateKey, privateKeyLength);
    auto signer = ::mlspp::SignaturePrivateKey::parse(suite, data);
    if (signer.public_key.data.empty()) {
        return nullptr;
    }
    return external_sender_handle(version, userId, std::move(signer));
}
catch (...) {
    return nullptr;
}

void daveExtExternalSenderDestroy(DaveExtExternalSenderHandle handle)
{
    delete reinterpret_cast<ExternalSenderState*>(handle);
}

void daveExtExternalSenderMarshalledPackage(DaveExtExternalSenderHandle handle,
                                            uint8_t** package,
                                            size_t* length)
try {
    auto state = reinterpret_cast<ExternalSenderState*>(handle);
    if (state == nullptr) {
        copy_to_output({}, package, length);
        return;
    }
    auto marshalled = ::mlspp::tls::marshal(state->external_sender);
    copy_to_output(marshalled, package, length);
}
catch (...) {
    copy_to_output({}, package, length);
}

int daveExtExternalSenderEmptyProposals(DaveExtExternalSenderHandle handle,
                                        uint8_t** proposals,
                                        size_t* proposalsLength)
try {
    const auto* state = reinterpret_cast<ExternalSenderState*>(handle);
    if (state == nullptr) {
        return -1;
    }
    auto wrapped = wrap_empty_proposals();
    if (wrapped.empty()) {
        return -1;
    }
    return copy_to_output(wrapped, proposals, proposalsLength) ? 0 : -1;
}
catch (...) {
    return -1;
}

int daveExtExternalSenderAddProposal(DaveExtExternalSenderHandle handle,
                                     uint64_t groupId,
                                     uint64_t epoch,
                                     uint64_t expectedUserId,
                                     const uint8_t* keyPackage,
                                     size_t keyPackageLength,
                                     uint8_t** proposals,
                                     size_t* proposalsLength)
try {
    const auto* state = reinterpret_cast<ExternalSenderState*>(handle);
    if (state == nullptr || expectedUserId == 0 || keyPackage == nullptr ||
        keyPackageLength == 0 || keyPackageLength > kMlsInputBytesMax) {
        return -1;
    }

    auto parsed = ::mlspp::KeyPackage{};
    if (!parse_key_package(keyPackage, keyPackageLength, parsed) ||
        basic_user_id(parsed.leaf_node.credential) != expectedUserId ||
        !key_package_valid(*state, parsed)) {
        return -1;
    }

    auto proposal = ::mlspp::Proposal{ ::mlspp::Add{ std::move(parsed) } };
    auto groupIdBytes = discord::dave::mls::BigEndianBytesFrom(groupId);
    auto message = ::mlspp::external_proposal(state->suite,
                                              groupIdBytes,
                                              ::mlspp::epoch_t{ epoch },
                                              proposal,
                                              kExternalSenderIndex,
                                              state->signer);
    auto wrapped = wrap_external_proposal(message);
    return copy_to_output(wrapped, proposals, proposalsLength) ? 0 : -1;
}
catch (...) {
    return -1;
}

int daveExtExternalSenderRemoveProposal(DaveExtExternalSenderHandle handle,
                                        uint64_t groupId,
                                        uint64_t epoch,
                                        uint32_t removedLeafIndex,
                                        uint8_t** proposals,
                                        size_t* proposalsLength)
try {
    const auto* state = reinterpret_cast<ExternalSenderState*>(handle);
    if (state == nullptr) {
        return -1;
    }

    auto proposal = ::mlspp::Proposal{ ::mlspp::Remove{ ::mlspp::LeafIndex{ removedLeafIndex } } };
    auto groupIdBytes = discord::dave::mls::BigEndianBytesFrom(groupId);

    auto message = ::mlspp::external_proposal(state->suite,
                                              groupIdBytes,
                                              ::mlspp::epoch_t{ epoch },
                                              proposal,
                                              kExternalSenderIndex,
                                              state->signer);

    auto wrapped = wrap_external_proposal(message);
    return copy_to_output(wrapped, proposals, proposalsLength) ? 0 : -1;
}
catch (...) {
    return -1;
}

int daveExtExternalSenderProposalMetadata(DaveExtExternalSenderHandle handle,
                                          const uint8_t* proposals,
                                          size_t proposalsLength,
                                          uint8_t** proposalRefs,
                                          size_t* proposalRefsLength,
                                          uint8_t** welcomeRefs,
                                          size_t* welcomeRefsLength)
try {
    const auto* state = reinterpret_cast<ExternalSenderState*>(handle);
    if (state == nullptr || proposals == nullptr || proposalsLength == 0 ||
        proposalsLength > kMlsInputBytesMax) {
        return -1;
    }
    auto buffer = std::vector<uint8_t>(proposals, proposals + proposalsLength);
    ::mlspp::tls::istream stream(buffer);
    bool isRevoke = false;
    stream >> isRevoke;
    if (isRevoke) {
        return -1;
    }
    std::vector<::mlspp::MLSMessage> messages;
    stream >> messages;
    if (!stream.empty()) {
        return -1;
    }

    std::set<::mlspp::ProposalRef> proposalRefSet;
    std::set<::mlspp::KeyPackageRef> welcomeRefSet;
    for (const auto& message : messages) {
        if (message.version != ::mlspp::ProtocolVersion::mls10 ||
            message.wire_format() != ::mlspp::WireFormat::mls_public_message) {
            return -1;
        }
        const auto& publicMessage = var::get<::mlspp::PublicMessage>(message.message);
        const auto authenticatedContent = publicMessage.authenticated_content();
        if (authenticatedContent.content.content_type() != ::mlspp::ContentType::proposal ||
            authenticatedContent.content.sender.sender_type() != ::mlspp::SenderType::external) {
            return -1;
        }
        if (!proposalRefSet.insert(state->suite.ref(authenticatedContent)).second) {
            return -1;
        }
        const auto& proposal = var::get<::mlspp::Proposal>(authenticatedContent.content.content);
        if (proposal.proposal_type() == ::mlspp::ProposalType::add) {
            const auto& add = var::get<::mlspp::Add>(proposal.content);
            if (!welcomeRefSet.insert(add.key_package.ref()).second) {
                return -1;
            }
        }
    }
    const auto refSize = state->suite.secret_size();
    auto proposalRefBytes = flatten_refs(proposalRefSet, refSize);
    auto welcomeRefBytes = flatten_refs(welcomeRefSet, refSize);
    if ((!proposalRefSet.empty() && proposalRefBytes.empty()) ||
        (!welcomeRefSet.empty() && welcomeRefBytes.empty())) {
        return -1;
    }
    return copy_to_outputs(proposalRefBytes,
                           proposalRefs,
                           proposalRefsLength,
                           welcomeRefBytes,
                           welcomeRefs,
                           welcomeRefsLength)
             ? 0
             : -1;
}
catch (...) {
    return -1;
}

int daveExtExternalSenderMergeProposals(DaveExtExternalSenderHandle handle,
                                        const uint8_t* const* proposalSets,
                                        const size_t* proposalSetLengths,
                                        size_t proposalSetCount,
                                        uint8_t** proposals,
                                        size_t* proposalsLength)
try {
    const auto* state = reinterpret_cast<ExternalSenderState*>(handle);
    if (state == nullptr || proposalSets == nullptr || proposalSetLengths == nullptr ||
        proposalSetCount == 0 || proposalSetCount > kProposalSetsMax) {
        return -1;
    }
    size_t totalInputBytes = 0;
    std::vector<::mlspp::MLSMessage> merged;
    merged.reserve(proposalSetCount);
    for (size_t index = 0; index < proposalSetCount; index++) {
        const auto* data = proposalSets[index];
        const auto length = proposalSetLengths[index];
        if (data == nullptr || length == 0 || length > kMlsInputBytesMax ||
            totalInputBytes > kMlsInputBytesMax - length) {
            return -1;
        }
        totalInputBytes += length;
        auto buffer = std::vector<uint8_t>(data, data + length);
        ::mlspp::tls::istream stream(buffer);
        bool isRevoke = false;
        stream >> isRevoke;
        if (isRevoke) {
            return -1;
        }
        std::vector<::mlspp::MLSMessage> messages;
        stream >> messages;
        if (!stream.empty() || messages.empty() || messages.size() > kProposalSetsMax ||
            merged.size() > kProposalSetsMax - messages.size()) {
            return -1;
        }
        for (const auto& message : messages) {
            if (message.version != ::mlspp::ProtocolVersion::mls10 ||
                message.wire_format() != ::mlspp::WireFormat::mls_public_message) {
                return -1;
            }
            const auto& publicMessage = var::get<::mlspp::PublicMessage>(message.message);
            const auto authenticatedContent = publicMessage.authenticated_content();
            if (authenticatedContent.content.content_type() != ::mlspp::ContentType::proposal ||
                authenticatedContent.content.sender.sender_type() !=
                  ::mlspp::SenderType::external) {
                return -1;
            }
            merged.push_back(message);
        }
    }
    auto wrapped = wrap_external_proposals(merged);
    if (wrapped.empty() || wrapped.size() > kMlsInputBytesMax) {
        return -1;
    }
    return copy_to_output(wrapped, proposals, proposalsLength) ? 0 : -1;
}
catch (...) {
    return -1;
}

int daveExtSplitCommitWelcome(uint16_t protocolVersion,
                              const uint8_t* commitWelcome,
                              size_t commitWelcomeLength,
                              uint8_t** commit,
                              size_t* commitLength,
                              uint8_t** welcome,
                              size_t* welcomeLength,
                              uint64_t* groupId,
                              uint64_t* epoch,
                              uint64_t* senderLeafIndex,
                              uint32_t* proposalCount,
                              uint8_t** proposalRefs,
                              size_t* proposalRefsLength,
                              uint8_t** welcomeRefs,
                              size_t* welcomeRefsLength,
                              DaveExtPathLeaf* pathLeaf,
                              uint8_t** pathSignatureKey,
                              size_t* pathSignatureKeyLength,
                              uint8_t** pathEncryptionKey,
                              size_t* pathEncryptionKeyLength)
try {
    if (commitWelcome == nullptr || commitWelcomeLength == 0 ||
        commitWelcomeLength > kMlsTransitionInputBytesMax || groupId == nullptr ||
        epoch == nullptr || senderLeafIndex == nullptr || proposalCount == nullptr ||
        proposalRefs == nullptr || proposalRefsLength == nullptr || welcomeRefs == nullptr ||
        welcomeRefsLength == nullptr || pathLeaf == nullptr || pathSignatureKey == nullptr ||
        pathSignatureKeyLength == nullptr || pathEncryptionKey == nullptr ||
        pathEncryptionKeyLength == nullptr || !signature_key_version_valid(protocolVersion)) {
        return -1;
    }
    *groupId = 0;
    *epoch = 0;
    *senderLeafIndex = UINT64_MAX;
    *proposalCount = 0;
    *pathLeaf = DaveExtPathLeaf{ 0, 0, 0 };
    const auto suite = discord::dave::mls::CiphersuiteForProtocolVersion(protocolVersion);

    auto buffer = std::vector<uint8_t>(commitWelcome, commitWelcome + commitWelcomeLength);
    ::mlspp::tls::istream stream(buffer);

    ::mlspp::MLSMessage commitMessage;
    stream >> commitMessage;
    if (commitMessage.version != ::mlspp::ProtocolVersion::mls10 ||
        commitMessage.wire_format() != ::mlspp::WireFormat::mls_public_message) {
        return -1;
    }
    const auto& publicMessage = var::get<::mlspp::PublicMessage>(commitMessage.message);
    const auto authenticatedContent = publicMessage.authenticated_content();
    const auto senderType = authenticatedContent.content.sender.sender_type();
    if (authenticatedContent.content.group_id.size() != sizeof(uint64_t) ||
        discord::dave::mls::FromBigEndianBytes(authenticatedContent.content.group_id) == 0 ||
        senderType != ::mlspp::SenderType::member ||
        authenticatedContent.content.content_type() != ::mlspp::ContentType::commit ||
        authenticatedContent.auth.content_type != ::mlspp::ContentType::commit ||
        !authenticatedContent.auth.confirmation_tag.has_value() ||
        authenticatedContent.auth.confirmation_tag->empty()) {
        return -1;
    }
    const auto& commitContent = var::get<::mlspp::Commit>(authenticatedContent.content.content);
    std::set<::mlspp::ProposalRef> proposalRefSet;
    for (const auto& proposalOrRef : commitContent.proposals) {
        if (::mlspp::tls::variant<::mlspp::ProposalOrRefType>::type(proposalOrRef.content) !=
            ::mlspp::ProposalOrRefType::reference) {
            return -1;
        }
        const auto& proposalRef = var::get<::mlspp::ProposalRef>(proposalOrRef.content);
        if (!proposalRefSet.insert(proposalRef).second) {
            return -1;
        }
    }
    const auto senderIndex =
      var::get<::mlspp::MemberSender>(authenticatedContent.content.sender.sender).sender;
    auto pathSignatureKeyBytes = std::vector<uint8_t>();
    auto pathEncryptionKeyBytes = std::vector<uint8_t>();
    auto path = DaveExtPathLeaf{ 0, 0, 0 };
    if (commitContent.path.has_value()) {
        const auto& leaf = commitContent.path->leaf_node;
        const auto binding = ::mlspp::LeafNode::MemberBinding{
            authenticatedContent.content.group_id,
            senderIndex,
        };
        path.present = 1;
        path.valid = leaf_node_valid(leaf,
                                     suite,
                                     dave_group_extension_types(),
                                     ::mlspp::LeafNodeSource::commit,
                                     binding)
                       ? 1
                       : 0;
        path.userId = basic_user_id(leaf.credential);
        pathSignatureKeyBytes = leaf.signature_key.data.as_vec();
        pathEncryptionKeyBytes = leaf.encryption_key.data.as_vec();
    }
    auto commitBytes = ::mlspp::tls::marshal(commitMessage);
    auto proposalRefBytes = flatten_refs(proposalRefSet, kMlsReferenceBytes);
    if (!proposalRefSet.empty() && proposalRefBytes.empty()) {
        return -1;
    }

    std::vector<uint8_t> welcomeBytes;
    std::set<::mlspp::KeyPackageRef> welcomeRefSet;
    if (!stream.empty()) {
        ::mlspp::Welcome welcomeMessage;
        stream >> welcomeMessage;
        if (welcomeMessage.cipher_suite != suite) {
            return -1;
        }
        for (const auto& secret : welcomeMessage.secrets) {
            if (secret.new_member.size() != kMlsReferenceBytes ||
                !welcomeRefSet.insert(secret.new_member).second) {
                return -1;
            }
        }
        welcomeBytes = ::mlspp::tls::marshal(welcomeMessage);
    }
    if (!stream.empty()) {
        return -1;
    }

    auto welcomeRefBytes = flatten_refs(welcomeRefSet, kMlsReferenceBytes);
    if (!welcomeRefSet.empty() && welcomeRefBytes.empty()) {
        return -1;
    }
    if (!copy_all_outputs({
          { &commitBytes, commit, commitLength },
          { &welcomeBytes, welcome, welcomeLength },
          { &proposalRefBytes, proposalRefs, proposalRefsLength },
          { &welcomeRefBytes, welcomeRefs, welcomeRefsLength },
          { &pathSignatureKeyBytes, pathSignatureKey, pathSignatureKeyLength },
          { &pathEncryptionKeyBytes, pathEncryptionKey, pathEncryptionKeyLength },
        })) {
        return -1;
    }
    *groupId = discord::dave::mls::FromBigEndianBytes(authenticatedContent.content.group_id);
    *epoch = authenticatedContent.content.epoch;
    *senderLeafIndex = senderIndex.val;
    *proposalCount = static_cast<uint32_t>(proposalRefSet.size());
    *pathLeaf = path;
    return 0;
}
catch (...) {
    return -1;
}

DaveExtSignatureKeyHandle daveExtSignatureKeyCreate(uint16_t version)
try {
    if (!signature_key_version_valid(version)) {
        return nullptr;
    }
    auto suite = discord::dave::mls::CiphersuiteForProtocolVersion(version);
    auto state = std::make_unique<SignatureKeyState>();
    state->version = version;
    state->key = std::make_shared<::mlspp::SignaturePrivateKey>(
      ::mlspp::SignaturePrivateKey::generate(suite));
    return reinterpret_cast<DaveExtSignatureKeyHandle>(state.release());
}
catch (...) {
    return nullptr;
}

DaveExtSignatureKeyHandle daveExtSignatureKeyImport(uint16_t version,
                                                    const uint8_t* privateKey,
                                                    size_t privateKeyLength)
try {
    if (!signature_key_version_valid(version)) {
        return nullptr;
    }
    if (privateKey == nullptr || privateKeyLength == 0 ||
        privateKeyLength > kSignaturePrivateKeyBytesMax) {
        return nullptr;
    }
    auto suite = discord::dave::mls::CiphersuiteForProtocolVersion(version);
    auto data = secret_bytes(privateKey, privateKeyLength);
    auto state = std::make_unique<SignatureKeyState>();
    state->version = version;
    state->key = std::make_shared<::mlspp::SignaturePrivateKey>(
      ::mlspp::SignaturePrivateKey::parse(suite, data));
    return reinterpret_cast<DaveExtSignatureKeyHandle>(state.release());
}
catch (...) {
    return nullptr;
}

int daveExtSignatureKeyExport(DaveExtSignatureKeyHandle key,
                              uint8_t** privateKey,
                              size_t* privateKeyLength)
try {
    if (privateKey == nullptr || privateKeyLength == nullptr) {
        return -1;
    }
    *privateKey = nullptr;
    *privateKeyLength = 0;
    auto* state = signature_key(key);
    if (state == nullptr || !state->key || state->key->data.empty()) {
        return -1;
    }
    return copy_to_output(state->key->data.as_vec(), privateKey, privateKeyLength) ? 0 : -1;
}
catch (...) {
    return -1;
}

int daveExtSignatureKeyPublicKey(DaveExtSignatureKeyHandle key,
                                 uint8_t** publicKey,
                                 size_t* publicKeyLength)
try {
    if (publicKey == nullptr || publicKeyLength == nullptr) {
        return -1;
    }
    *publicKey = nullptr;
    *publicKeyLength = 0;
    auto* state = signature_key(key);
    if (state == nullptr || !state->key || state->key->public_key.data.empty()) {
        return -1;
    }
    return copy_to_output(state->key->public_key.data.as_vec(), publicKey, publicKeyLength) ? 0
                                                                                            : -1;
}
catch (...) {
    return -1;
}

int daveExtSignatureKeySelfSign(DaveExtSignatureKeyHandle key,
                                const char* staticClientSessionId,
                                uint8_t** signature,
                                size_t* signatureLength)
try {
    if (signature == nullptr || signatureLength == nullptr) {
        return -1;
    }
    *signature = nullptr;
    *signatureLength = 0;
    auto* state = signature_key(key);
    if (state == nullptr || !state->key || staticClientSessionId == nullptr) {
        return -1;
    }
    auto suite = discord::dave::mls::CiphersuiteForProtocolVersion(state->version);
    auto signed_bytes = discord::dave::mls::StaticClientSelfSignature(
      suite, *state->key, std::string(staticClientSessionId));
    return copy_to_output(signed_bytes.as_vec(), signature, signatureLength) ? 0 : -1;
}
catch (...) {
    return -1;
}

void daveExtSignatureKeyDestroy(DaveExtSignatureKeyHandle key)
{
    delete signature_key(key);
}

int daveExtSessionInitWithKey(DAVESessionHandle session,
                              uint16_t version,
                              uint64_t groupId,
                              const char* selfUserId,
                              DaveExtSignatureKeyHandle key)
try {
    if (session == nullptr || selfUserId == nullptr) {
        return -1;
    }
    auto* state = signature_key(key);
    if (state == nullptr || !state->key) {
        return -1;
    }
    if (!signature_key_version_valid(version) ||
        discord::dave::mls::CiphersuiteIDForProtocolVersion(version) !=
          discord::dave::mls::CiphersuiteIDForProtocolVersion(state->version)) {
        return -1;
    }
    auto self_user_id = std::string(selfUserId);
    if (self_user_id.empty()) {
        return -1;
    }
    auto shared_key = state->key;
    reinterpret_cast<discord::dave::mls::ISession*>(session)->Init(
      version, groupId, self_user_id, shared_key);
    return 0;
}
catch (...) {
    return -1;
}

int daveExtKeyPackageSignaturePublicKey(const uint8_t* keyPackage,
                                        size_t keyPackageLength,
                                        uint8_t** publicKey,
                                        size_t* publicKeyLength)
try {
    if (publicKey == nullptr || publicKeyLength == nullptr) {
        return -1;
    }
    *publicKey = nullptr;
    *publicKeyLength = 0;
    if (keyPackage == nullptr || keyPackageLength == 0 || keyPackageLength > kMlsInputBytesMax) {
        return -1;
    }
    auto package = ::mlspp::KeyPackage{};
    if (!parse_key_package(keyPackage, keyPackageLength, package)) {
        return -1;
    }
    const auto& signature_key = package.leaf_node.signature_key.data;
    if (signature_key.empty()) {
        return -1;
    }
    return copy_to_output(signature_key.as_vec(), publicKey, publicKeyLength) ? 0 : -1;
}
catch (...) {
    copy_to_output({}, publicKey, publicKeyLength);
    return -1;
}

int daveExtKeyPackageLeafKeys(const uint8_t* keyPackage,
                              size_t keyPackageLength,
                              uint8_t** signatureKey,
                              size_t* signatureKeyLength,
                              uint8_t** encryptionKey,
                              size_t* encryptionKeyLength)
try {
    if (signatureKey == nullptr || signatureKeyLength == nullptr || encryptionKey == nullptr ||
        encryptionKeyLength == nullptr) {
        return -1;
    }
    *signatureKey = nullptr;
    *signatureKeyLength = 0;
    *encryptionKey = nullptr;
    *encryptionKeyLength = 0;
    auto package = ::mlspp::KeyPackage{};
    if (!parse_key_package(keyPackage, keyPackageLength, package)) {
        return -1;
    }
    const auto signature = package.leaf_node.signature_key.data.as_vec();
    const auto encryption = package.leaf_node.encryption_key.data.as_vec();
    if (signature.empty() || encryption.empty()) {
        return -1;
    }
    return copy_all_outputs({
             { &signature, signatureKey, signatureKeyLength },
             { &encryption, encryptionKey, encryptionKeyLength },
           })
             ? 0
             : -1;
}
catch (...) {
    if (signatureKey != nullptr && signatureKeyLength != nullptr) {
        free_output(signatureKey, signatureKeyLength);
    }
    if (encryptionKey != nullptr && encryptionKeyLength != nullptr) {
        free_output(encryptionKey, encryptionKeyLength);
    }
    return -1;
}

int daveExtWelcomeForMembers(uint16_t protocolVersion,
                             const uint8_t* welcome,
                             size_t welcomeLength,
                             const uint8_t* newMembers,
                             size_t newMemberCount,
                             uint8_t** welcomes,
                             size_t* welcomeLengths)
try {
    if (welcomes == nullptr || welcomeLengths == nullptr) {
        return -1;
    }
    for (size_t index = 0; index < newMemberCount; index++) {
        welcomes[index] = nullptr;
        welcomeLengths[index] = 0;
    }
    if (!signature_key_version_valid(protocolVersion) || welcome == nullptr ||
        welcomeLength == 0 || welcomeLength > kMlsTransitionInputBytesMax ||
        newMembers == nullptr || newMemberCount == 0 || newMemberCount > kProposalSetsMax) {
        return -1;
    }
    auto buffer = std::vector<uint8_t>(welcome, welcome + welcomeLength);
    ::mlspp::tls::istream stream(buffer);
    ::mlspp::Welcome parsed;
    stream >> parsed;
    if (!stream.empty() ||
        parsed.cipher_suite != discord::dave::mls::CiphersuiteForProtocolVersion(protocolVersion)) {
        return -1;
    }
    auto trimmed = parsed;
    for (size_t index = 0; index < newMemberCount; index++) {
        const auto* reference = newMembers + index * kMlsReferenceBytes;
        const auto newMember = ::mlspp::bytes_ns::bytes(
          std::vector<uint8_t>(reference, reference + kMlsReferenceBytes));
        auto found = std::find_if(parsed.secrets.begin(),
                                  parsed.secrets.end(),
                                  [&](const auto& secret) { return secret.new_member == newMember; });
        if (found == parsed.secrets.end()) {
            for (size_t written = 0; written < index; written++) {
                free_output(&welcomes[written], &welcomeLengths[written]);
            }
            return -1;
        }
        trimmed.secrets = { *found };
        if (!copy_to_output(::mlspp::tls::marshal(trimmed), &welcomes[index], &welcomeLengths[index])) {
            for (size_t written = 0; written < index; written++) {
                free_output(&welcomes[written], &welcomeLengths[written]);
            }
            return -1;
        }
    }
    return 0;
}
catch (...) {
    if (welcomes != nullptr && welcomeLengths != nullptr) {
        for (size_t index = 0; index < newMemberCount; index++) {
            free_output(&welcomes[index], &welcomeLengths[index]);
        }
    }
    return -1;
}

int daveExtRandomBytes(uint8_t* bytes, size_t length)
{
    if (bytes == nullptr || length > static_cast<size_t>(INT_MAX)) {
        return -1;
    }
    return RAND_bytes(bytes, static_cast<int>(length)) == 1 ? 0 : -1;
}

int daveExtWelcomeMerge(const uint8_t* const* welcomes,
                        const size_t* welcomeLengths,
                        size_t welcomeCount,
                        uint8_t** merged,
                        size_t* mergedLength)
try {
    if (merged == nullptr || mergedLength == nullptr) {
        return -1;
    }
    *merged = nullptr;
    *mergedLength = 0;
    if (welcomes == nullptr || welcomeLengths == nullptr || welcomeCount < 2 ||
        welcomeCount > kProposalSetsMax) {
        return -1;
    }
    std::optional<::mlspp::Welcome> combined;
    std::set<::mlspp::KeyPackageRef> members;
    for (size_t index = 0; index < welcomeCount; index++) {
        if (welcomes[index] == nullptr || welcomeLengths[index] == 0 ||
            welcomeLengths[index] > kMlsTransitionInputBytesMax) {
            return -1;
        }
        auto buffer =
          std::vector<uint8_t>(welcomes[index], welcomes[index] + welcomeLengths[index]);
        ::mlspp::tls::istream stream(buffer);
        ::mlspp::Welcome parsed;
        stream >> parsed;
        if (!stream.empty() || parsed.secrets.size() != 1 ||
            !members.insert(parsed.secrets.front().new_member).second) {
            return -1;
        }
        if (!combined) {
            combined = std::move(parsed);
            continue;
        }
        if (parsed.cipher_suite != combined->cipher_suite ||
            parsed.encrypted_group_info != combined->encrypted_group_info) {
            return -1;
        }
        combined->secrets.push_back(parsed.secrets.front());
    }
    auto bytes = ::mlspp::tls::marshal(*combined);
    if (bytes.size() > kMlsTransitionInputBytesMax) {
        return -1;
    }
    return copy_to_output(bytes, merged, mergedLength) ? 0 : -1;
}
catch (...) {
    if (merged != nullptr && mergedLength != nullptr) {
        free_output(merged, mergedLength);
    }
    return -1;
}

int daveExtWelcomeSplit(const uint8_t* welcome,
                        size_t welcomeLength,
                        size_t welcomeCount,
                        uint8_t** welcomes,
                        size_t* welcomeLengths)
try {
    if (welcomes == nullptr || welcomeLengths == nullptr) {
        return -1;
    }
    for (size_t index = 0; index < welcomeCount; index++) {
        welcomes[index] = nullptr;
        welcomeLengths[index] = 0;
    }
    if (welcome == nullptr || welcomeLength == 0 || welcomeLength > kMlsTransitionInputBytesMax ||
        welcomeCount < 2 || welcomeCount > kProposalSetsMax) {
        return -1;
    }
    auto buffer = std::vector<uint8_t>(welcome, welcome + welcomeLength);
    ::mlspp::tls::istream stream(buffer);
    ::mlspp::Welcome parsed;
    stream >> parsed;
    if (!stream.empty() || parsed.secrets.size() != welcomeCount) {
        return -1;
    }
    std::set<::mlspp::KeyPackageRef> members;
    auto trimmed = parsed;
    for (size_t index = 0; index < welcomeCount; index++) {
        const auto& secret = parsed.secrets[index];
        if (!members.insert(secret.new_member).second) {
            for (size_t written = 0; written < index; written++) {
                free_output(&welcomes[written], &welcomeLengths[written]);
            }
            return -1;
        }
        trimmed.secrets = { secret };
        if (!copy_to_output(::mlspp::tls::marshal(trimmed), &welcomes[index], &welcomeLengths[index])) {
            for (size_t written = 0; written < index; written++) {
                free_output(&welcomes[written], &welcomeLengths[written]);
            }
            return -1;
        }
    }
    return 0;
}
catch (...) {
    if (welcomes != nullptr && welcomeLengths != nullptr) {
        for (size_t index = 0; index < welcomeCount; index++) {
            free_output(&welcomes[index], &welcomeLengths[index]);
        }
    }
    return -1;
}

int daveExtCipherSuiteSupported(uint16_t cipherSuite)
{
    return fluxer::dave::CipherSuiteSupported(cipherSuite) ? 1 : 0;
}

}
