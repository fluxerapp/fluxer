// SPDX-License-Identifier: AGPL-3.0-or-later

#pragma once

#include <stddef.h>
#include <stdint.h>

#include <dave/dave.h>

#ifdef __cplusplus
extern "C" {
#endif

typedef struct DaveExtExternalSender_s* DaveExtExternalSenderHandle;
typedef struct DaveExtOutboundEncryptor_s* DaveExtOutboundEncryptorHandle;
typedef struct DaveExtSignatureKey_s* DaveExtSignatureKeyHandle;

#define DAVE_EXT_AUDIO_FRAME_BYTES_MAX 1275
#define DAVE_EXT_VIDEO_FRAME_BYTES_MAX (4 * 1024 * 1024)
#define DAVE_EXT_PROTECTION_OVERHEAD_BYTES_MAX 83
#define DAVE_EXT_OUTBOUND_GENERATION_COUNT 16
#define DAVE_EXT_KEY_RATCHET_SECRET_BYTES 48
#define DAVE_EXT_MLS_INPUT_BYTES_MAX (1024 * 1024)
#define DAVE_EXT_MLS_TRANSITION_INPUT_BYTES_MAX (4 * 1024 * 1024)
#define DAVE_EXT_PROPOSAL_SETS_MAX 1024

typedef struct {
    uint8_t present;
    uint8_t valid;
    uint64_t userId;
} DaveExtPathLeaf;

typedef enum {
    DAVE_EXT_OUTBOUND_LANE_MICROPHONE = 0,
    DAVE_EXT_OUTBOUND_LANE_SCREEN_AUDIO = 1,
    DAVE_EXT_OUTBOUND_LANE_CAMERA_VIDEO = 2,
    DAVE_EXT_OUTBOUND_LANE_SCREEN_VIDEO = 3,
} DaveExtOutboundLane;

typedef enum {
    DAVE_EXT_ENCRYPTOR_RESULT_CODE_SUCCESS = 0,
    DAVE_EXT_ENCRYPTOR_RESULT_CODE_ENCRYPTION_FAILURE = 1,
    DAVE_EXT_ENCRYPTOR_RESULT_CODE_MISSING_KEY_RATCHET = 2,
    DAVE_EXT_ENCRYPTOR_RESULT_CODE_MISSING_CRYPTOR = 3,
    DAVE_EXT_ENCRYPTOR_RESULT_CODE_TOO_MANY_ATTEMPTS = 4,
    DAVE_EXT_ENCRYPTOR_RESULT_CODE_BUSY = 5,
    DAVE_EXT_ENCRYPTOR_RESULT_CODE_GENERATION_WINDOW_EXHAUSTED = 6,
} DaveExtEncryptorResultCode;

DaveExtOutboundEncryptorHandle daveExtEncryptorCreate(void);

void daveExtEncryptorDestroy(DaveExtOutboundEncryptorHandle encryptor);

int daveExtEncryptorSetKeyRatchet(DaveExtOutboundEncryptorHandle encryptor,
                                  DAVEKeyRatchetHandle keyRatchet);

size_t daveExtEncryptorGetMaxCiphertextByteSize(DaveExtOutboundEncryptorHandle encryptor,
                                                DAVEMediaType mediaType,
                                                size_t frameLength);

DaveExtEncryptorResultCode daveExtEncryptorEncrypt(DaveExtOutboundEncryptorHandle encryptor,
                                                   DaveExtOutboundLane lane,
                                                   DAVECodec codec,
                                                   uint32_t ssrc,
                                                   const uint8_t* frame,
                                                   size_t frameLength,
                                                   uint8_t* encryptedFrame,
                                                   size_t encryptedFrameCapacity,
                                                   size_t* bytesWritten);

DAVEDecryptorHandle daveExtDecryptorCreate(void);

int daveExtDecryptorTransitionToKeyRatchet(DAVEDecryptorHandle decryptor,
                                           DAVEKeyRatchetHandle keyRatchet);

size_t daveExtDecryptorGetMaxPlaintextByteSize(DAVEDecryptorHandle decryptor,
                                               DAVEMediaType mediaType,
                                               size_t encryptedFrameLength);

DAVEDecryptorResultCode daveExtDecryptorDecrypt(DAVEDecryptorHandle decryptor,
                                                DAVEMediaType mediaType,
                                                const uint8_t* encryptedFrame,
                                                size_t encryptedFrameLength,
                                                uint8_t* frame,
                                                size_t frameCapacity,
                                                size_t* bytesWritten);

DAVEKeyRatchetHandle daveExtKeyRatchetCreate(uint16_t version,
                                             const uint8_t* baseSecret,
                                             size_t baseSecretLength);

DAVEKeyRatchetHandle daveExtKeyRatchetCreateForSuite(uint16_t cipherSuite,
                                                     const uint8_t* baseSecret,
                                                     size_t baseSecretLength);

int daveExtKeyRatchetExport(DAVEKeyRatchetHandle keyRatchet,
                            uint16_t* cipherSuite,
                            uint8_t* baseSecret,
                            size_t baseSecretLength);

DaveExtExternalSenderHandle daveExtExternalSenderCreate(uint16_t version, uint64_t userId);

void daveExtExternalSenderDestroy(DaveExtExternalSenderHandle handle);

int daveExtExternalSenderExport(DaveExtExternalSenderHandle handle,
                                uint8_t** privateKey,
                                size_t* privateKeyLength);

DaveExtExternalSenderHandle daveExtExternalSenderImport(uint16_t version,
                                                        uint64_t userId,
                                                        const uint8_t* privateKey,
                                                        size_t privateKeyLength);

void daveExtExternalSenderMarshalledPackage(DaveExtExternalSenderHandle handle,
                                            uint8_t** package,
                                            size_t* length);

int daveExtExternalSenderEmptyProposals(DaveExtExternalSenderHandle handle,
                                        uint8_t** proposals,
                                        size_t* proposalsLength);

int daveExtExternalSenderAddProposal(DaveExtExternalSenderHandle handle,
                                     uint64_t groupId,
                                     uint64_t epoch,
                                     uint64_t expectedUserId,
                                     const uint8_t* keyPackage,
                                     size_t keyPackageLength,
                                     uint8_t** proposals,
                                     size_t* proposalsLength);

int daveExtExternalSenderRemoveProposal(DaveExtExternalSenderHandle handle,
                                        uint64_t groupId,
                                        uint64_t epoch,
                                        uint32_t removedLeafIndex,
                                        uint8_t** proposals,
                                        size_t* proposalsLength);

int daveExtExternalSenderProposalMetadata(DaveExtExternalSenderHandle handle,
                                          const uint8_t* proposals,
                                          size_t proposalsLength,
                                          uint8_t** proposalRefs,
                                          size_t* proposalRefsLength,
                                          uint8_t** welcomeRefs,
                                          size_t* welcomeRefsLength);

int daveExtExternalSenderMergeProposals(DaveExtExternalSenderHandle handle,
                                        const uint8_t* const* proposalSets,
                                        const size_t* proposalSetLengths,
                                        size_t proposalSetCount,
                                        uint8_t** proposals,
                                        size_t* proposalsLength);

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
                              size_t* pathEncryptionKeyLength);

int daveExtWelcomeForMembers(uint16_t protocolVersion,
                             const uint8_t* welcome,
                             size_t welcomeLength,
                             const uint8_t* newMembers,
                             size_t newMemberCount,
                             uint8_t** welcomes,
                             size_t* welcomeLengths);

int daveExtRandomBytes(uint8_t* bytes, size_t length);

int daveExtWelcomeMerge(const uint8_t* const* welcomes,
                        const size_t* welcomeLengths,
                        size_t welcomeCount,
                        uint8_t** merged,
                        size_t* mergedLength);

int daveExtWelcomeSplit(const uint8_t* welcome,
                        size_t welcomeLength,
                        size_t welcomeCount,
                        uint8_t** welcomes,
                        size_t* welcomeLengths);

DaveExtSignatureKeyHandle daveExtSignatureKeyCreate(uint16_t version);

DaveExtSignatureKeyHandle daveExtSignatureKeyImport(uint16_t version,
                                                    const uint8_t* privateKey,
                                                    size_t privateKeyLength);

int daveExtSignatureKeyExport(DaveExtSignatureKeyHandle key,
                              uint8_t** privateKey,
                              size_t* privateKeyLength);

int daveExtSignatureKeyPublicKey(DaveExtSignatureKeyHandle key,
                                 uint8_t** publicKey,
                                 size_t* publicKeyLength);

int daveExtSignatureKeySelfSign(DaveExtSignatureKeyHandle key,
                                const char* staticClientSessionId,
                                uint8_t** signature,
                                size_t* signatureLength);

void daveExtSignatureKeyDestroy(DaveExtSignatureKeyHandle key);

int daveExtSessionInitWithKey(DAVESessionHandle session,
                              uint16_t version,
                              uint64_t groupId,
                              const char* selfUserId,
                              DaveExtSignatureKeyHandle key);

int daveExtKeyPackageSignaturePublicKey(const uint8_t* keyPackage,
                                        size_t keyPackageLength,
                                        uint8_t** publicKey,
                                        size_t* publicKeyLength);

int daveExtKeyPackageLeafKeys(const uint8_t* keyPackage,
                              size_t keyPackageLength,
                              uint8_t** signatureKey,
                              size_t* signatureKeyLength,
                              uint8_t** encryptionKey,
                              size_t* encryptionKeyLength);

int daveExtCipherSuiteSupported(uint16_t cipherSuite);

#ifdef __cplusplus
}
#endif
