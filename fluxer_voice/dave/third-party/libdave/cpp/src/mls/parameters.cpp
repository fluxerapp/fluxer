#include "parameters.h"

namespace discord {
namespace dave {
namespace mls {

::mlspp::CipherSuite::ID CiphersuiteIDForProtocolVersion(ProtocolVersion version) noexcept
{
    if (version == 2) {
        return ::mlspp::CipherSuite::ID::FLUXER_MLKEM768P256_AES256GCM_SHA384_MLDSA65P256;
    }
    return ::mlspp::CipherSuite::ID::unknown;
}

::mlspp::CipherSuite CiphersuiteForProtocolVersion(ProtocolVersion version) noexcept
{
    return ::mlspp::CipherSuite{CiphersuiteIDForProtocolVersion(version)};
}

::mlspp::CipherSuite::ID CiphersuiteIDForSignatureVersion(SignatureVersion version) noexcept
{
    if (version == 2) {
        return ::mlspp::CipherSuite::ID::FLUXER_MLKEM768P256_AES256GCM_SHA384_MLDSA65P256;
    }
    return ::mlspp::CipherSuite::ID::unknown;
}

::mlspp::CipherSuite CiphersuiteForSignatureVersion(SignatureVersion version) noexcept
{
    return ::mlspp::CipherSuite{CiphersuiteIDForSignatureVersion(version)};
}

::mlspp::Capabilities LeafNodeCapabilitiesForProtocolVersion(ProtocolVersion version) noexcept
{
    auto capabilities = ::mlspp::Capabilities::create_default();

    capabilities.cipher_suites = {CiphersuiteIDForProtocolVersion(version)};
    capabilities.credentials = {::mlspp::CredentialType::basic};

    return capabilities;
}

::mlspp::ExtensionList LeafNodeExtensionsForProtocolVersion(
  [[maybe_unused]] ProtocolVersion version) noexcept
{
    return ::mlspp::ExtensionList{};
}

::mlspp::ExtensionList GroupExtensionsForProtocolVersion(
  [[maybe_unused]] ProtocolVersion version,
  const ::mlspp::ExternalSender& externalSender) noexcept
{
    auto extensionList = ::mlspp::ExtensionList{};

    extensionList.add(::mlspp::ExternalSendersExtension{{
      {externalSender.signature_key, externalSender.credential},
    }});

    return extensionList;
}

} // namespace mls
} // namespace dave
} // namespace discord
