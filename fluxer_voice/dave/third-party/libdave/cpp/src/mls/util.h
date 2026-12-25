#pragma once

#include <string>

#include <bytes/bytes.h>
#include <mls/crypto.h>

namespace discord {
namespace dave {
namespace mls {

::mlspp::bytes_ns::bytes BigEndianBytesFrom(uint64_t value) noexcept;
uint64_t FromBigEndianBytes(const ::mlspp::bytes_ns::bytes& value) noexcept;

::mlspp::bytes_ns::bytes StaticClientSelfSignature(const ::mlspp::CipherSuite& suite,
                                                   const ::mlspp::SignaturePrivateKey& key,
                                                   const std::string& staticClientSessionId);

} // namespace mls
} // namespace dave
} // namespace discord
