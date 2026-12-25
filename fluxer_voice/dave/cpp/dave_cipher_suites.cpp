// SPDX-License-Identifier: AGPL-3.0-or-later

#include "dave_cipher_suites.h"

#include <algorithm>

#include <mls/crypto.h>

static_assert(::mlspp::n_supported_pq_suites > 0,
              "mlspp must be built with WITH_PQ, which needs OpenSSL 3.5 or later");

namespace fluxer {
namespace dave {

bool CipherSuiteSupported(uint16_t cipherSuite)
try {
    const auto id = static_cast<::mlspp::CipherSuite::ID>(cipherSuite);
    const auto& supported = ::mlspp::all_supported_cipher_suites;
    if (std::find(supported.begin(), supported.end(), id) == supported.end()) {
        return false;
    }
    const auto suite = ::mlspp::CipherSuite{ id };
    const auto key = ::mlspp::HPKEPrivateKey::generate(suite);
    const auto signer = ::mlspp::SignaturePrivateKey::generate(suite);
    return !key.public_key.data.empty() && !signer.public_key.data.empty();
}
catch (...) {
    return false;
}

}
}
