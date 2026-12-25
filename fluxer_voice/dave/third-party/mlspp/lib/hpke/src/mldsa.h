#pragma once

#if defined(WITH_PQ) && defined(WITH_OPENSSL3)

#include <bytes/bytes.h>
#include <namespace.h>

#include "openssl_common.h"
#include <openssl/evp.h>

namespace MLS_NAMESPACE::hpke {

struct MLDSA65
{
  static constexpr size_t seed_size = 32;
  static constexpr size_t pk_size = 1952;
  static constexpr size_t sig_size = 3309;
  static constexpr size_t max_context_size = 255;

  static typed_unique_ptr<EVP_PKEY> private_from_seed(const bytes& seed);
  static typed_unique_ptr<EVP_PKEY> public_from_raw(const bytes& pk);
  static bytes raw_public(EVP_PKEY* pkey);

  static bytes sign(EVP_PKEY* sk, const bytes& msg, const bytes& context);
  static bool verify(EVP_PKEY* pk,
                     const bytes& msg,
                     const bytes& sig,
                     const bytes& context);
};

}

#endif
