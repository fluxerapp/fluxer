#if defined(WITH_PQ) && defined(WITH_OPENSSL3)

#include "mldsa.h"

#include <array>
#include <stdexcept>
#include <vector>

#include <openssl/core_names.h>
#include <openssl/params.h>

namespace MLS_NAMESPACE::hpke {

static constexpr const char* mldsa65_name = "ML-DSA-65";

template<>
void
typed_delete(EVP_SIGNATURE* ptr)
{
  EVP_SIGNATURE_free(ptr);
}

typed_unique_ptr<EVP_PKEY>
MLDSA65::private_from_seed(const bytes& seed)
{
  if (seed.size() != seed_size) {
    throw std::runtime_error("Invalid ML-DSA seed length");
  }

  auto ctx = make_typed_unique(
    EVP_PKEY_CTX_new_from_name(nullptr, mldsa65_name, nullptr));
  if (ctx == nullptr || EVP_PKEY_fromdata_init(ctx.get()) <= 0) {
    throw openssl_error();
  }

  auto params = std::array{
    OSSL_PARAM_construct_octet_string(OSSL_PKEY_PARAM_ML_DSA_SEED,
                                      const_cast<uint8_t*>(seed.data()),
                                      seed.size()),
    OSSL_PARAM_construct_end(),
  };

  auto* raw = static_cast<EVP_PKEY*>(nullptr);
  if (EVP_PKEY_fromdata(ctx.get(), &raw, EVP_PKEY_KEYPAIR, params.data()) <=
      0) {
    throw openssl_error();
  }

  return make_typed_unique(raw);
}

typed_unique_ptr<EVP_PKEY>
MLDSA65::public_from_raw(const bytes& pk)
{
  if (pk.size() != pk_size) {
    throw std::runtime_error("Invalid ML-DSA public key length");
  }

  auto pkey = make_typed_unique(EVP_PKEY_new_raw_public_key_ex(
    nullptr, mldsa65_name, nullptr, pk.data(), pk.size()));
  if (pkey == nullptr) {
    throw openssl_error();
  }

  return pkey;
}

bytes
MLDSA65::raw_public(EVP_PKEY* pkey)
{
  auto pk = bytes(pk_size);
  auto len = pk.size();
  if (EVP_PKEY_get_raw_public_key(pkey, pk.data(), &len) <= 0) {
    throw openssl_error();
  }

  if (len != pk_size) {
    throw std::runtime_error("Unexpected ML-DSA public key length");
  }

  return pk;
}

static typed_unique_ptr<EVP_PKEY_CTX>
message_ctx(EVP_PKEY* pkey, const bytes& context, bool signing)
{
  if (context.size() > MLDSA65::max_context_size) {
    throw std::runtime_error("ML-DSA context too long");
  }

  auto alg =
    make_typed_unique(EVP_SIGNATURE_fetch(nullptr, mldsa65_name, nullptr));
  auto ctx =
    make_typed_unique(EVP_PKEY_CTX_new_from_pkey(nullptr, pkey, nullptr));
  if (alg == nullptr || ctx == nullptr) {
    throw openssl_error();
  }

  auto deterministic = 0;
  auto encoding = 1;
  auto params = std::vector<OSSL_PARAM>{
    OSSL_PARAM_construct_int(OSSL_SIGNATURE_PARAM_MESSAGE_ENCODING, &encoding),
    OSSL_PARAM_construct_int(OSSL_SIGNATURE_PARAM_DETERMINISTIC,
                             &deterministic),
  };
  if (!context.empty()) {
    params.push_back(
      OSSL_PARAM_construct_octet_string(OSSL_SIGNATURE_PARAM_CONTEXT_STRING,
                                        const_cast<uint8_t*>(context.data()),
                                        context.size()));
  }
  params.push_back(OSSL_PARAM_construct_end());

  const auto rv =
    signing ? EVP_PKEY_sign_message_init(ctx.get(), alg.get(), params.data())
            : EVP_PKEY_verify_message_init(ctx.get(), alg.get(), params.data());
  if (rv <= 0) {
    throw openssl_error();
  }

  return ctx;
}

bytes
MLDSA65::sign(EVP_PKEY* sk, const bytes& msg, const bytes& context)
{
  auto ctx = message_ctx(sk, context, true);

  auto sig = bytes(sig_size);
  auto len = sig.size();
  if (EVP_PKEY_sign(ctx.get(), sig.data(), &len, msg.data(), msg.size()) <= 0) {
    throw openssl_error();
  }

  if (len != sig_size) {
    throw std::runtime_error("Unexpected ML-DSA signature length");
  }

  return sig;
}

bool
MLDSA65::verify(EVP_PKEY* pk,
                const bytes& msg,
                const bytes& sig,
                const bytes& context)
{
  if (sig.size() != sig_size) {
    return false;
  }

  auto ctx = message_ctx(pk, context, false);
  return EVP_PKEY_verify(
           ctx.get(), sig.data(), sig.size(), msg.data(), msg.size()) == 1;
}

}

#endif
