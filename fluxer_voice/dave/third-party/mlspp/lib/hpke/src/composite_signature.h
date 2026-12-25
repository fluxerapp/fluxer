#pragma once

#if defined(WITH_PQ) && defined(WITH_OPENSSL3)

#include <hpke/signature.h>
#include <namespace.h>

#include "group.h"
#include "openssl_common.h"

namespace MLS_NAMESPACE::hpke {

struct CompositeSignature : public Signature
{
  struct PublicKey : public Signature::PublicKey
  {
    PublicKey(typed_unique_ptr<EVP_PKEY> mldsa_in,
              std::unique_ptr<Group::PublicKey> ecdsa_in);
    ~PublicKey() override = default;

    typed_unique_ptr<EVP_PKEY> mldsa;
    std::unique_ptr<Group::PublicKey> ecdsa;
  };

  struct PrivateKey : public Signature::PrivateKey
  {
    PrivateKey(bytes seed_in, bytes scalar_in);
    ~PrivateKey() override = default;

    std::unique_ptr<Signature::PublicKey> public_key() const override;

    bytes seed;
    bytes scalar;
    typed_unique_ptr<EVP_PKEY> mldsa;
    std::unique_ptr<Group::PrivateKey> ecdsa;
  };

  static constexpr size_t pk_size = 2017;
  static constexpr size_t sk_size = 83;
  static constexpr size_t max_sig_size = 3381;
  static constexpr size_t max_context_size = 255;

  CompositeSignature();

  static bytes message_representative(const bytes& msg, const bytes& context);

  std::unique_ptr<Signature::PrivateKey> generate_key_pair() const override;
  std::unique_ptr<Signature::PrivateKey> derive_key_pair(
    const bytes& ikm) const override;

  bytes serialize(const Signature::PublicKey& pk) const override;
  std::unique_ptr<Signature::PublicKey> deserialize(
    const bytes& enc) const override;

  bytes serialize_private(const Signature::PrivateKey& sk) const override;
  std::unique_ptr<Signature::PrivateKey> deserialize_private(
    const bytes& skm) const override;

  std::unique_ptr<Signature::PrivateKey> import_jwk_private(
    const std::string& jwk_json) const override;
  std::unique_ptr<Signature::PublicKey> import_jwk(
    const std::string& jwk_json) const override;
  std::string export_jwk_private(
    const Signature::PrivateKey& sk) const override;
  std::string export_jwk(const Signature::PublicKey& pk) const override;

  bytes sign(const bytes& data, const Signature::PrivateKey& sk) const override;
  bool verify(const bytes& data,
              const bytes& sig,
              const Signature::PublicKey& pk) const override;

  bytes sign_with_context(const bytes& data,
                          const bytes& context,
                          const Signature::PrivateKey& sk) const;
  bool verify_with_context(const bytes& data,
                           const bytes& sig,
                           const bytes& context,
                           const Signature::PublicKey& pk) const;

private:
  const Group& group;
};

}

#endif
