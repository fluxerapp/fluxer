#if defined(WITH_PQ) && defined(WITH_OPENSSL3)

#include "composite_signature.h"

#include "mldsa.h"

#include <hpke/digest.h>
#include <hpke/random.h>

#include <algorithm>
#include <array>
#include <cstddef>
#include <stdexcept>

#include <openssl/bn.h>
#include <openssl/core_names.h>
#include <openssl/ec.h>
#include <openssl/ecdsa.h>
#include <openssl/obj_mac.h>
#include <openssl/param_build.h>

namespace MLS_NAMESPACE::hpke {

static constexpr auto ecdsa_sk_prefix =
  std::array<uint8_t, 7>{ 0x30, 0x31, 0x02, 0x01, 0x01, 0x04, 0x20 };
static constexpr auto ecdsa_sk_suffix =
  std::array<uint8_t, 12>{ 0xa0, 0x0a, 0x06, 0x08, 0x2a, 0x86,
                           0x48, 0xce, 0x3d, 0x03, 0x01, 0x07 };
static constexpr size_t ecdsa_scalar_size = 32;
static constexpr size_t ecdsa_pk_size = 65;
static constexpr size_t ecdsa_sig_min_size = 8;
static constexpr size_t ecdsa_sig_max_size = 72;
static constexpr size_t ecdsa_scalar_offset =
  MLDSA65::seed_size + ecdsa_sk_prefix.size();
static constexpr size_t ecdsa_suffix_offset =
  ecdsa_scalar_offset + ecdsa_scalar_size;
static constexpr size_t derive_candidates = 8;

static_assert(ecdsa_suffix_offset + ecdsa_sk_suffix.size() ==
              CompositeSignature::sk_size);
static_assert(MLDSA65::pk_size + ecdsa_pk_size == CompositeSignature::pk_size);
static_assert(MLDSA65::sig_size + ecdsa_sig_max_size ==
              CompositeSignature::max_sig_size);

static const bytes&
composite_prefix()
{
  static const auto prefix = from_ascii("CompositeAlgorithmSignatures2025");
  return prefix;
}

static const bytes&
composite_label()
{
  static const auto label = from_ascii("COMPSIG-MLDSA65-ECDSA-P256-SHA512");
  return label;
}

using secret_bignum = std::unique_ptr<BIGNUM, decltype(&BN_clear_free)>;
using ecdsa_signature = std::unique_ptr<ECDSA_SIG, decltype(&ECDSA_SIG_free)>;

static typed_unique_ptr<EC_GROUP>
p256_group()
{
  auto group = make_typed_unique(
    EC_GROUP_new_by_curve_name_ex(nullptr, nullptr, NID_X9_62_prime256v1));
  if (group == nullptr) {
    throw openssl_error();
  }
  return group;
}

static secret_bignum
p256_scalar(const EC_GROUP* group, const uint8_t* scalar)
{
  auto d = secret_bignum(BN_secure_new(), BN_clear_free);
  if (d == nullptr ||
      BN_bin2bn(scalar, static_cast<int>(ecdsa_scalar_size), d.get()) ==
        nullptr) {
    throw openssl_error();
  }

  if (BN_is_zero(d.get()) || BN_cmp(d.get(), EC_GROUP_get0_order(group)) >= 0) {
    d.reset();
  }

  return d;
}

static ecdsa_signature
parse_ecdsa_signature(const bytes& der)
{
  const auto* data = der.data();
  auto sig = ecdsa_signature(
    d2i_ECDSA_SIG(nullptr, &data, static_cast<long>(der.size())),
    ECDSA_SIG_free);
  if (sig == nullptr || data != der.data() + der.size()) {
    return ecdsa_signature(nullptr, ECDSA_SIG_free);
  }
  return sig;
}

static bool
ecdsa_s_is_high(const EC_GROUP* group, const BIGNUM* s)
{
  auto half = make_typed_unique(BN_dup(EC_GROUP_get0_order(group)));
  if (half == nullptr || 1 != BN_rshift1(half.get(), half.get())) {
    throw openssl_error();
  }
  return BN_cmp(s, half.get()) > 0;
}

static bool
ecdsa_signature_is_low_s(const bytes& der)
{
  const auto sig = parse_ecdsa_signature(der);
  if (sig == nullptr) {
    return false;
  }
  const BIGNUM* s = nullptr;
  ECDSA_SIG_get0(sig.get(), nullptr, &s);
  return !ecdsa_s_is_high(p256_group().get(), s);
}

static bytes
ecdsa_signature_to_low_s(const bytes& der)
{
  auto sig = parse_ecdsa_signature(der);
  if (sig == nullptr) {
    throw std::runtime_error("Invalid ECDSA signature encoding");
  }

  const BIGNUM* r = nullptr;
  const BIGNUM* s = nullptr;
  ECDSA_SIG_get0(sig.get(), &r, &s);
  const auto group = p256_group();
  if (!ecdsa_s_is_high(group.get(), s)) {
    return der;
  }

  auto low_r = make_typed_unique(BN_dup(r));
  auto low_s = make_typed_unique(BN_new());
  if (low_r == nullptr || low_s == nullptr ||
      1 != BN_sub(low_s.get(), EC_GROUP_get0_order(group.get()), s) ||
      1 != ECDSA_SIG_set0(sig.get(), low_r.get(), low_s.get())) {
    throw openssl_error();
  }
  low_r.release();
  low_s.release();

  const auto len = i2d_ECDSA_SIG(sig.get(), nullptr);
  if (len <= 0) {
    throw openssl_error();
  }
  auto out = bytes(static_cast<size_t>(len));
  auto* cursor = out.data();
  if (i2d_ECDSA_SIG(sig.get(), &cursor) != len) {
    throw openssl_error();
  }
  return out;
}

static bytes
first_valid_p256_scalar(const bytes& candidates)
{
  const auto group = p256_group();
  for (size_t at = 0; at + ecdsa_scalar_size <= candidates.size();
       at += ecdsa_scalar_size) {
    if (p256_scalar(group.get(), candidates.data() + at) != nullptr) {
      auto scalar = bytes(ecdsa_scalar_size);
      std::copy(candidates.begin() + static_cast<std::ptrdiff_t>(at),
                candidates.begin() +
                  static_cast<std::ptrdiff_t>(at + ecdsa_scalar_size),
                scalar.begin());
      return scalar;
    }
  }

  throw std::runtime_error("Unable to find a P-256 private scalar");
}

static std::unique_ptr<Group::PrivateKey>
p256_private_from_scalar(const bytes& scalar)
{
  if (scalar.size() != ecdsa_scalar_size) {
    throw std::runtime_error("Invalid P-256 private scalar length");
  }

  const auto group = p256_group();
  const auto d = p256_scalar(group.get(), scalar.data());
  if (d == nullptr) {
    throw std::runtime_error("Invalid P-256 private scalar");
  }

  auto pt = make_typed_unique(EC_POINT_new(group.get()));
  if (pt == nullptr ||
      1 != EC_POINT_mul(
             group.get(), pt.get(), d.get(), nullptr, nullptr, nullptr)) {
    throw openssl_error();
  }

  auto pub = bytes(ecdsa_pk_size);
  if (EC_POINT_point2oct(group.get(),
                         pt.get(),
                         POINT_CONVERSION_UNCOMPRESSED,
                         pub.data(),
                         pub.size(),
                         nullptr) != ecdsa_pk_size) {
    throw openssl_error();
  }

  auto builder = make_typed_unique(OSSL_PARAM_BLD_new());
  if (builder == nullptr ||
      1 !=
        OSSL_PARAM_BLD_push_utf8_string(
          builder.get(), OSSL_PKEY_PARAM_GROUP_NAME, SN_X9_62_prime256v1, 0) ||
      1 != OSSL_PARAM_BLD_push_BN(
             builder.get(), OSSL_PKEY_PARAM_PRIV_KEY, d.get()) ||
      1 != OSSL_PARAM_BLD_push_octet_string(
             builder.get(), OSSL_PKEY_PARAM_PUB_KEY, pub.data(), pub.size())) {
    throw openssl_error();
  }

  auto params = make_typed_unique(OSSL_PARAM_BLD_to_param(builder.get()));
  auto ctx =
    make_typed_unique(EVP_PKEY_CTX_new_from_name(nullptr, "EC", nullptr));
  auto* raw = static_cast<EVP_PKEY*>(nullptr);
  if (params == nullptr || ctx == nullptr ||
      EVP_PKEY_fromdata_init(ctx.get()) <= 0 ||
      EVP_PKEY_fromdata(ctx.get(), &raw, EVP_PKEY_KEYPAIR, params.get()) <= 0) {
    throw openssl_error();
  }

  return std::make_unique<EVPGroup::PrivateKey>(raw);
}

CompositeSignature::PublicKey::PublicKey(
  typed_unique_ptr<EVP_PKEY> mldsa_in,
  std::unique_ptr<Group::PublicKey> ecdsa_in)
  : mldsa(std::move(mldsa_in))
  , ecdsa(std::move(ecdsa_in))
{
}

CompositeSignature::PrivateKey::PrivateKey(bytes seed_in, bytes scalar_in)
  : seed(std::move(seed_in))
  , scalar(std::move(scalar_in))
  , mldsa(MLDSA65::private_from_seed(seed))
  , ecdsa(p256_private_from_scalar(scalar))
{
}

std::unique_ptr<Signature::PublicKey>
CompositeSignature::PrivateKey::public_key() const
{
  const auto& group = Group::get<Group::ID::P256>();
  auto mldsa_pk = MLDSA65::public_from_raw(MLDSA65::raw_public(mldsa.get()));
  auto ecdsa_pk = group.deserialize(group.serialize(*ecdsa->public_key()));
  return std::make_unique<CompositeSignature::PublicKey>(std::move(mldsa_pk),
                                                         std::move(ecdsa_pk));
}

CompositeSignature::CompositeSignature()
  : Signature(Signature::ID::MLDSA65_P256_SHA512)
  , group(Group::get<Group::ID::P256>())
{
}

bytes
CompositeSignature::message_representative(const bytes& msg,
                                           const bytes& context)
{
  if (context.size() > max_context_size) {
    throw std::runtime_error("Composite signature context too long");
  }

  const auto digest = Digest::get<Digest::ID::SHA512>().hash(msg);
  const auto& prefix = composite_prefix();
  const auto& label = composite_label();

  auto out = bytes{};
  out.reserve(prefix.size() + label.size() + 1 + context.size() +
              digest.size());
  out += prefix;
  out += label;
  out.push_back(static_cast<uint8_t>(context.size()));
  out += context;
  out += digest;
  return out;
}

std::unique_ptr<Signature::PrivateKey>
CompositeSignature::generate_key_pair() const
{
  return std::make_unique<PrivateKey>(
    random_bytes(MLDSA65::seed_size),
    first_valid_p256_scalar(
      random_bytes(derive_candidates * ecdsa_scalar_size)));
}

std::unique_ptr<Signature::PrivateKey>
CompositeSignature::derive_key_pair(const bytes& ikm) const
{
  const auto& label = composite_label();
  static const auto derive_label = from_ascii(" DeriveKeyPair");
  auto input = bytes{};
  input.reserve(label.size() + derive_label.size() + ikm.size());
  input += label;
  input += derive_label;
  input += ikm;
  const auto material = SHAKE256::derive(
    input, MLDSA65::seed_size + derive_candidates * ecdsa_scalar_size);

  auto seed = bytes(MLDSA65::seed_size);
  auto candidates = bytes(derive_candidates * ecdsa_scalar_size);
  std::copy(
    material.begin(), material.begin() + MLDSA65::seed_size, seed.begin());
  std::copy(
    material.begin() + MLDSA65::seed_size, material.end(), candidates.begin());

  return std::make_unique<PrivateKey>(std::move(seed),
                                      first_valid_p256_scalar(candidates));
}

bytes
CompositeSignature::serialize(const Signature::PublicKey& pk) const
{
  const auto& rpk = dynamic_cast<const PublicKey&>(pk);
  auto ecdsa_pk = group.serialize(*rpk.ecdsa);
  if (ecdsa_pk.size() != ecdsa_pk_size) {
    throw std::runtime_error("Unexpected P-256 public key length");
  }

  return MLDSA65::raw_public(rpk.mldsa.get()) + ecdsa_pk;
}

std::unique_ptr<Signature::PublicKey>
CompositeSignature::deserialize(const bytes& enc) const
{
  if (enc.size() != pk_size || enc.at(MLDSA65::pk_size) != 0x04) {
    throw std::runtime_error("Invalid composite public key");
  }

  auto mldsa_pk = MLDSA65::public_from_raw(enc.slice(0, MLDSA65::pk_size));
  auto ecdsa_pk = group.deserialize(enc.slice(MLDSA65::pk_size, pk_size));
  return std::make_unique<PublicKey>(std::move(mldsa_pk), std::move(ecdsa_pk));
}

bytes
CompositeSignature::serialize_private(const Signature::PrivateKey& sk) const
{
  const auto& rsk = dynamic_cast<const PrivateKey&>(sk);
  if (rsk.seed.size() != MLDSA65::seed_size ||
      rsk.scalar.size() != ecdsa_scalar_size) {
    throw std::runtime_error("Invalid composite private key");
  }

  auto out = bytes(sk_size);
  std::copy(rsk.seed.begin(), rsk.seed.end(), out.begin());
  std::copy(ecdsa_sk_prefix.begin(),
            ecdsa_sk_prefix.end(),
            out.begin() + MLDSA65::seed_size);
  std::copy(
    rsk.scalar.begin(), rsk.scalar.end(), out.begin() + ecdsa_scalar_offset);
  std::copy(ecdsa_sk_suffix.begin(),
            ecdsa_sk_suffix.end(),
            out.begin() + ecdsa_suffix_offset);
  return out;
}

std::unique_ptr<Signature::PrivateKey>
CompositeSignature::deserialize_private(const bytes& skm) const
{
  if (skm.size() != sk_size ||
      !std::equal(ecdsa_sk_prefix.begin(),
                  ecdsa_sk_prefix.end(),
                  skm.begin() + MLDSA65::seed_size) ||
      !std::equal(ecdsa_sk_suffix.begin(),
                  ecdsa_sk_suffix.end(),
                  skm.begin() + ecdsa_suffix_offset)) {
    throw std::runtime_error("Invalid composite private key");
  }

  auto seed = bytes(MLDSA65::seed_size);
  auto scalar = bytes(ecdsa_scalar_size);
  std::copy(skm.begin(), skm.begin() + MLDSA65::seed_size, seed.begin());
  std::copy(skm.begin() + ecdsa_scalar_offset,
            skm.begin() + ecdsa_suffix_offset,
            scalar.begin());

  return std::make_unique<PrivateKey>(std::move(seed), std::move(scalar));
}

std::unique_ptr<Signature::PrivateKey>
CompositeSignature::import_jwk_private(const std::string&) const
{
  throw std::runtime_error("Not implemented");
}

std::unique_ptr<Signature::PublicKey>
CompositeSignature::import_jwk(const std::string&) const
{
  throw std::runtime_error("Not implemented");
}

std::string
CompositeSignature::export_jwk_private(const Signature::PrivateKey&) const
{
  throw std::runtime_error("Not implemented");
}

std::string
CompositeSignature::export_jwk(const Signature::PublicKey&) const
{
  throw std::runtime_error("Not implemented");
}

bytes
CompositeSignature::sign(const bytes& data,
                         const Signature::PrivateKey& sk) const
{
  return sign_with_context(data, {}, sk);
}

bool
CompositeSignature::verify(const bytes& data,
                           const bytes& sig,
                           const Signature::PublicKey& pk) const
{
  return verify_with_context(data, sig, {}, pk);
}

bytes
CompositeSignature::sign_with_context(const bytes& data,
                                      const bytes& context,
                                      const Signature::PrivateKey& sk) const
{
  const auto& rsk = dynamic_cast<const PrivateKey&>(sk);
  const auto message = message_representative(data, context);

  auto mldsa_sig = MLDSA65::sign(rsk.mldsa.get(), message, composite_label());
  auto ecdsa_sig = ecdsa_signature_to_low_s(group.sign(message, *rsk.ecdsa));
  if (ecdsa_sig.size() < ecdsa_sig_min_size ||
      ecdsa_sig.size() > ecdsa_sig_max_size) {
    throw std::runtime_error("Unexpected ECDSA signature length");
  }

  return mldsa_sig + ecdsa_sig;
}

bool
CompositeSignature::verify_with_context(const bytes& data,
                                        const bytes& sig,
                                        const bytes& context,
                                        const Signature::PublicKey& pk) const
{
  const auto& rpk = dynamic_cast<const PublicKey&>(pk);
  const auto message = message_representative(data, context);

  if (sig.size() < MLDSA65::sig_size + ecdsa_sig_min_size ||
      sig.size() > max_sig_size) {
    return false;
  }

  const auto mldsa_sig = sig.slice(0, MLDSA65::sig_size);
  const auto ecdsa_sig = sig.slice(MLDSA65::sig_size, sig.size());

  return ecdsa_signature_is_low_s(ecdsa_sig) &&
         MLDSA65::verify(
           rpk.mldsa.get(), message, mldsa_sig, composite_label()) &&
         group.verify(message, ecdsa_sig, *rpk.ecdsa);
}

}

#endif
