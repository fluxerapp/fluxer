#include <dave/version.h>

namespace discord {
namespace dave {

constexpr ProtocolVersion CurrentDaveProtocolVersion = 2;

ProtocolVersion MaxSupportedProtocolVersion()
{
    return CurrentDaveProtocolVersion;
}

} // namespace dave
} // namespace discord
