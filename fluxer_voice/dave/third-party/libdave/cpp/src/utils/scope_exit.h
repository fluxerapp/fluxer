#pragma once

#include <type_traits>
#include <utility>

namespace discord {
namespace dave {

template <typename Cleanup>
class [[nodiscard]] ScopeExit final {
public:
    explicit ScopeExit(Cleanup cleanup)
      : cleanup_{std::move(cleanup)}
    {
    }

    ~ScopeExit()
    {
        if (active_) {
            cleanup_();
        }
    }

    void Dismiss() { active_ = false; }

private:
    ScopeExit(ScopeExit const&) = delete;
    ScopeExit& operator=(ScopeExit const&) = delete;
    ScopeExit(ScopeExit&&) = delete;
    ScopeExit& operator=(ScopeExit&&) = delete;

    Cleanup cleanup_;
    bool active_{true};
};

template <typename Cleanup>
ScopeExit(Cleanup) -> ScopeExit<std::decay_t<Cleanup>>;

}
}
