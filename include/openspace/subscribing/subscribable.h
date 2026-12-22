/*****************************************************************************************
 *                                                                                       *
 * OpenSpace                                                                             *
 *                                                                                       *
 * Copyright (c) 2014-2026                                                               *
 *                                                                                       *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of this  *
 * software and associated documentation files (the "Software"), to deal in the Software *
 * without restriction, including without limitation the rights to use, copy, modify,    *
 * merge, publish, distribute, sublicense, and/or sell copies of the Software, and to    *
 * permit persons to whom the Software is furnished to do so, subject to the following   *
 * conditions:                                                                           *
 *                                                                                       *
 * The above copyright notice and this permission notice shall be included in all copies *
 * or substantial portions of the Software.                                              *
 *                                                                                       *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED,   *
 * INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A         *
 * PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT    *
 * HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF  *
 * CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE  *
 * OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.                                         *
 ****************************************************************************************/

#ifndef __OPENSPACE_CORE___SUBSCRIBABLE___H__
#define __OPENSPACE_CORE___SUBSCRIBABLE___H__

#include <openspace/json.h>
#include <atomic>
#include <cstdint>
#include <functional>
#include <mutex>
#include <type_traits>
#include <string>
#include <utility>
#include <vector>

namespace openspace {
// Allow us to statically check that a `to_json` converter exists for the type T
namespace detail {
    template <typename T, typename = void>
    struct has_to_json : std::false_type {};
    template <typename T>
    struct has_to_json<T, std::void_t<decltype(
        to_json(std::declval<nlohmann::json&>(), std::declval<const T&>()))>>
        : std::true_type {};
    template <typename T>
    inline constexpr bool has_to_json_v = has_to_json<T>::value;
} // namespace detail

enum class SubscribableMode {
    Immediate = 0,
    Throttle
};

/**
 * A Subscribable is a named, thread-safe source of data that can be subscribed to.
 */
class Subscribable {
public:
    constexpr static uint64_t Uninitialized = 0;
    Subscribable(std::string uri, SubscribableMode mode);
    virtual ~Subscribable() = default;

    /**
     * Bumps the version counter. Called after the latest value has been updated.
     * @TODO remove if its kept as _version++ creates unnecessary overhead and abstraction
     */
    void publish();
    /**
     * Returns the current value as JSON.
     */
    virtual nlohmann::json toJson() const = 0;

    uint64_t version() const;

    using UpdateCallback = std::function<void(const nlohmann::json&, uint64_t)>;
    size_t registerOnUpdate(UpdateCallback callback);
    void removeOnUpdate(size_t handle);

    /**
     * Notifies all subscribers with the latest value and version
     */
    void drain();


    const std::string& uri() const;
    SubscribableMode mode() const;

protected:
    ///**
    // * Function is called whenever something new subscribes to this subscribable.
    // */
    //virtual void onSubscribe(size_t id, const nlohmann::json& args);

    ///**
    // * Called whenever something unsubscribes to this subscribable.
    // */
    //virtual void onUnsubscribe(size_t id);
    ///**
    // * Two-way communication ?
    // */
    //virtual void onCommand(size_t id, const nlohmann::json& args);

private:
    std::string _uri;
    SubscribableMode _mode;

    std::atomic<uint64_t> _version = Uninitialized;
    uint64_t _lastDrainedVersion = Uninitialized;

    std::vector<std::pair<size_t, UpdateCallback>> _subscribers;
    std::mutex _subscriberMutex;
    size_t _nextHandle = 0;

    nlohmann::json _cachedValue;
};

/**
 * A typed Subscribable. Stores a value of type `T` (thread-safe) and converts it to JSON
 * at drain time.
 */
template <typename T>
class SubscribableData final : public Subscribable {
public:
    using Subscribable::Subscribable;

    void publish(const T& data) {
        {
            std::scoped_lock lock(_mutex);
            _data = data;
        }
        Subscribable::publish();
    }

    nlohmann::json toJson() const override {
        static_assert(detail::has_to_json_v<T>,
            "SubscribableData<T>: T must provide to_json(nlohmann::json&, const T&)"
        );
        std::scoped_lock lock(_mutex);
        nlohmann::json j;
        to_json(j, _data);
        return j;
    }

private:
    // Mutable because we need to lock inside const functions
    mutable std::mutex _mutex;
    T _data{};
};


} // namespace openspace

#endif // !__OPENSPACE_CORE___SUBSCRIBABLE___H__
