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

#include <openspace/subscribing/subscribable.h>

#include <algorithm>

namespace openspace {

Subscribable::Subscribable(std::string uri, SubscribableMode mode)
    : _uri{ std::move(uri) }
    , _mode{ mode }
{}

void Subscribable::publish() {
    _version++;
}

uint64_t Subscribable::version() const {
    return _version.load();
}

size_t Subscribable::registerOnUpdate(Subscribable::UpdateCallback callback) {
    std::scoped_lock lock(_subscriberMutex);
    const size_t handle = _nextHandle++;
    _subscribers.emplace_back(handle, std::move(callback));
    return handle;
}

void Subscribable::removeOnUpdate(size_t handle) {
    std::scoped_lock lock(_subscriberMutex);
    std::erase_if(
        _subscribers,
        [handle](const auto& entry) {
            return entry.first == handle;
        }
    );
}

void Subscribable::drain() {
    const uint64_t version = _version.load();
    if (version == Uninitialized) {
        // No publish has happened yet and _cachedValue would still be null, so there is
        // nothing to deliver
        return;
    }

    if (version != _lastDrainedVersion) {
        // Serialize only when the value has changed
        _cachedValue = toJson();
        _lastDrainedVersion = version;
    }
    std::vector<UpdateCallback> callbacks;

    {
        std::scoped_lock lock(_subscriberMutex);
        callbacks.reserve(_subscribers.size());
        for (const auto& entry : _subscribers) {
            callbacks.push_back(entry.second);
        }
    }
    for (const auto& callback : callbacks) {
        callback(_cachedValue, version);
    }
}

const std::string& Subscribable::uri() const {
    return _uri;
}

SubscribableMode Subscribable::mode() const {
    return _mode;
}

} // namespace openspace
