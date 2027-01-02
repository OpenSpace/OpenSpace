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

#include <openspace/subscribing/subscribablemanager.h>

#include <openspace/subscribing/subscribable.h>

namespace openspace {


void SubscribableManager::registerSubscribable(Subscribable* subscribable) {
    std::scoped_lock lock(_mutex);
    auto it = std::ranges::find(_subscribables, subscribable->uri(), &Subscribable::uri);
    if (it != _subscribables.end()) {
        throw RuntimeError(std::format(
            "Duplicate Subscribable uri '{}'", subscribable->uri()
        ));
    }
    _subscribables.push_back(subscribable);
}
void SubscribableManager::unregisterSubscribable(const std::string& uri) {
    const std::scoped_lock lock(_mutex);
    std::erase_if(
        _subscribables,
        [&uri](const Subscribable* s) {
            return s->uri() == uri;
        }
    );
}

Subscribable* SubscribableManager::find(const std::string& uri) const {
    std::scoped_lock lock(_mutex);
    auto it = std::ranges::find(_subscribables, uri, &Subscribable::uri);
    return it != _subscribables.end() ? *it : nullptr;
}

void SubscribableManager::preSynchronization() const {
    std::vector<Subscribable*> subscribers;
    {
        std::scoped_lock lock(_mutex);
        subscribers = _subscribables;
    }

    for (Subscribable* subscribable : subscribers) {
        subscribable->drain();
    }
}

} // namespace openspace
