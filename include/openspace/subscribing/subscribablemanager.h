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

#ifndef __OPENSPACE_CORE___SUBSCRIBABLEMANAGER___H__
#define __OPENSPACE_CORE___SUBSCRIBABLEMANAGER___H__

#include <mutex>
#include <vector>

namespace openspace {
class Subscribable;

class SubscribableManager {
public:
    void registerSubscribable(Subscribable* subscribable);
    void unregisterSubscribable(const std::string& uri);

    Subscribable* find(const std::string& uri) const;

    /**
     * Walks all registered subscribables and calls `drain` on each. Must be called on the
     * main thread
     */
    void preSynchronization() const;

private:
    // Non-owning
    std::vector<Subscribable*> _subscribables;
    mutable std::mutex _mutex;
};
} // namespace openspace

#endif // __OPENSPACE_CORE___SUBSCRIBABLEMANAGER___H__
