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

#include <openspace/events/eventengine.h>

#include <openspace/engine/globals.h>
#include <openspace/format.h>
#include <openspace/interaction/actionmanager.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/exception.h>
#include <openspace/scripting/lualibrary.h>
#include <algorithm>
#include <cstdint>
#include <string_view>
#include <utility>
#include <vector>

#include "eventengine_lua.inl"

namespace {
    constexpr std::string_view _loggerCat = "EventEngine";
} // namespace

namespace openspace {

uint32_t EventEngine::nextRegisteredEventId = 0;

#ifdef _DEBUG
uint64_t EventEngine::nEvents = 0;
#endif // _DEBUG

Event* EventEngine::firstEvent() const {
    return _firstEvent;
}

void EventEngine::postFrameCleanup() {
    _memory.reset();
    _firstEvent = nullptr;
    _lastEvent = nullptr;
#ifdef _DEBUG
    nEvents = 0;
#endif // _DEBUG
}

void EventEngine::registerEventAction(Event::Type type, std::string identifier,
                                      std::optional<Dictionary> filter)
{
    ActionInfo ai = {
        .type = type,
        .id = nextRegisteredEventId,
        .isEnabled = true,
        .action = std::move(identifier),
        .filter = std::move(filter)
    };
    const auto it = _eventActions.find(type);
    if (it != _eventActions.end()) {
        it->second.push_back(ai);
    }
    else {
        _eventActions[type] = { std::move(ai) };
    }

    nextRegisteredEventId++;
}

void EventEngine::registerEventTopic(size_t topicId, Event::Type type,
                                     ScriptCallback callback)
{
    TopicInfo ti;
    ti.id = static_cast<uint32_t>(topicId);
    ti.callback = std::move(callback);

    _eventTopics[type].push_back(ti);
}

void EventEngine::unregisterEventAction(Event::Type type, const std::string& identifier,
                                        const std::optional<Dictionary>& filter)
{
    const auto it = _eventActions.find(type);
    if (it != _eventActions.end()) {
        const auto jt = std::ranges::find_if(
            it->second,
            [identifier, filter](const ActionInfo& ai) {
                const bool a = ai.action == identifier;
                const bool f = !filter.has_value() || *filter == ai.filter;
                return a && f;
            }
        );
        if (jt != it->second.end()) {
            it->second.erase(jt);
        }
    }
}

void EventEngine::unregisterEventAction(uint32_t identifier) {
    for (auto it = _eventActions.begin(); it != _eventActions.end(); it++) {
        for (auto jt = it->second.begin(); jt != it->second.end(); jt++) {
            if (jt->id == identifier) {
                it->second.erase(jt);

                // This might have been the last action so we might need to remove the
                // entry altogether
                if (it->second.empty()) {
                    _eventActions.erase(it);
                }

                // The identifier is unique so we can stop after this
                return;
            }
        }
    }

    // If we get this far, we haven't found the identifier
    throw RuntimeError(std::format(
        "Could not find event with identifier '{}'", identifier
    ));
}

void EventEngine::unregisterEventTopic(size_t topicId, Event::Type type) {
    const auto it = _eventTopics.find(type);
    if (it == _eventTopics.end()) {
        LWARNING(std::format("Could not find registered event '{}'", toString(type)));
        return;
    }

    const auto jt = std::ranges::find_if(
        it->second,
        [topicId](const TopicInfo& ti) { return ti.id == topicId; }
    );
    if (jt != it->second.end()) {
        it->second.erase(jt);

        // This might have been the last action so we might need to remove the entry
        // altogether
        if (it->second.empty()) {
            _eventTopics.erase(it);
        }
    }
    else {
        LWARNING(std::format(
            "Could not find registered event '{}' with topicId: {}",
            toString(type), topicId)
        );
    }
}

std::vector<EventEngine::ActionInfo> EventEngine::registeredActions() const {
    std::vector<EventEngine::ActionInfo> result;
    result.reserve(_eventActions.size());
    using Type = Event::Type;
    for (const std::pair<const Type, std::vector<ActionInfo>>& p : _eventActions) {
        result.insert(result.end(), p.second.begin(), p.second.end());
    }
    return result;
}

const std::unordered_map<Event::Type, std::vector<EventEngine::ActionInfo>>&
EventEngine::eventActions() const
{
    return _eventActions;
}

void EventEngine::enableEvent(uint32_t identifier) {
    using Type = Event::Type;
    for (std::pair<const Type, std::vector<ActionInfo>>& p : _eventActions) {
        for (ActionInfo& ai : p.second) {
            if (ai.id == identifier) {
                ai.isEnabled = true;
                break;
            }
        }
    }
}

void EventEngine::disableEvent(uint32_t identifier) {
    using Type = Event::Type;
    for (std::pair<const Type, std::vector<ActionInfo>>& p : _eventActions) {
        for (ActionInfo& ai : p.second) {
            if (ai.id == identifier) {
                ai.isEnabled = false;
                break;
            }
        }
    }
}

void EventEngine::triggerActions() const {
    if (_eventActions.empty()) {
        // Nothing to do here
        return;
    }

    const Event* e = _firstEvent;
    while (e) {
        const auto it = _eventActions.find(e->type);
        if (it != _eventActions.end()) {
            const Dictionary params = toParameter(*e);
            for (const ActionInfo& ai : it->second) {
                if (ai.isEnabled &&
                    (!ai.filter.has_value() || params.isSubset(*ai.filter)))
                {
                    // No sync because events are always synced and sent to the connected
                    // nodes and peers
                    global::actionManager->triggerAction(
                        ai.action,
                        params,
                        ActionManager::ShouldBeSynchronized::No
                    );
                }
            }
        }

        e = e->next;
    }
}

void EventEngine::triggerTopics() const {
    if (_eventTopics.empty()) {
        // Nothing to do here
        return;
    }

    // Collect the pruned URIs together with the position of the event that pruned them
    std::vector<std::pair<size_t, st    d::string_view>> prunedUris;
    size_t index = 0;
    for (const Event* e = _firstEvent; e; e = e->next) {
        if (e->type == Event::Type::PropertyTreePruned) {
            const std::string_view uri =
                static_cast<const EventPropertyTreePruned*>(e)->uri;
            prunedUris.emplace_back(index, uri);
        }
        index++;
    }

    // Returns whether the `uri`, or one of its parents, was pruned by an event that comes
    // after the event at position `i`
    auto isPrunedLater = [&prunedUris](size_t i, std::string_view uri) {
        return std::ranges::any_of(
            prunedUris,
            [i, uri](const std::pair<size_t, std::string_view>& p) {
                const bool containsUri = uri.starts_with(p.second) &&
                    (uri.size() == p.second.size() || uri[p.second.size()] == '.');
                return p.first > i && containsUri;
            }
        );
    };

    const Event* e = _firstEvent;
    index = 0;
    while (e) {
        const auto it = _eventTopics.find(e->type);

        // An update to a part of the property tree that is removed later in the same
        // frame is not sent, as a client receiving it would request properties that no
        // longer exist
        const bool isStale = e->type == Event::Type::PropertyTreeUpdated &&
            isPrunedLater(index, static_cast<const EventPropertyTreeUpdated*>(e)->uri);

        if (it != _eventTopics.end() && !isStale) {
            const Dictionary params = toParameter(*e);
            for (const TopicInfo& ti : it->second) {
                ti.callback(params);
            }
        }

        e = e->next;
        index++;
    }
}

LuaLibrary EventEngine::luaLibrary() {
    return {
        "event",
        {
            codegen::lua::RegisterEventAction,
            codegen::lua::UnregisterEventAction,
            codegen::lua::RegisteredEvents,
            codegen::lua::EnableEvent,
            codegen::lua::DisableEvent
        }
    };
}
} // namespace openspace
