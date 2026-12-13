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

#include <catch2/catch_test_macros.hpp>

#include <openspace/events/event.h>
#include <openspace/events/eventengine.h>
#include <string>
#include <vector>

using namespace openspace;

namespace {
    // Registers a topic for the `PropertyTreeUpdated` events of the `engine` and returns
    // the URIs of all events that are sent to it when the topics are triggered
    std::vector<std::string> triggeredUpdates(EventEngine& engine) {
        std::vector<std::string> uris;
        engine.registerEventTopic(
            0,
            Event::Type::PropertyTreeUpdated,
            [&uris](Dictionary d) { uris.push_back(d.value<std::string>("Uri")); }
        );
        engine.triggerTopics();
        engine.unregisterEventTopic(0, Event::Type::PropertyTreeUpdated);
        engine.postFrameCleanup();
        return uris;
    }
} // namespace

TEST_CASE("EventEngine: Update Without Pruning", "[eventengine]") {
    EventEngine engine;
    engine.publishEvent<EventPropertyTreeUpdated>("Scene.A.Renderable");
    engine.publishEvent<EventPropertyTreeUpdated>("Scene.B");

    const std::vector<std::string> uris = triggeredUpdates(engine);
    REQUIRE(uris.size() == 2);
    CHECK(uris[0] == "Scene.A.Renderable");
    CHECK(uris[1] == "Scene.B");
}

TEST_CASE("EventEngine: Update Before Pruning Parent", "[eventengine]") {
    EventEngine engine;
    engine.publishEvent<EventPropertyTreeUpdated>("Scene.A.Renderable.Layers");
    engine.publishEvent<EventPropertyTreeUpdated>("Scene.AB");
    engine.publishEvent<EventPropertyTreePruned>("Scene.A");

    const std::vector<std::string> uris = triggeredUpdates(engine);
    REQUIRE(uris.size() == 1);
    CHECK(uris[0] == "Scene.AB");
}

TEST_CASE("EventEngine: Update Before Pruning Same", "[eventengine]") {
    EventEngine engine;
    engine.publishEvent<EventPropertyTreeUpdated>("Scene.A");
    engine.publishEvent<EventPropertyTreePruned>("Scene.A");

    const std::vector<std::string> uris = triggeredUpdates(engine);
    CHECK(uris.empty());
}

TEST_CASE("EventEngine: Update After Pruning", "[eventengine]") {
    EventEngine engine;
    engine.publishEvent<EventPropertyTreePruned>("Scene.A");
    engine.publishEvent<EventPropertyTreeUpdated>("Scene.A");

    const std::vector<std::string> uris = triggeredUpdates(engine);
    REQUIRE(uris.size() == 1);
    CHECK(uris[0] == "Scene.A");
}
