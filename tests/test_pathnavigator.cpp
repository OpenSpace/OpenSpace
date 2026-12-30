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

#include <openspace/camera/camera.h>
#include <openspace/engine/globals.h>
#include <openspace/misc/defer.h>
#include <openspace/misc/dictionary.h>
#include <openspace/navigation/navigationhandler.h>
#include <openspace/navigation/pathnavigator.h>
#include <openspace/rendering/renderengine.h>
#include <openspace/scene/scene.h>
#include <openspace/scene/sceneinitializer.h>
#include <memory>

using namespace openspace;

TEST_CASE("PathNavigator: Explicit target up without roll", "[pathnavigator]") {
    Scene scene(std::make_unique<SceneInitializer>());
    NavigationHandler handler;
    Scene* previousScene = global::renderEngine->scene();
    NavigationHandler* previousHandler = global::navigationHandler;
    global::renderEngine->setScene(&scene);
    global::navigationHandler = &handler;
    defer {
        global::navigationHandler = previousHandler;
        global::renderEngine->setScene(previousScene);
    };

    handler.setCamera(scene.camera());
    handler.setFocusNode(scene.root());
    scene.camera()->setPosition(glm::dvec3(2e6, 0.0, 0.0));
    scene.camera()->setRotation(glm::dquat(1.0, 0.0, 0.0, 0.0));

    const glm::dvec3 position(1e6, 0.0, 0.0);
    glm::dvec3 expectedUp(0.0, 0.0, 1.0);
    Dictionary instruction;
    instruction.setValue("Duration", 0.0);
    instruction.setValue("PathType", std::string("Linear"));
    SECTION("Node") {
        instruction.setValue("TargetType", std::string("Node"));
        instruction.setValue("Target", std::string("Root"));
        instruction.setValue("Position", position);
        instruction.setValue("UseTargetUpDirection", true);
    }
    SECTION("Navigation state") {
        Dictionary state;
        state.setValue("Anchor", std::string("Root"));
        state.setValue("Position", position);
        state.setValue("Up", expectedUp);
        instruction.setValue("TargetType", std::string("NavigationState"));
        instruction.setValue("NavigationState", state);
    }
    SECTION("Node without an up request") {
        instruction.setValue("TargetType", std::string("Node"));
        instruction.setValue("Target", std::string("Root"));
        instruction.setValue("Position", position);
        expectedUp = glm::dvec3(0.0, 1.0, 0.0);
    }

    PathNavigator& navigator = handler.pathNavigator();
    navigator.createPath(instruction);
    REQUIRE(navigator.hasCurrentPath());
    navigator.startPath();
    navigator.updateCamera(0.01);
    CHECK(glm::distance(scene.camera()->lookUpVectorWorldSpace(), expectedUp) < 1e-8);
}
