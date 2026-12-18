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

#include <openspace/documentation/documentation.h>
#include <openspace/engine/globals.h>
#include <openspace/engine/windowdelegate.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/lua/lua_helper.h>
#include <openspace/misc/dictionaryluaformatter.h>
#include <openspace/misc/templatefactory.h>
#include <openspace/scene/assetmanager.h>
#include <openspace/scene/asset.h>
#include <openspace/scene/scene.h>
#include <openspace/scene/scenegraphnode.h>
#include <openspace/scene/sceneinitializer.h>
#include <openspace/scripting/scriptengine.h>
#include <openspace/util/factorymanager.h>
#include <openspace/util/resourcesynchronization.h>
#include <algorithm>
#include <exception>
#include <memory>

using namespace openspace;

namespace {
    // Determines whether the next call to `TestSynchronization::start` succeeds or fails
    bool shouldSyncSucceed = false;

    class TestSynchronization final : public ResourceSynchronization {
    public:
        explicit TestSynchronization(const Dictionary&)
            : ResourceSynchronization(std::filesystem::path())
        {}

        std::string generateUid() override {
            return "test";
        }

        std::filesystem::path directory() const override {
            return _synchronizationRoot / "test";
        }

        void start() override {
            _state = shouldSyncSucceed ? State::Resolved : State::Rejected;
        }

        void cancel() override {
            _state = State::Unsynced;
        }
    };
} // namespace

TEST_CASE("AssetLoader: Assertion", "[assetloader]") {
    const Scene scene = Scene(std::make_unique<SceneInitializer>());
    lua::LuaState* state = global::scriptEngine->luaState();
    AssetManager assetLoader(state, absPath("${TESTDIR}/AssetLoaderTest/"));

    CHECK_NOTHROW(assetLoader.add("passassertion"));
    CHECK_NOTHROW(assetLoader.add("failassertion"));
}

TEST_CASE("AssetLoader: Basic Export Import", "[assetloader]") {
    Scene scene = Scene(std::make_unique<SceneInitializer>());
    lua::LuaState* state = global::scriptEngine->luaState();
    AssetManager assetLoader(state, absPath("${TESTDIR}/AssetLoaderTest/"));

    CHECK_NOTHROW(assetLoader.add("require"));
}

TEST_CASE("AssetLoader: Asset Functions", "[assetloader]") {
    const Scene scene = Scene(std::make_unique<SceneInitializer>(1u));
    lua::LuaState* state = global::scriptEngine->luaState();
    AssetManager assetLoader(state, absPath("${TESTDIR}/AssetLoaderTest/"));

    CHECK_NOTHROW(assetLoader.add("assetfunctionsexist"));
}

TEST_CASE("AssetLoader: Retry Failed Synchronization", "[assetloader]") {
    TemplateFactory<ResourceSynchronization>* factory =
        FactoryManager::ref().factory<ResourceSynchronization>();
    REQUIRE(factory);
    if (!factory->hasClass("TestSynchronization")) {
        factory->registerClass<TestSynchronization>("TestSynchronization");
    }

    lua::LuaState* state = global::scriptEngine->luaState();
    AssetManager manager(state, absPath("${TESTDIR}/AssetLoaderTest/"));

    // The failed synchronization causes the root asset to fail, which means that its
    // required asset is synchronized but never initialized
    shouldSyncSucceed = false;
    manager.add("syncfailure");
    manager.update();
    manager.update();

    const std::vector<const Asset*> rootAssets = manager.rootAssets();
    REQUIRE(rootAssets.size() == 1);
    const Asset* root = rootAssets.front();
    const std::vector<const Asset*> allAssets = manager.allAssets();
    const auto it = std::ranges::find_if(
        allAssets,
        [](const Asset* a) { return a->path().stem() == "syncfailurechild"; }
    );
    REQUIRE(it != allAssets.end());
    const Asset* child = *it;

    CHECK(root->isFailed());
    CHECK(child->isSynchronized());
    CHECK_FALSE(child->isInitialized());

    // Adding the root asset again retries the failed synchronization
    shouldSyncSucceed = true;
    manager.add("syncfailure");
    manager.update();
    manager.update();

    CHECK_FALSE(root->isFailed());
    CHECK(root->isInitialized());
    CHECK(child->isInitialized());

    manager.deinitialize();
}
