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

#include <openspace/scene/sceneinitializer.h>

#include <openspace/engine/globals.h>
#include <openspace/engine/openspaceengine.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/exception.h>
#include <openspace/misc/profiling.h>
#include <openspace/rendering/loadingscreen.h>
#include <openspace/scene/scenegraphnode.h>
#include <chrono>
#include <thread>
#include <utility>

namespace openspace {

SceneInitializer::SceneInitializer(unsigned int nThreads)
    : _nThreads(nThreads)
    , _threadPool(nThreads) // The threadpool handles 0 threads gracefully
{}

void SceneInitializer::initializeNode(SceneGraphNode* node) {
    ZoneScoped;

    if (_nThreads == 0) {
        // If we initialize nodes on the main thread, we don't need to update any loading
        // screen as those changes won't be visible anyway as it is rendered on the same
        // main thread

        ZoneScopedN("SingleThreadedInit");
        node->initialize();
        _initializedNodes.push_back(node);
    }
    else {
        auto initFunction = [this, node]() {
            ZoneScopedN("MultiThreadedInit");

            LoadingScreen* loadingScreen = global::openSpaceEngine->loadingScreen();

            LoadingScreen::ProgressInfo progressInfo;
            progressInfo.progress = 1.f;
            if (loadingScreen) {
                loadingScreen->updateItem(
                    node->identifier(),
                    node->guiName(),
                    LoadingScreen::ItemStatus::Initializing,
                    progressInfo
                );
            }

            try {
                node->initialize();
            }
            catch (const RuntimeError& e) {
                LERRORC(e.component, e.message);
            }
            const std::unique_lock lock(_mutex);
            _initializedNodes.push_back(node);
            _initializingNodes.erase(node);

            if (loadingScreen) {
                loadingScreen->updateItem(
                    node->identifier(),
                    node->guiName(),
                    LoadingScreen::ItemStatus::Finished,
                    progressInfo
                );
            }
        };

        LoadingScreen::ProgressInfo progressInfo;
        progressInfo.progress = 0.f;

        LoadingScreen* loadingScreen = global::openSpaceEngine->loadingScreen();
        if (loadingScreen) {
            loadingScreen->updateItem(
                node->identifier(),
                node->guiName(),
                LoadingScreen::ItemStatus::Started,
                progressInfo
            );
        }

        const std::unique_lock lock(_mutex);
        _initializingNodes.insert(node);
        _threadPool.enqueue(initFunction);
    }
}

std::vector<SceneGraphNode*> SceneInitializer::takeInitializedNodes() {
    // Some of the scene graph nodes might still be in the initialization queue and we
    // should wait for those to finish or we end up in some half-initialized state since
    // other parts of the application already know about their existence
    while (_threadPool.hasOutstandingTasks()) {
        std::this_thread::sleep_for(std::chrono::milliseconds(1));
    }

    const std::unique_lock lock(_mutex);
    std::vector<SceneGraphNode*> nodes = std::move(_initializedNodes);
    return nodes;
}

bool SceneInitializer::isInitializing() const {
    const std::unique_lock lock(_mutex);
    return !_initializingNodes.empty();
}

void SceneInitializer::waitForNode(SceneGraphNode* node) const {
    auto begin = std::chrono::high_resolution_clock::now();
    while (true) {
        {
            const std::unique_lock lock(_mutex);
            if (_initializingNodes.find(node) == _initializingNodes.end()) {
                return;
            }
        }

        // Print a message every second
        auto now = std::chrono::high_resolution_clock::now();
        if (now - begin > std::chrono::seconds(1)) {
            LDEBUGC(
                "SceneInitializer",
                std::format(
                    "Waiting for scene graph node '{}' to finish initializing",
                    node->identifier()
                )
            );

            begin = now;
        }
        std::this_thread::sleep_for(std::chrono::milliseconds(50));
    }
}

} // namespace openspace
