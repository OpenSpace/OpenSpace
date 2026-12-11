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

#ifndef __OPENSPACE_MODULE_SKYBROWSER___SKYBROWSERMODULE___H__
#define __OPENSPACE_MODULE_SKYBROWSER___SKYBROWSERMODULE___H__

#include <openspace/util/openspacemodule.h>

#include <modules/skybrowser/include/utility.h>
#include <modules/skybrowser/include/wwtdatahandler.h>
#include <openspace/glm.h>
#include <openspace/properties/misc/stringproperty.h>
#include <openspace/properties/scalar/boolproperty.h>
#include <openspace/properties/scalar/doubleproperty.h>
#include <filesystem>
#include <string_view>

namespace openspace {

class SceneGraphNode;
class TargetBrowserPair;

class SkyBrowserModule : public OpenSpaceModule {
public:
    constexpr static const char* Name = "SkyBrowser";

    SkyBrowserModule();

    std::vector<std::unique_ptr<TargetBrowserPair>>& pairs();
    int nPairs() const;
    TargetBrowserPair* pair(std::string_view id) const;
    const WwtDataHandler& wwtDataHandler() const;
    std::string selectedBrowserId() const;
    std::string selectedTargetId() const;
    int uniqueIdentifierCounter() const;

    void setSelectedBrowser(std::string_view id);
    void setHoverIndicator(SceneGraphNode* circle);

    // Rotation, animation, placement
    void lookAtTarget(std::string_view id);

    // Pass in galactic coordinate
    void startRotatingCamera(const glm::dvec3& endAnimation);
    double targetAnimationSpeed() const;
    double browserAnimationSpeed() const;
    double spaceCraftAnimationTime() const;

    std::string wwtImageCollectionUrl() const;
    std::string wwtBrowserUrl() const;

    bool isCameraInSolarSystem() const;
    bool isSelectedPairFacingCamera() const;
    bool isSelectedPairUsingRae() const;

    // Managing the target browser pairs
    void removeTargetBrowserPair(std::string_view id);
    void addTargetBrowserPair(std::string_view targetId, std::string_view browserId);

    // Hover indicator
    void moveHoverIndicator(const std::string& imageUrl, bool useScript = true);
    void disableHoverIndicator(bool useScript = true);

    // Image collection handling
    void loadImages(const std::string& root, const std::filesystem::path& directory);
    int nLoadedImages() const;

    int topicUpdateInterval() const;

    LuaLibrary luaLibrary() const override;
    std::vector<openspace::Documentation> documentations() const override;
    static openspace::Documentation Documentation();

protected:
    void internalInitialize(const Dictionary& dict) override;

private:
    void incrementallyRotateCamera();
    void incrementallyAnimateTargets();

    BoolProperty _allowCameraRotation;
    DoubleProperty _cameraRotationSpeed;
    DoubleProperty _targetAnimationSpeed;
    DoubleProperty _browserAnimationSpeed;
    BoolProperty _hideTargetsBrowsersWithGui;
    BoolProperty _inverseZoomDirection;
    BoolProperty _synchronizeAim;
    DoubleProperty _spaceCraftAnimationTime;
    StringProperty _wwtImageCollectionUrl;
    StringProperty _wwtBrowserUrl;

    // The browsers and targets
    std::vector<std::unique_ptr<TargetBrowserPair>> _targetsBrowsers;
    SceneGraphNode* _hoverIndicator = nullptr;
    /// Currently selected browser
    std::string _selectedBrowser;
    int _uniqueIdentifierCounter = 0;
    int _topicUpdateInterval = 100;

    // Flags
    bool _isCameraInSolarSystem = true;

    // Animation of rotation of camera to look at coordinate galactic coordinates
    Animation<glm::dvec3> _cameraRotation =
        Animation(glm::dvec3(0.0), glm::dvec3(0.0), 0.0);

    // Data handler for the image collections
    WwtDataHandler _dataHandler;
};

} // namespace openspace

#endif // __OPENSPACE_MODULE_SKYBROWSER___SKYBROWSERMODULE___H__
