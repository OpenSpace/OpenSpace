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

#ifndef __OPENSPACE_CORE___NAVIGATIONHANDLER___H__
#define __OPENSPACE_CORE___NAVIGATIONHANDLER___H__

#include <openspace/properties/propertyowner.h>

#include <openspace/glm.h>
#include <openspace/navigation/keyframenavigator.h>
#include <openspace/navigation/navigationstate.h>
#include <openspace/navigation/orbitalnavigator/orbitalnavigator.h>
#include <openspace/navigation/pathnavigator.h>
#include <openspace/properties/scalar/boolproperty.h>
#include <openspace/properties/scalar/floatproperty.h>
#include <openspace/util/keys.h>
#include <openspace/util/mouse.h>
#include <filesystem>
#include <functional>
#include <optional>
#include <string_view>
#include <variant>

namespace openspace {

class Camera;
struct LuaLibrary;
struct NavigationState;
struct NodeCameraStateSpec;
class SceneGraphNode;

/**
 * The NavigationHandler is responsible for updating the camera, and switching between
 * different navigation modes (navigators).
 */
class NavigationHandler : public PropertyOwner {
public:
    NavigationHandler();
    ~NavigationHandler() override;

    void initialize();
    void deinitialize();

    // Mutators
    void setFocusNode(SceneGraphNode* node);
    void setCamera(Camera* camera);
    void setInterpolationTime(float durationInSeconds);

    void updateCamera(double deltaTime);

    void resetNavigationUpdateVariables();

    Camera* camera() const;
    const SceneGraphNode* anchorNode() const;

    const OrbitalNavigator& orbitalNavigator() const;
    OrbitalNavigator& orbitalNavigator();
    KeyframeNavigator& keyframeNavigator();
    PathNavigator& pathNavigator();

    bool isKeyFrameInteractionEnabled() const;
    float jumpToFadeDuration() const;
    float interpolationTime() const;

    NavigationState navigationState() const;
    NavigationState navigationState(const SceneGraphNode& referenceFrame) const;

    void saveNavigationState(const std::filesystem::path& filepath,
        std::string_view referenceFrameIdentifier) const;

    NavigationState loadNavigationState(const std::string& filepath);

    /**
     * Set camera state from a provided navigation state next frame. The actual position
     * will computed from the scene in the same frame as it is set.
     *
     * \param state The navigation state to compute a camera position from
     * \param useTimeStamp If `true`, also set the time based on the time stamp in the
     *        navigation state, if it is provided. If `false`, do not change time
     * \param isCameraInteraction If `IsCameraInteraction::Yes`, a change of the anchor
     *        node caused by the new state is treated as a camera interaction
     */
    void setNavigationStateNextFrame(const NavigationState& state,
        bool useTimeStamp = false,
        OrbitalNavigator::IsCameraInteraction isCameraInteraction =
            OrbitalNavigator::IsCameraInteraction::Yes);

    /**
     * Set camera state from a provided node based camera specification structure, next
     * frame. The camera position will be computed to look at the node provided in the
     * node info. The actual position will computed from the scene in the same frame as it
     * is set.
     *
     * \param spec The node specification from which to compute the resulting camera pose
     * \param isCameraInteraction If `IsCameraInteraction::Yes`, a change of the anchor
     *        node caused by the new state is treated as a camera interaction
     */
    void setCameraFromNodeSpecNextFrame(NodeCameraStateSpec spec,
        OrbitalNavigator::IsCameraInteraction isCameraInteraction =
            OrbitalNavigator::IsCameraInteraction::Yes);

    /**
     * Trigger a transition script after first fading out the rendering, and fading in the
     * rendering when the script is finished. One example use case could be to fade out,
     * move the camera to another focus node, and then fade in.
     *
     * \param transitionScript The Lua script to handle the transition. Can be anything
     * \param fadeDuration An optional duration for the fading. If unspecified, use the
     *        JumpToFadeDuration property
     */
    void triggerFadeToTransition(std::string transitionScript,
        std::optional<float> fadeDuration = std::nullopt);

    /**
     * \return The Lua library that contains all Lua functions available to affect the
     *         interaction
     */
    static LuaLibrary luaLibrary();

private:
    void applyPendingState();
    void updateCameraTransitions();

    Camera* _camera = nullptr;
    std::function<void()> _playbackEndCallback;

    bool _inAnchorApproachSphere = false;
    bool _inAnchorReachSphere = false;
    const SceneGraphNode* _lastAnchor = nullptr;

    OrbitalNavigator _orbitalNavigator;
    KeyframeNavigator _keyframeNavigator;
    PathNavigator _pathNavigator;

    std::optional<std::variant<NodeCameraStateSpec, NavigationState>> _pendingState;
    OrbitalNavigator::IsCameraInteraction _pendingStateIsCameraInteraction =
        OrbitalNavigator::IsCameraInteraction::Yes;

    BoolProperty _useKeyFrameInteraction;
    FloatProperty _jumpToFadeDuration;
};

} // namespace openspace

#endif // __OPENSPACE_CORE___NAVIGATIONHANDLER___H__
