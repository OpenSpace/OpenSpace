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

#include <openspace/documentation/core_registration.h>

#include <openspace/data/datamapping.h>
#include <openspace/documentation/documentationengine.h>
#include <openspace/engine/logfactory.h>
#include <openspace/engine/moduleengine.h>
#include <openspace/engine/openspaceengine.h>
#include <openspace/events/eventengine.h>
#include <openspace/interaction/actionmanager.h>
#include <openspace/interaction/keybindingmanager.h>
#include <openspace/interaction/keyframerecordinghandler.h>
#include <openspace/interaction/sessionrecordinghandler.h>
#include <openspace/mission/mission.h>
#include <openspace/mission/missionmanager.h>
#include <openspace/navigation/navigationhandler.h>
#include <openspace/navigation/navigationstate.h>
#include <openspace/navigation/orbitalnavigator/orbitalnavigator.h>
#include <openspace/navigation/path.h>
#include <openspace/navigation/pathnavigator.h>
#include <openspace/network/astrocast.h>
#include <openspace/properties/list/doublelistproperty.h>
#include <openspace/properties/list/intlistproperty.h>
#include <openspace/properties/list/stringlistproperty.h>
#include <openspace/properties/matrix/dmat2property.h>
#include <openspace/properties/matrix/dmat3property.h>
#include <openspace/properties/matrix/dmat4property.h>
#include <openspace/properties/matrix/mat2property.h>
#include <openspace/properties/matrix/mat3property.h>
#include <openspace/properties/matrix/mat4property.h>
#include <openspace/properties/misc/optionproperty.h>
#include <openspace/properties/misc/selectionproperty.h>
#include <openspace/properties/misc/stringproperty.h>
#include <openspace/properties/misc/triggerproperty.h>
#include <openspace/properties/scalar/boolproperty.h>
#include <openspace/properties/scalar/doubleproperty.h>
#include <openspace/properties/scalar/floatproperty.h>
#include <openspace/properties/scalar/intproperty.h>
#include <openspace/properties/scalar/longproperty.h>
#include <openspace/properties/scalar/shortproperty.h>
#include <openspace/properties/scalar/uintproperty.h>
#include <openspace/properties/scalar/ulongproperty.h>
#include <openspace/properties/scalar/ushortproperty.h>
#include <openspace/properties/vector/dvec2property.h>
#include <openspace/properties/vector/dvec3property.h>
#include <openspace/properties/vector/dvec4property.h>
#include <openspace/properties/vector/ivec2property.h>
#include <openspace/properties/vector/ivec3property.h>
#include <openspace/properties/vector/ivec4property.h>
#include <openspace/properties/vector/uvec2property.h>
#include <openspace/properties/vector/uvec3property.h>
#include <openspace/properties/vector/uvec4property.h>
#include <openspace/properties/vector/vec2property.h>
#include <openspace/properties/vector/vec3property.h>
#include <openspace/properties/vector/vec4property.h>
#include <openspace/rendering/colormappingcomponent.h>
#include <openspace/rendering/dashboard.h>
#include <openspace/rendering/dashboarditem.h>
#include <openspace/rendering/labelscomponent.h>
#include <openspace/rendering/renderable.h>
#include <openspace/rendering/renderengine.h>
#include <openspace/rendering/screenspacerenderable.h>
#include <openspace/scene/lightsource.h>
#include <openspace/scene/profile.h>
#include <openspace/scene/rotation.h>
#include <openspace/scene/scale.h>
#include <openspace/scene/scene.h>
#include <openspace/scene/scenegraphnode.h>
#include <openspace/scene/translation.h>
#include <openspace/scene/timeframe.h>
#include <openspace/scripting/scriptengine.h>
#include <openspace/scripting/scriptscheduler.h>
#include <openspace/scripting/systemcapabilitiesbinding.h>
#include <openspace/util/spicemanager.h>
#include <openspace/util/task.h>
#include <openspace/util/time.h>
#include <openspace/util/timerange.h>
#include <openspace/topic/server.h>
#include <openspace/topic/serverinterface.h>
#include <openspace/topic/topics/actionkeybindtopic.h>
#include <openspace/topic/topics/assettreetopic.h>
#include <openspace/topic/topics/authorizationtopic.h>
#include <openspace/topic/topics/camerapathtopic.h>
#include <openspace/topic/topics/cameratopic.h>
#include <openspace/topic/topics/documentationtopic.h>
#include <openspace/topic/topics/downloadeventtopic.h>
#include <openspace/topic/topics/enginemodetopic.h>
#include <openspace/topic/topics/errorlogtopic.h>
#include <openspace/topic/topics/eventtopic.h>
#include <openspace/topic/topics/flightcontrollertopic.h>
#include <openspace/topic/topics/getpropertytopic.h>
#include <openspace/topic/topics/luascripttopic.h>
#include <openspace/topic/topics/missiontopic.h>
#include <openspace/topic/topics/profiletopic.h>
#include <openspace/topic/topics/propertytreetopic.h>
#include <openspace/topic/topics/sessionrecordingtopic.h>
#include <openspace/topic/topics/setpropertytopic.h>
#include <openspace/topic/topics/subscribabletopic.h>
#include <openspace/topic/topics/subscriptiontopic.h>
#include <openspace/topic/topics/timetopic.h>
#include <openspace/topic/topics/triggerpropertytopic.h>
#include <openspace/topic/topics/versiontopic.h>

namespace openspace {

void registerCoreClasses(DocumentationEngine& engine) {
    engine.addDocumentation(LogFactoryDocumentation());

    engine.addDocumentation(DashboardItem::Documentation());

    engine.addDocumentation(ColorMappingComponent::Documentation());
    engine.addDocumentation(LabelsComponent::Documentation());
    engine.addDocumentation(LightSource::Documentation());
    engine.addDocumentation(Mission::Documentation());
    engine.addDocumentation(Renderable::Documentation());
    engine.addDocumentation(Rotation::Documentation());
    engine.addDocumentation(Scale::Documentation());
    engine.addDocumentation(SceneGraphNode::Documentation());
    engine.addDocumentation(ScreenSpaceRenderable::Documentation());
    engine.addDocumentation(Task::Documentation());
    engine.addDocumentation(TimeRange::Documentation());
    engine.addDocumentation(Translation::Documentation());
    engine.addDocumentation(TimeFrame::Documentation());

    engine.addDocumentation(dataloader::DataMapping::Documentation());

    engine.addDocumentation(NavigationState::Documentation());
    engine.addDocumentation(Path::Documentation());
    engine.addDocumentation(ServerInterface::Documentation());
    engine.addDocumentation(Server::Documentation());
}

void registerCoreSchemas(DocumentationEngine& engine) {
    engine.addSchema(ActionKeybindTopic::Schema());
    engine.addSchema(AssetTreeTopic::Schema());
    engine.addSchema(AuthorizationTopic::Schema());
    engine.addSchema(CameraPathTopic::Schema());
    engine.addSchema(CameraTopic::Schema());
    engine.addSchema(DocumentationTopic::Schema());
    engine.addSchema(DownloadEventTopic::Schema());
    engine.addSchema(EngineModeTopic::Schema());
    engine.addSchema(ErrorLogTopic::Schema());
    engine.addSchema(EventTopic::Schema());
    engine.addSchema(FlightControllerTopic::Schema());
    engine.addSchema(GetPropertyTopic::Schema());
    engine.addSchema(LuaScriptTopic::Schema());
    engine.addSchema(MissionTopic::Schema());
    engine.addSchema(ProfileTopic::Schema());
    engine.addSchema(PropertyTreeTopic::Schema());
    engine.addSchema(SessionRecordingTopic::Schema());
    engine.addSchema(SetPropertyTopic::Schema());
    engine.addSchema(SubscribableTopic::Schema());
    engine.addSchema(SubscriptionTopic::Schema());
    engine.addSchema(TimeTopic::Schema());
    engine.addSchema(TriggerPropertyTopic::Schema());
    engine.addSchema(VersionTopic::Schema());

    // Properties
    // List
    engine.addPropertySchema(DoubleListProperty::Schema());
    engine.addPropertySchema(IntListProperty::Schema());
    engine.addPropertySchema(StringListProperty::Schema());
    // Matrix
    engine.addPropertySchema(DMat2Property::Schema());
    engine.addPropertySchema(DMat3Property::Schema());
    engine.addPropertySchema(DMat4Property::Schema());
    engine.addPropertySchema(Mat2Property::Schema());
    engine.addPropertySchema(Mat3Property::Schema());
    engine.addPropertySchema(Mat4Property::Schema());
    // Misc
    engine.addPropertySchema(OptionProperty::Schema());
    engine.addPropertySchema(SelectionProperty::Schema());
    engine.addPropertySchema(StringProperty::Schema());
    engine.addPropertySchema(TriggerProperty::Schema());
    // Scalar
    engine.addPropertySchema(BoolProperty::Schema());
    engine.addPropertySchema(DoubleProperty::Schema());
    engine.addPropertySchema(FloatProperty::Schema());
    engine.addPropertySchema(IntProperty::Schema());
    engine.addPropertySchema(LongProperty::Schema());
    engine.addPropertySchema(ShortProperty::Schema());
    engine.addPropertySchema(UIntProperty::Schema());
    engine.addPropertySchema(ULongProperty::Schema());
    engine.addPropertySchema(UShortProperty::Schema());
    // Vector
    engine.addPropertySchema(DVec2Property::Schema());
    engine.addPropertySchema(DVec3Property::Schema());
    engine.addPropertySchema(DVec4Property::Schema());
    engine.addPropertySchema(IVec2Property::Schema());
    engine.addPropertySchema(IVec3Property::Schema());
    engine.addPropertySchema(IVec4Property::Schema());
    engine.addPropertySchema(UVec2Property::Schema());
    engine.addPropertySchema(UVec3Property::Schema());
    engine.addPropertySchema(UVec4Property::Schema());
    engine.addPropertySchema(Vec2Property::Schema());
    engine.addPropertySchema(Vec3Property::Schema());
    engine.addPropertySchema(Vec4Property::Schema());

    // SubscribableData
    engine.addSubscribableSchema(ScriptScheduler::Schema());
}

// NOTE: should this be in the documentation/core_reg.cpp file? Seems to be here just
//       because it has the same method name (and similar implementation) as the
//       documentation version.
void registerCoreClasses(ScriptEngine& engine) {
    engine.addLibrary(Dashboard::luaLibrary());
    engine.addLibrary(EventEngine::luaLibrary());
    engine.addLibrary(MissionManager::luaLibrary());
    engine.addLibrary(ModuleEngine::luaLibrary());
    engine.addLibrary(OpenSpaceEngine::luaLibrary());
    engine.addLibrary(Astrocast::luaLibrary());
    engine.addLibrary(Profile::luaLibrary());
    engine.addLibrary(RenderEngine::luaLibrary());
    engine.addLibrary(SpiceManager::luaLibrary());
    engine.addLibrary(Scene::luaLibrary());
    engine.addLibrary(Time::luaLibrary());
    engine.addLibrary(ActionManager::luaLibrary());
    engine.addLibrary(KeybindingManager::luaLibrary());
    engine.addLibrary(KeyframeRecordingHandler::luaLibrary());
    engine.addLibrary(NavigationHandler::luaLibrary());
    engine.addLibrary(OrbitalNavigator::luaLibrary());
    engine.addLibrary(PathNavigator::luaLibrary());
    engine.addLibrary(SessionRecordingHandler::luaLibrary());
    engine.addLibrary(ScriptScheduler::luaLibrary());
    engine.addLibrary(generalSystemCapabilities());
    engine.addLibrary(openglSystemCapabilities());
}

} // namespace openspace
