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

#include <modules/base/basemodule.h>

#include <modules/base/dashboard/dashboarditemangle.h>
#include <modules/base/dashboard/dashboarditemastrocast.h>
#include <modules/base/dashboard/dashboarditemcameraorientation.h>
#include <modules/base/dashboard/dashboarditemdate.h>
#include <modules/base/dashboard/dashboarditemdistance.h>
#include <modules/base/dashboard/dashboarditemelapsedtime.h>
#include <modules/base/dashboard/dashboarditemframerate.h>
#include <modules/base/dashboard/dashboarditeminputstate.h>
#include <modules/base/dashboard/dashboarditemmission.h>
#include <modules/base/dashboard/dashboarditempropertyvalue.h>
#include <modules/base/dashboard/dashboarditemsimulationincrement.h>
#include <modules/base/dashboard/dashboarditemspacing.h>
#include <modules/base/dashboard/dashboarditemtext.h>
#include <modules/base/dashboard/dashboarditemtimevaryingtext.h>
#include <modules/base/dashboard/dashboarditemvelocity.h>
#include <modules/base/lightsource/cameralightsource.h>
#include <modules/base/lightsource/scenegraphlightsource.h>
#include <modules/base/rendering/grids/renderableboxgrid.h>
#include <modules/base/rendering/grids/renderablegrid.h>
#include <modules/base/rendering/grids/renderableradialgrid.h>
#include <modules/base/rendering/grids/renderablesphericalgrid.h>
#include <modules/base/rendering/linesegments/renderableinterpolatedlinesegments.h>
#include <modules/base/rendering/linesegments/renderablelinesegments.h>
#include <modules/base/rendering/pointcloud/renderableinterpolatedpoints.h>
#include <modules/base/rendering/pointcloud/renderablepointcloud.h>
#include <modules/base/rendering/pointcloud/renderablepolygoncloud.h>
#include <modules/base/rendering/pointcloud/sizemappingcomponent.h>
#include <modules/base/rendering/renderablecartesianaxes.h>
#include <modules/base/rendering/renderablechernofffaces.h>
#include <modules/base/rendering/renderabledisc.h>
#include <modules/base/rendering/renderabledistancelabel.h>
#include <modules/base/rendering/renderablelabel.h>
#include <modules/base/rendering/renderablemodel.h>
#include <modules/base/rendering/renderablenodearrow.h>
#include <modules/base/rendering/renderablenodeline.h>
#include <modules/base/rendering/renderablesphereimagelocal.h>
#include <modules/base/rendering/renderablesphereimageonline.h>
#include <modules/base/rendering/renderableswitch.h>
#include <modules/base/rendering/renderabletrailorbit.h>
#include <modules/base/rendering/renderabletrailtrajectory.h>
#include <modules/base/rendering/renderableplaneimagelocal.h>
#include <modules/base/rendering/renderableplaneimageonline.h>
#include <modules/base/rendering/renderableplanetimevaryingimage.h>
#include <modules/base/rendering/renderableprism.h>
#include <modules/base/rendering/renderabletimevaryingsphere.h>
#include <modules/base/rendering/screenspacedashboard.h>
#include <modules/base/rendering/screenspacedate.h>
#include <modules/base/rendering/screenspaceimagelocal.h>
#include <modules/base/rendering/screenspaceimageonline.h>
#include <modules/base/rendering/screenspaceinsetblackout.h>
#include <modules/base/rendering/screenspacerenderablerenderable.h>
#include <modules/base/rendering/screenspacetext.h>
#include <modules/base/rendering/screenspacetimevaryingimageonline.h>
#include <modules/base/rotation/constantrotation.h>
#include <modules/base/rotation/fixedrotation.h>
#include <modules/base/rotation/globerotation.h>
#include <modules/base/rotation/luarotation.h>
#include <modules/base/rotation/multirotation.h>
#include <modules/base/rotation/staticrotation.h>
#include <modules/base/rotation/timelinerotation.h>
#include <modules/base/scale/luascale.h>
#include <modules/base/scale/multiscale.h>
#include <modules/base/scale/nonuniformstaticscale.h>
#include <modules/base/scale/staticscale.h>
#include <modules/base/scale/timedependentscale.h>
#include <modules/base/scale/timelinescale.h>
#include <modules/base/task/convertmodeltask.h>
#include <modules/base/translation/globetranslation.h>
#include <modules/base/translation/luatranslation.h>
#include <modules/base/translation/multitranslation.h>
#include <modules/base/translation/statictranslation.h>
#include <modules/base/translation/timelinetranslation.h>
#include <modules/base/timeframe/timeframeinterval.h>
#include <modules/base/timeframe/timeframeunion.h>
#include <openspace/documentation/documentation.h>
#include <openspace/misc/assert.h>
#include <openspace/misc/templatefactory.h>
#include <openspace/misc/dictionary.h>
#include <openspace/opengl/texturemanager.h>
#include <openspace/scripting/lualibrary.h>
#include <openspace/util/factorymanager.h>

namespace openspace {

opengl::ProgramObjectManager BaseModule::ProgramObjectManager;
opengl::TextureManager BaseModule::TextureManager;

BaseModule::BaseModule()
    : OpenSpaceModule(BaseModule::Name)
{}

void BaseModule::internalInitialize(const Dictionary&) {
    TemplateFactory<ScreenSpaceRenderable>* fSsRenderable =
        FactoryManager::ref().factory<ScreenSpaceRenderable>();
    assert_msg(fSsRenderable, "ScreenSpaceRenderable factory was not created");

    fSsRenderable->registerClass<ScreenSpaceDashboard>("ScreenSpaceDashboard");
    fSsRenderable->registerClass<ScreenSpaceImageLocal>("ScreenSpaceImageLocal");
    fSsRenderable->registerClass<ScreenSpaceImageOnline>("ScreenSpaceImageOnline");
    fSsRenderable->registerClass<ScreenSpaceInsetBlackout>("ScreenSpaceInsetBlackout");
    fSsRenderable->registerClass<ScreenSpaceRenderableRenderable>(
        "ScreenSpaceRenderableRenderable"
    );
    fSsRenderable->registerClass<ScreenSpaceTimeVaryingImageOnline>(
        "ScreenSpaceTimeVaryingImageOnline"
    );
    fSsRenderable->registerClass<ScreenSpaceDate>("ScreenSpaceDate");
    fSsRenderable->registerClass<ScreenSpaceText>("ScreenSpaceText");


    TemplateFactory<DashboardItem>* fDashboard =
        FactoryManager::ref().factory<DashboardItem>();
    assert_msg(fDashboard, "Dashboard factory was not created");

    fDashboard->registerClass<DashboardItemAngle>("DashboardItemAngle");
    fDashboard->registerClass<DashboardItemAstrocast>("DashboardItemAstrocast");
    fDashboard->registerClass<DashboardItemCameraOrientation>(
        "DashboardItemCameraOrientation"
    );
    fDashboard->registerClass<DashboardItemDate>("DashboardItemDate");
    fDashboard->registerClass<DashboardItemDistance>("DashboardItemDistance");
    fDashboard->registerClass<DashboardItemElapsedTime>("DashboardItemElapsedTime");
    fDashboard->registerClass<DashboardItemFramerate>("DashboardItemFramerate");
    fDashboard->registerClass<DashboardItemInputState>("DashboardItemInputState");
    fDashboard->registerClass<DashboardItemMission>("DashboardItemMission");
    fDashboard->registerClass<DashboardItemPropertyValue>(
        "DashboardItemPropertyValue"
    );
    fDashboard->registerClass<DashboardItemSimulationIncrement>(
        "DashboardItemSimulationIncrement"
    );
    fDashboard->registerClass<DashboardItemSpacing>("DashboardItemSpacing");
    fDashboard->registerClass<DashboardItemText>("DashboardItemText");
    fDashboard->registerClass<DashboardItemTimeVaryingText>(
        "DashboardItemTimeVaryingText"
    );
    fDashboard->registerClass<DashboardItemVelocity>("DashboardItemVelocity");


    TemplateFactory<LightSource>* fLightSource =
        FactoryManager::ref().factory<LightSource>();
    assert_msg(fLightSource, "Light Source factory was not created");

    fLightSource->registerClass<CameraLightSource>("CameraLightSource");
    fLightSource->registerClass<SceneGraphLightSource>("SceneGraphLightSource");


    TemplateFactory<Renderable>* fRenderable =
        FactoryManager::ref().factory<Renderable>();
    assert_msg(fRenderable, "Renderable factory was not created");

    fRenderable->registerClass<RenderableBoxGrid>("RenderableBoxGrid");
    fRenderable->registerClass<RenderableCartesianAxes>("RenderableCartesianAxes");
    fRenderable->registerClass<RenderableChernoffFaces>("RenderableChernoffFaces");
    fRenderable->registerClass<RenderableDisc>("RenderableDisc");
    fRenderable->registerClass<RenderableDistanceLabel>("RenderableDistanceLabel");
    fRenderable->registerClass<RenderableGrid>("RenderableGrid");
    fRenderable->registerClass<RenderableLabel>("RenderableLabel");
    fRenderable->registerClass<RenderableInterpolatedLineSegments>(
        "RenderableInterpolatedLineSegments"
    );
    fRenderable->registerClass<RenderableLineSegments>("RenderableLineSegments");
    fRenderable->registerClass<RenderableModel>("RenderableModel");
    fRenderable->registerClass<RenderableNodeArrow>("RenderableNodeArrow");
    fRenderable->registerClass<RenderableNodeLine>("RenderableNodeLine");
    fRenderable->registerClass<RenderablePlaneImageLocal>("RenderablePlaneImageLocal");
    fRenderable->registerClass<RenderablePlaneImageOnline>("RenderablePlaneImageOnline");
    fRenderable->registerClass<RenderablePlaneTimeVaryingImage>(
        "RenderablePlaneTimeVaryingImage"
    );
    fRenderable->registerClass<RenderableInterpolatedPoints>(
        "RenderableInterpolatedPoints"
    );
    fRenderable->registerClass<RenderablePointCloud>("RenderablePointCloud");
    fRenderable->registerClass<RenderablePolygonCloud>("RenderablePolygonCloud");
    fRenderable->registerClass<RenderablePrism>("RenderablePrism");
    fRenderable->registerClass<RenderableTimeVaryingSphere>(
        "RenderableTimeVaryingSphere"
    );
    fRenderable->registerClass<RenderableRadialGrid>("RenderableRadialGrid");
    fRenderable->registerClass<RenderableSphereImageLocal>("RenderableSphereImageLocal");
    fRenderable->registerClass<RenderableSphereImageOnline>(
        "RenderableSphereImageOnline"
    );
    fRenderable->registerClass<RenderableSwitch>("RenderableSwitch");
    fRenderable->registerClass<RenderableSphericalGrid>("RenderableSphericalGrid");
    fRenderable->registerClass<RenderableTrailOrbit>("RenderableTrailOrbit");
    fRenderable->registerClass<RenderableTrailTrajectory>("RenderableTrailTrajectory");


    TemplateFactory<Rotation>* fRotation = FactoryManager::ref().factory<Rotation>();
    assert_msg(fRotation, "Rotation factory was not created");

    fRotation->registerClass<ConstantRotation>("ConstantRotation");
    fRotation->registerClass<FixedRotation>("FixedRotation");
    fRotation->registerClass<GlobeRotation>("GlobeRotation");
    fRotation->registerClass<LuaRotation>("LuaRotation");
    fRotation->registerClass<MultiRotation>("MultiRotation");
    fRotation->registerClass<StaticRotation>("StaticRotation");
    fRotation->registerClass<TimelineRotation>("TimelineRotation");


    TemplateFactory<Scale>* fScale = FactoryManager::ref().factory<Scale>();
    assert_msg(fScale, "Scale factory was not created");

    fScale->registerClass<LuaScale>("LuaScale");
    fScale->registerClass<MultiScale>("MultiScale");
    fScale->registerClass<NonUniformStaticScale>("NonUniformStaticScale");
    fScale->registerClass<StaticScale>("StaticScale");
    fScale->registerClass<TimeDependentScale>("TimeDependentScale");
    fScale->registerClass<TimelineScale>("TimelineScale");


    TemplateFactory<TimeFrame>* fTimeFrame = FactoryManager::ref().factory<TimeFrame>();
    assert_msg(fTimeFrame, "Scale factory was not created");

    fTimeFrame->registerClass<TimeFrameInterval>("TimeFrameInterval");
    fTimeFrame->registerClass<TimeFrameUnion>("TimeFrameUnion");


    TemplateFactory<Translation>* fTranslation =
        FactoryManager::ref().factory<Translation>();
    assert_msg(fTranslation, "Translation factory was not created");

    fTranslation->registerClass<GlobeTranslation>("GlobeTranslation");
    fTranslation->registerClass<LuaTranslation>("LuaTranslation");
    fTranslation->registerClass<MultiTranslation>("MultiTranslation");
    fTranslation->registerClass<StaticTranslation>("StaticTranslation");
    fTranslation->registerClass<TimelineTranslation>("TimelineTranslation");


    TemplateFactory<Task>* fTask = FactoryManager::ref().factory<Task>();
    assert_msg(fTask, "Task factory was not created");

    fTask->registerClass<ConvertModelTask>("ConvertModelTask");
}

void BaseModule::internalDeinitializeGL() {
    ProgramObjectManager.releaseAll(opengl::ProgramObjectManager::Warnings::Yes);
    TextureManager.releaseAll(opengl::TextureManager::Warnings::Yes);
}

std::vector<Documentation> BaseModule::documentations() const {
    return {
        DashboardItemAngle::Documentation(),
        DashboardItemAstrocast::Documentation(),
        DashboardItemCameraOrientation::Documentation(),
        DashboardItemDate::Documentation(),
        DashboardItemDistance::Documentation(),
        DashboardItemElapsedTime::Documentation(),
        DashboardItemFramerate::Documentation(),
        DashboardItemInputState::Documentation(),
        DashboardItemMission::Documentation(),
        DashboardItemPropertyValue::Documentation(),
        DashboardItemSimulationIncrement::Documentation(),
        DashboardItemSpacing::Documentation(),
        DashboardItemText::Documentation(),
        DashboardItemTimeVaryingText::Documentation(),
        DashboardItemVelocity::Documentation(),

        CameraLightSource::Documentation(),
        SceneGraphLightSource::Documentation(),

        RenderableBoxGrid::Documentation(),
        RenderableCartesianAxes::Documentation(),
        RenderableChernoffFaces::Documentation(),
        RenderableDisc::Documentation(),
        RenderableDistanceLabel::Documentation(),
        RenderableGrid::Documentation(),
        RenderableInterpolatedLineSegments::Documentation(),
        RenderableInterpolatedPoints::Documentation(),
        RenderableLabel::Documentation(),
        RenderableLineSegments::Documentation(),
        RenderableModel::Documentation(),
        RenderableNodeArrow::Documentation(),
        RenderableNodeLine::Documentation(),
        RenderablePlaneImageLocal::Documentation(),
        RenderablePlaneImageOnline::Documentation(),
        RenderablePlaneTimeVaryingImage::Documentation(),
        RenderablePointCloud::Documentation(),
        RenderablePolygonCloud::Documentation(),
        RenderablePrism::Documentation(),
        RenderableRadialGrid::Documentation(),
        RenderableSphereImageLocal::Documentation(),
        RenderableSphereImageOnline::Documentation(),
        RenderableSphericalGrid::Documentation(),
        RenderableSwitch::Documentation(),
        RenderableTimeVaryingSphere::Documentation(),
        RenderableTrailOrbit::Documentation(),
        RenderableTrailTrajectory::Documentation(),

        SizeMappingComponent::Documentation(),

        ScreenSpaceDashboard::Documentation(),
        ScreenSpaceDate::Documentation(),
        ScreenSpaceImageLocal::Documentation(),
        ScreenSpaceImageOnline::Documentation(),
        ScreenSpaceInsetBlackout::Documentation(),
        ScreenSpaceRenderableRenderable::Documentation(),
        ScreenSpaceText::Documentation(),
        ScreenSpaceTimeVaryingImageOnline::Documentation(),

        ConstantRotation::Documentation(),
        FixedRotation::Documentation(),
        GlobeRotation::Documentation(),
        LuaRotation::Documentation(),
        MultiRotation::Documentation(),
        StaticRotation::Documentation(),
        TimelineRotation::Documentation(),

        LuaScale::Documentation(),
        MultiScale::Documentation(),
        NonUniformStaticScale::Documentation(),
        StaticScale::Documentation(),
        TimeDependentScale::Documentation(),
        TimelineScale::Documentation(),

        TimeFrameInterval::Documentation(),
        TimeFrameUnion::Documentation(),

        GlobeTranslation::Documentation(),
        LuaTranslation::Documentation(),
        MultiTranslation::Documentation(),
        StaticTranslation::Documentation(),
        TimelineTranslation::Documentation(),

        ConvertModelTask::Documentation()
    };
}

std::vector<LuaLibrary> BaseModule::luaLibraries() const {
    return {
        RenderableModel::luaLibrary(),
        ScreenSpaceDashboard::luaLibrary()
    };
}

} // namespace openspace
