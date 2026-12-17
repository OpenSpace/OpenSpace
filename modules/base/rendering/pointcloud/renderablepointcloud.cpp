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

#include <modules/base/rendering/pointcloud/renderablepointcloud.h>

#include <modules/base/basemodule.h>
#include <openspace/documentation/documentation.h>
#include <openspace/engine/globals.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/format.h>
#include <openspace/io/texture/texturereader.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/assert.h>
#include <openspace/misc/dictionary.h>
#include <openspace/misc/exception.h>
#include <openspace/misc/profiling.h>
#include <openspace/opengl/openglstatecache.h>
#include <openspace/opengl/programobject.h>
#include <openspace/opengl/textureunit.h>
#include <openspace/rendering/renderengine.h>
#include <openspace/util/updatestructures.h>
#include <glm/gtx/quaternion.hpp>
#include <algorithm>
#include <cmath>
#include <cstdint>
#include <utility>
#include <variant>

namespace {
    using namespace openspace;

    constexpr std::string_view _loggerCat = "RenderablePointCloud";

    enum RenderOption {
        ViewDirection = 0,
        PositionNormal,
        FixedRotation
    };

    enum OutlineStyle {
        Round = 0,
        Square,
        Bottom
    };

    constexpr BoolPropertyInfo TextureEnabledInfo = {
        .identifier = "Enabled",
        .name = "Enabled",
        .description = "If true, use a provided sprite texture to render the point. If "
            "false, draw the points using the default point shape.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = true
        }
    };

    constexpr BoolPropertyInfo AllowTextureCompressionInfo = {
        .identifier = "AllowCompression",
        .name = "Allow compression",
        .description = "If true, the textures will be compressed to preserve graphics "
            "card memory. This is enabled per default, but may lead to visible artefacts "
            "for certain images, especially up close. Set this to false to disable any "
            "hardware compression of the textures, and represent each color channel with "
            "8 bits.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = true
        }
    };

    constexpr BoolPropertyInfo UseAlphaInfo = {
        .identifier = "UseAlphaChannel",
        .name = "Use alpha channel",
        .description = "If true, include transparency information in the loaded "
            "textures, if there is any. If false, all loaded textures will be converted "
            "to RGB format. This setting can be used if you have textures with "
            "transparency, but do not need the transparency information. This may be the "
            "case when using additive blending, for example. Converting the files to RGB "
            "on load may then reduce the memory footprint and/or lead to some "
            "optimization in terms of rendering speed.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = true
        }
    };

    constexpr StringPropertyInfo SpriteTextureInfo = {
        .identifier = "File",
        .name = "Point sprite texture file",
        .description = "The path to the texture of the point sprite. Note that if "
            "multiple textures option is set in the asset, by providing a texture "
            "folder, this value will be ignored.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr StringPropertyInfo DataFilePropertyInfo = {
        .identifier = "File",
        .name = "Data file",
        .description = "The path to the data file with the point positions (and "
            "optionally color and size data). Changing this property at runtime reloads "
            "the dataset from the new file.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr StringPropertyInfo TextureModeInfo = {
        .identifier = "TextureMode",
        .name = "Texture mode",
        .description = "This tells which texture mode is being used for this renderable. "
            "There are three different texture modes: 1) One single sprite texture used "
            "for all points, 2) Multiple textures, that are mapped to the points based "
            "on a column in the dataset, and 3) Other, which is used for specific "
            "subtypes where the texture is internally controlled by the renderable and "
            "can't be set from a file (such as the RenderablePolygonCloud).",
        .visibility = Visibility::AdvancedUser,
        .isReadOnly = IsReadOnly::Yes,
    };

    constexpr Vec3PropertyInfo PointColorInfo = {
        .identifier = "FixedColor",
        .name = "Fixed color",
        .description = "The color of the points, when no color map is used.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = glm::vec3(1.f),
            .minMax = { glm::vec3(0.f), glm::vec3(1.f) }
        }
    };

    constexpr BoolPropertyInfo HasPointColorDataInfo = {
        .identifier = "HasPointColorData",
        .name = "Has point color data",
        .description = "Set to true if per-point RGB colors were read from the dataset. "
            "If this is true, the fixed color is not used.",
        .visibility = Visibility::AdvancedUser,
        .isReadOnly = IsReadOnly::Yes,
        .defaults = {
            .value = false
        }
    };

    constexpr BoolPropertyInfo DrawElementsInfo = {
        .identifier = "DrawElements",
        .name = "Draw elements",
        .description = "Enables/Disables the drawing of the points.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = true
        }
    };

    constexpr PropertyOwner::PropertyOwnerInfo LabelsInfo = {
        .identifier = "Labels",
        .name = "Labels",
        .description = "The labels for the points. If no label file is provided, the "
            "labels will be created to match the points in the data file. For a CSV "
            "file, you should then specify which column is the 'Name' column in the "
            "data mapping. For SPECK files the labels are created from the comment at "
            "the end of each line."
    };

    constexpr Vec2PropertyInfo FadeInDistancesInfo = {
        .identifier = "FadeInDistances",
        .name = "Fade-in start and end distances",
        .description = "Determines the initial and final distances from the origin of "
            "the dataset at which the points will start and end fading-in. The distances "
            "are specified in the same unit as the points, that is, the one provodied as "
            "the Unit, or meters. With normal fading the points are fully visible once "
            "the camera is outside this range and fully invisible when inside the range. "
            "With inverted fading the case is the opposite: the points are visible "
            "inside when closer than the min value of the range and invisible when "
            "further away.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = glm::vec2(0.f),
            .minMax = { glm::vec2(0.f), glm::vec2(100.f) }
        }
    };

    constexpr BoolPropertyInfo EnableDistanceFadeInfo = {
        .identifier = "Enabled",
        .name = "Enable distance-based fading",
        .description = "Enables/disables the Fade-in effect based on camera distance. "
            "Automatically set to true if FadeInDistances are specified in the asset.",
        .visibility = Visibility::User,
        .defaults = {
            .value = false
        }
    };

    constexpr BoolPropertyInfo InvertFadeInfo = {
        .identifier = "Invert",
        .name = "Invert",
        .description = "If true, inverts the fading so that the points are invisible "
            "when the camera is further away than the max fade distance and fully "
            "visible when it is closer than the minimum distance.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = false
        }
    };

    constexpr BoolPropertyInfo UseAdditiveBlendingInfo = {
        .identifier = "UseAdditiveBlending",
        .name = "Use additive blending",
        .description = "If true (default), the color of points rendered on top of each "
            "other is blended additively, resulting in a brighter color where points "
            "overlap. If false, no such blending will take place and the color of the "
            "point will not be modified by blending. Note that this may lead to weird "
            "behaviors when the points are rendered with transparency.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = true
        }
    };

    constexpr BoolPropertyInfo UseOrientationDataInfo = {
        .identifier = "UseOrientationData",
        .name = "Use orientation data",
        .description = "If true, the orientation data in the dataset is included when "
            "rendering the points, if there is any. To see the rotation, you also need "
            "to set the \"Orientation Render Option\" to \"Fixed Rotation\".",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = false
        }
    };

    constexpr OptionPropertyInfo OrientationRenderOptionInfo = {
        .identifier = "OrientationRenderOption",
        .name = "Orientation render option",
        .description = "Controls how the planes for the points will be oriented. "
            "\"Camera View Direction\" rotates the points so that the plane is "
            "orthogonal to the viewing direction of the camera (useful for planar "
            "displays), and \"Camera Position Normal\" rotates the points towards the "
            "position of the camera (useful for spherical displays, like dome theaters). "
            "In both these cases the points will be billboarded towards the camera. In "
            "contrast, \"Fixed Rotation\" does not rotate the points at all based on the "
            "camera and should be used when the dataset contains orientation information "
            "for the points.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr UIntPropertyInfo NumShownDataPointsInfo = {
        .identifier = "NumberOfDataPoints",
        .name = "Number of shown data points",
        .description = "Information about how many points are being rendered.",
        .visibility = Visibility::User,
        .isReadOnly = IsReadOnly::Yes,
        .defaults = {
            .value = 0
        }
    };

    constexpr BoolPropertyInfo HasOrientationDataInfo = {
        .identifier = "HasOrientationData",
        .name = "Has orientation data",
        .description = "Set to true if orientation data was read from the dataset.",
        .visibility = Visibility::AdvancedUser,
        .isReadOnly = IsReadOnly::Yes,
        .defaults = {
            .value = false
        }
    };

    constexpr FloatPropertyInfo ScaleExponentInfo = {
        .identifier = "ScaleExponent",
        .name = "Scale exponent",
        .description = "An exponential scale value used to set the absolute size of the "
            "point. In general, the larger distance the dataset covers, the larger this "
            "value should be. If not included, it is computed based on the maximum "
            "positional component of the data points. This is useful for showing the "
            "dataset at all, but you will likely want to change it to something that "
            "looks good. Note that a scale exponent of 0 leads to the points having a "
            "diameter of 1 meter, i.e. no exponential scaling.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 1.f,
            .minMax = { 0.f, 25.f }
        }
    };

    constexpr FloatPropertyInfo ScaleFactorInfo = {
        .identifier = "ScaleFactor",
        .name = "Scale factor",
        .description = "A multiplicative factor used to adjust the size of the points, "
            "after the exponential scaling and any max size control effects. Simply just "
            "increases or decreases the visual size of the points.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 1.f,
            .minMax = { 0.f, 100.f }
        }
    };

    constexpr BoolPropertyInfo UseMaxSizeControlInfo = {
        .identifier = "EnableMaxSizeControl",
        .name = "Enable max size control",
        .description = "If true, the Max Size property will be used as an upper limit "
            "for the size of the point. This reduces the size of the points when "
            "approaching them, so that they stick to a maximum visual size depending on "
            "the Max Size value.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = false
        }
    };

    constexpr FloatPropertyInfo MaxSizeInfo = {
        .identifier = "MaxSize",
        .name = "Max size",
        .description = "Controls the maximum allowed size for the points, when the max "
            "size control feature is enabled. This limits the visual size of the points "
            "based on the distance to the camera. The larger the value, the larger the "
            "points may be. In the background, the computations are made by limiting the "
            "size to a certain angle based on the field of view of the camera. So a "
            "value of 1 limits the point size to take up a maximum of one degree of the "
            "view space.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 1.f,
            .minMax = { 0.f, 45.f }
        }
    };

    constexpr BoolPropertyInfo EnableOutlineInfo = {
        .identifier = "EnableOutline",
        .name = "Enable point outline",
        .description = "Determines whether each point should have an outline or not.",
        .visibility = Visibility::User,
        .defaults = {
            .value = false
        }
    };

    constexpr Vec3PropertyInfo OutlineColorInfo = {
        .identifier = "OutlineColor",
        .name = "Outline color",
        .description = "The color of the outline. Darker colors will be less visible if "
            "\"Additive Blending\" is enabled.",
        .visibility = Visibility::User,
        .defaults = {
            .value = glm::vec3(0.23f),
            .minMax = { glm::vec3(0.f), glm::vec3(1.f) }
        }
    };

    constexpr FloatPropertyInfo OutlineWidthInfo = {
        .identifier = "OutlineWidth",
        .name = "Outline width",
        .description = "The thickness of the outline, given as a value relative to the "
            "size of the point. A value of 0 will not show any outline, while a value of "
            "1 will cover the whole point.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 0.2f,
            .minMax = { 0.f, 1.f }
        }
    };

    constexpr OptionPropertyInfo OutlineStyleInfo = {
        .identifier = "OutlineStyle",
        .name = "Outline style",
        .description = "Decides the style of the outline (round, square, or a line at "
            "the bottom). The style also affects the shape of the points.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr BoolPropertyInfo ApplyColorMapToOutlineInfo = {
        .identifier = "ApplyColorMapToOutline",
        .name = "Apply color map to outline",
        .description = "If true and the outline is enabled, the color map will be "
            "applied to the outline rather than the point body. Only works if color "
            "mapping is enabled.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = false
        }
    };

    // Can be used to render point-based datasets in 3D space, optionally including color
    // mapping, a sprite texture and labels. There are several properties that affect the
    // visuals of the points, such as settings for scaling, fading, sprite texture, color
    // mapping and whether the colors of overlapping points should be blended additively
    // or not.
    //
    // The points are rendered as planes whose size depends on a few different things:
    //
    // - At the core, scaling is done based on an exponential value, the `ScaleExponent`.
    //   A relatively small change to this value will lead to a large change in size. When
    //   no exponent is set, one will be created based on the coordinates in the dataset.
    //   The points will be visible, but may be appeared as too large or small. One option
    //   is to not specify the exponent when loading the dataset for the first time, to
    //   make sure the points are visual, and then adapt the value interactively when
    //   OpenSpace is running until you find a value that you find suitable.
    //
    // - There is also an option to limit the size of the points based on a given max size
    //   value.
    //
    // - And an option to scale the points based on a data value (see `SizeMapping` in
    //   `SizeSettings`)
    //
    // - To easily change the visual size of the points, the multiplicative `ScaleFactor`
    //   may be used. A value of 2 makes the points twice as large, visually, compared to
    //   1.
    struct [[codegen::Dictionary(RenderablePointCloud)]] Parameters {
        // The path to the data file that contains information about the point to be
        // rendered. Can be either a CSV or SPECK file.
        std::optional<std::filesystem::path> file;

        // If true (default), the loaded dataset and color map will be cached so that they
        // can be loaded faster at a later time. This does however mean that any updates
        // to the values in the dataset will not lead to changes in the rendering without
        // first removing the cached file. Set it to false to disable caching. This can be
        // useful for example when working on importing a new dataset or when making
        // changes to the color map.
        std::optional<bool> useCaching;

        // A dictionary specifying details on how to load the dataset. Updating the data
        // mapping will lead to a new cached version of the dataset.
        std::optional<Dictionary> dataMapping
            [[codegen::reference("core_dataloader_datamapping")]];

        struct Texture {
            std::optional<bool> enabled [[codegen::Info(TextureEnabledInfo)]];

            std::optional<std::filesystem::path> file
                [[codegen::Info(SpriteTextureInfo)]];

            // The folder where the textures are located when using multiple different
            // textures to render the points. Setting this value means that multiple
            // textures shall be used and any single sprite texture file is ignored.
            //
            // Note that the textures can be any format, but rendering efficiency will be
            // best if using textures with the exact same resolution.
            std::optional<std::filesystem::path> folder [[codegen::directory()]];

            std::optional<bool> allowCompression
                [[codegen::Info(AllowTextureCompressionInfo)]];

            std::optional<bool> useAlphaChannel [[codegen::Info(UseAlphaInfo)]];
        };
        // Settings related to the texturing of the points.
        std::optional<Texture> texture;

        std::optional<bool> drawElements [[codegen::Info(DrawElementsInfo)]];

        enum class [[codegen::map(RenderOption)]] RenderOption {
            ViewDirection [[codegen::key("Camera View Direction")]],
            PositionNormal [[codegen::key("Camera Position Normal")]],
            FixedRotation [[codegen::key("Fixed Rotation")]]
        };

        // Controls whether the planes for the points will be billboarded, that is
        // oriented to face the camera. Setting this value to `true` is the same as
        // setting it to \"Camera View Direction\", setting it to `false` is the same as
        // setting it to \"Fixed Rotation\". If the value is not specified, the default
        // value of `true` is used instead.
        //
        // \"Camera View Direction\" rotates the points so that the plane is orthogonal to
        // the viewing direction of the camera (useful for planar displays), and \"Camera
        // Position Normal\" rotates the points towards the position of the camera (useful
        // for spherical displays, like dome theaters). In both these cases the points
        // will be billboarded towards the camera. In contrast, \"Fixed Rotation\" does
        // not rotate the points at all based on the camera and should be used when the
        // dataset contains orientation information for the points.
        std::optional<std::variant<bool, RenderOption>> billboard;

        std::optional<bool> useOrientationData [[codegen::Info(UseOrientationDataInfo)]];

        std::optional<bool> useAdditiveBlending
            [[codegen::Info(UseAdditiveBlendingInfo)]];

        // If true, skip the first data point in the loaded dataset.
        std::optional<bool> skipFirstDataPoint;

        enum class [[codegen::map(openspace::DistanceUnit)]] Unit {
            Meter [[codegen::key("m")]],
            Kilometer [[codegen::key("Km")]],
            Parsec [[codegen::key("pc")]],
            Kiloparsec [[codegen::key("Kpc")]],
            Megaparsec [[codegen::key("Mpc")]],
            Gigaparsec [[codegen::key("Gpc")]],
            Gigalightyear [[codegen::key("Gly")]]
        };
        // The unit used for all distances. Should match the unit of any
        // distances/positions in the data files.
        std::optional<Unit> unit;

        std::optional<Dictionary> labels
            [[codegen::Info(LabelsInfo), codegen::reference("core_labelscomponent")]];

        struct SizeSettings {
            // Settings related to scaling the points based on data.
            std::optional<Dictionary> sizeMapping
                [[codegen::reference("base_sizemappingcomponent")]];

            std::optional<float> scaleExponent
                [[codegen::Info(ScaleExponentInfo), codegen::greaterequal(0.f)]];

            std::optional<float> scaleFactor
                [[codegen::Info(ScaleFactorInfo), codegen::greaterequal(0.f)]];

            std::optional<bool> enableMaxSizeControl
                [[codegen::Info(UseMaxSizeControlInfo)]];

            std::optional<float> maxSize
                [[codegen::Info(MaxSizeInfo), codegen::greaterequal(0.f)]];
        };
        // Settings related to the scale of the points, whether they should limit to a
        // certain max size, etc.
        std::optional<SizeSettings> sizeSettings;

        struct ColorSettings {
            std::optional<glm::vec3> fixedColor
                [[codegen::Info(PointColorInfo), codegen::color()]];

            // Settings related to the choice of color map, parameters, etc.
            std::optional<Dictionary> colorMapping
                [[codegen::reference("core_colormappingcomponent")]];

            struct RGB {
                // The name of the data column with the red color values (0 to 1)
                std::optional<std::string> r;

                // The name of the data column with the green color values (0 to 1)
                std::optional<std::string> g;

                // The name of the data column with the blue color values (0 to 1)
                std::optional<std::string> b;
            };
            // Settings for using per-point RGB colors, where each of the three color
            // channels is read from a separate column in the dataset. When set, this
            // takes priority over both the color map and the fixed color.
            std::optional<RGB> rgbMapping;

            std::optional<bool> enableOutline [[codegen::Info(EnableOutlineInfo)]];

            std::optional<glm::vec3> outlineColor
                [[codegen::Info(OutlineColorInfo), codegen::color()]];

            std::optional<float> outlineWidth
                [[codegen::Info(OutlineWidthInfo), codegen::greaterequal(0.f)]];

            enum class [[codegen::map(OutlineStyle)]] OutlineStyle {
                Round,
                Square,
                Bottom
            };
            std::optional<OutlineStyle> outlineStyle [[codegen::Info(OutlineStyleInfo)]];

            std::optional<bool> applyColorMapToOutline
                [[codegen::Info(ApplyColorMapToOutlineInfo)]];
        };
        // Settings related to the coloring of the points, such as a fixed color, color
        // map, etc.
        std::optional<ColorSettings> coloring;

        struct Fading {
            std::optional<bool> enabled [[codegen::Info(EnableDistanceFadeInfo)]];

            std::optional<glm::dvec2> fadeInDistances
                [[codegen::Info(FadeInDistancesInfo)]];

            std::optional<bool> invert [[codegen::Info(InvertFadeInfo)]];
        };
        // Settings related to fading based on camera distance. Can be used to either fade
        // away or fade in the points when reaching a certain distance from the origin of
        // the dataset.
        std::optional<Fading> fading;

        // Transformation matrix to be applied to the position of each object.
        std::optional<glm::dmat4x4> transformationMatrix;
    };
} // namespace
#include "renderablepointcloud_codegen.cpp"

namespace openspace {

Documentation RenderablePointCloud::Documentation() {
    return codegen::doc<Parameters>(
        "base_renderable_pointcloud",
        Renderable::Documentation()
    );
}

RenderablePointCloud::SizeSettings::SizeSettings(const Dictionary& dictionary)
    : PropertyOwner({ "Sizing", "Sizing", ""})
    , scaleExponent(ScaleExponentInfo)
    , scaleFactor(ScaleFactorInfo)
    , useMaxSizeControl(UseMaxSizeControlInfo)
    , maxAngularSize(MaxSizeInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    if (p.sizeSettings.has_value()) {
        const Parameters::SizeSettings settings = *p.sizeSettings;

        scaleFactor = settings.scaleFactor.value_or(scaleFactor);
        scaleExponent = settings.scaleExponent.value_or(scaleExponent);
        useMaxSizeControl = settings.enableMaxSizeControl.value_or(useMaxSizeControl);
        maxAngularSize = settings.maxSize.value_or(maxAngularSize);

        if (settings.sizeMapping.has_value()) {
            sizeMapping = std::make_unique<SizeMappingComponent>(
                *settings.sizeMapping
            );
            addPropertySubOwner(sizeMapping.get());
        }
    }

    addProperty(scaleFactor);
    addProperty(scaleExponent);
    addProperty(useMaxSizeControl);
    addProperty(maxAngularSize);
}

RenderablePointCloud::ColorSettings::ColorSettings(const Dictionary& dictionary)
    : PropertyOwner({ "Coloring", "Coloring", "" })
    , pointColor(PointColorInfo)
    , hasPointColorData(HasPointColorDataInfo)
    , enableOutline(EnableOutlineInfo)
    , outlineColor(OutlineColorInfo)
    , outlineWidth(OutlineWidthInfo)
    , outlineStyle(OutlineStyleInfo)
    , applyCmapToOutline(ApplyColorMapToOutlineInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    pointColor.setViewOption(Property::ViewOptions::Color);
    addProperty(pointColor);

    addProperty(hasPointColorData);

    addProperty(enableOutline);

    outlineColor.setViewOption(Property::ViewOptions::Color);
    addProperty(outlineColor);

    addProperty(outlineWidth);

    outlineStyle.addOption(OutlineStyle::Round, "Round");
    outlineStyle.addOption(OutlineStyle::Square, "Square");
    outlineStyle.addOption(OutlineStyle::Bottom, "Bottom");
    outlineStyle = OutlineStyle::Round;
    addProperty(outlineStyle);

    addProperty(applyCmapToOutline);

    const bool hasColoring = p.coloring.has_value();
    if (hasColoring) {
        const Parameters::ColorSettings settings = *p.coloring;
        pointColor = settings.fixedColor.value_or(pointColor);

        if (settings.colorMapping.has_value()) {
            colorMapping = std::make_unique<ColorMappingComponent>(
                *settings.colorMapping
           );
           addPropertySubOwner(colorMapping.get());
        }

        enableOutline = p.coloring->enableOutline.value_or(enableOutline);
        outlineColor = p.coloring->outlineColor.value_or(outlineColor);
        outlineWidth = p.coloring->outlineWidth.value_or(outlineWidth);

        if (p.coloring->outlineStyle.has_value()) {
            outlineStyle = codegen::map<OutlineStyle>(*p.coloring->outlineStyle);
        }

        applyCmapToOutline = p.coloring->applyColorMapToOutline.value_or(
            applyCmapToOutline
        );
    }
}

RenderablePointCloud::TextureOwner::TextureOwner()
    : PropertyOwner({ "Texture", "Texture", "" })
    , enabled(TextureEnabledInfo)
    , allowCompression(AllowTextureCompressionInfo)
    , useAlphaChannel(UseAlphaInfo)
    , spriteTexturePath(SpriteTextureInfo)
    , inputMode(TextureModeInfo)
{
    addProperty(enabled);
    addProperty(allowCompression);
    addProperty(useAlphaChannel);
    addProperty(spriteTexturePath);
    addProperty(inputMode);
}

RenderablePointCloud::Fading::Fading(const Dictionary& dictionary)
    : PropertyOwner({ "Fading", "Fading", "" })
    , fadeInDistances(FadeInDistancesInfo)
    , enabled(EnableDistanceFadeInfo)
    , invert(InvertFadeInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    if (p.fading.has_value()) {
        const Parameters::Fading f = *p.fading;

        if (f.fadeInDistances.has_value()) {
            fadeInDistances = *f.fadeInDistances;
            // Set the allowed max value based of that which was entered. Just to give
            // useful values for the slider
            fadeInDistances.setMaxValue(10.f * glm::vec2(fadeInDistances.value().y));
        }

        enabled = f.enabled.value_or(f.fadeInDistances.has_value());
        invert = f.invert.value_or(invert);
    }

    addProperty(enabled);
    fadeInDistances.setViewOption(Property::ViewOptions::MinMaxRange);
    addProperty(fadeInDistances);
    addProperty(invert);
}

RenderablePointCloud::RenderablePointCloud(const Dictionary& dictionary)
    : Renderable(dictionary)
    , _sizeSettings(dictionary)
    , _colorSettings(dictionary)
    , _fading(dictionary)
    , _useAdditiveBlending(UseAdditiveBlendingInfo)
    , _useRotation(UseOrientationDataInfo)
    , _drawElements(DrawElementsInfo)
    , _renderOption(OrientationRenderOptionInfo)
    , _nDataPoints(NumShownDataPointsInfo)
    , _hasOrientationData(HasOrientationDataInfo)
    , _fileProperty(DataFilePropertyInfo)
{
    ZoneScoped;

    const Parameters p = codegen::bake<Parameters>(dictionary);

    addProperty(Fadeable::_opacity);

    if (p.file.has_value()) {
        _hasDataFile = true;
        _dataFile = absPath(*p.file);
        _fileProperty = _dataFile.string();
    }
    _fileProperty.onChange([this]() { onFilePropertyChanged(); });
    addProperty(_fileProperty);

    if (p.dataMapping.has_value()) {
        _dataMapping = dataloader::DataMapping::createFromDictionary(*p.dataMapping);
    }

    _drawElements = p.drawElements.value_or(_drawElements);
    addProperty(_drawElements);

    _renderOption.addOption(RenderOption::ViewDirection, "Camera View Direction");
    _renderOption.addOption(RenderOption::PositionNormal, "Camera Position Normal");
    _renderOption.addOption(RenderOption::FixedRotation, "Fixed Rotation");

    if (p.billboard.has_value()) {
        assert_msg(
            std::holds_alternative<bool>(*p.billboard) ||
            std::holds_alternative<Parameters::RenderOption>(*p.billboard),
            "Wrong type"
        );

        if (std::holds_alternative<bool>(*p.billboard)) {
            _renderOption = std::get<bool>(*p.billboard) ?
                RenderOption::ViewDirection :
                RenderOption::FixedRotation;
        }
        else {
            _renderOption = codegen::map<RenderOption>(
                std::get<Parameters::RenderOption>(*p.billboard)
            );
        }
    }
    else {
        _renderOption = RenderOption::ViewDirection;
    }
    addProperty(_renderOption);

    _useRotation = p.useOrientationData.value_or(_useRotation);
    _useRotation.onChange([this]() { _dataIsDirty = true; });
    addProperty(_useRotation);

    _useAdditiveBlending = p.useAdditiveBlending.value_or(_useAdditiveBlending);
    addProperty(_useAdditiveBlending);

    if (p.unit.has_value()) {
        _unit = codegen::map<DistanceUnit>(*p.unit);
    }
    else {
        _unit = DistanceUnit::Meter;
    }

    addPropertySubOwner(_texture);

    if (p.texture.has_value()) {
        const Parameters::Texture t = *p.texture;

        // Read texture information. Multi-texture is prioritized over single-texture
        if (t.folder.has_value()) {
            _textureMode = TextureInputMode::Multi;
            _hasSpriteTexture = true;
            _texturesDirectory = absPath(*t.folder);

            if (t.file.has_value()) {
                LWARNING(std::format(
                    "Both a single texture File and multi-texture Folder was provided. "
                    "The folder '{}' has priority and the single texture with the "
                    "following path will be ignored: '{}'", *t.folder, *t.file
                ));
            }

            _texture.removeProperty(_texture.spriteTexturePath);
        }
        else if (t.file.has_value()) {
            _textureMode = TextureInputMode::Single;
            _hasSpriteTexture = true;
            _texture.spriteTexturePath = absPath(*t.file).string();
        }

        _texture.enabled = t.enabled.value_or(_texture.enabled);
        _texture.allowCompression =
            t.allowCompression.value_or(_texture.allowCompression);
        _texture.useAlphaChannel = t.useAlphaChannel.value_or(_texture.useAlphaChannel);
    }

    _texture.spriteTexturePath.onChange([this]() {
        _spriteTextureIsDirty = true;
        _hasSpriteTexture = !_texture.spriteTexturePath.value().empty();
    });
    _texture.allowCompression.onChange([this]() { _spriteTextureIsDirty = true; });

    _transformationMatrix = p.transformationMatrix.value_or(_transformationMatrix);

    if (_sizeSettings.sizeMapping != nullptr) {
        _sizeSettings.sizeMapping->parameterOption.onChange(
            [this]() { _dataIsDirty = true; }
        );
        _sizeSettings.sizeMapping->isRadius.onChange([this]() { _dataIsDirty = true; });
        _sizeSettings.sizeMapping->invertScale.onChange([this]() {
            _dataIsDirty = true;
        });
        _hasDatavarSize = true;
    }

    addPropertySubOwner(_sizeSettings);
    addPropertySubOwner(_colorSettings);

    if (p.fading.has_value()) {
        addPropertySubOwner(_fading);
    }

    if (p.coloring.has_value() && (*p.coloring).colorMapping.has_value()) {
        _hasColorMapFile = true;

        _colorSettings.colorMapping->dataColumn.onChange(
            [this]() { _dataIsDirty = true; }
        );

        _colorSettings.colorMapping->setRangeFromData.onChange([this]() {
            int parameterIndex = currentColorParameterIndex();
            _colorSettings.colorMapping->valueRange = _dataset.findValueRange(
                parameterIndex
            );
        });

        _colorSettings.colorMapping->colorMapFile.onChange([this]() {
            _dataIsDirty = true;
            _hasColorMapFile = std::filesystem::exists(
                _colorSettings.colorMapping->colorMapFile.value()
            );
        });
    }

    if (p.coloring.has_value() && p.coloring->rgbMapping.has_value()) {
        const Parameters::ColorSettings::RGB& rgb = *p.coloring->rgbMapping;
        if (!rgb.r.has_value() || !rgb.g.has_value() || !rgb.b.has_value()) {
            LWARNING(
                "Coloring.RGB requires all of the R, G, and B column names to be "
                "specified. Ignoring the per-point RGB color settings."
            );
        }
        else {
            _pointColorColumns = { *rgb.r, *rgb.g, *rgb.b };
            _pointColorConfigured = true;
        }
    }

    _useCaching = p.useCaching.value_or(_useCaching);

    _skipFirstDataPoint = p.skipFirstDataPoint.value_or(_skipFirstDataPoint);

    // If no scale exponent was specified, compute one that will at least show the points
    // based on the scale of the positions in the dataset
    if (!p.sizeSettings.has_value() || !p.sizeSettings->scaleExponent.has_value()) {
        _shouldComputeScaleExponent = true;
    }

    if (p.labels.has_value()) {
        if (!p.labels->hasKey("File") && _hasDataFile) {
            _createLabelsFromDataset = true;
        }
        _labels = std::make_unique<LabelsComponent>(*p.labels);
        _hasLabels = true;
        addPropertySubOwner(_labels.get());
        // Fading of the labels should depend on the fading of the Renderable
        _labels->setParentFadeable(this);
    }

    addProperty(_nDataPoints);
    addProperty(_hasOrientationData);
}

void RenderablePointCloud::initialize() {
    ZoneScoped;

    switch (_textureMode) {
        case TextureInputMode::Single:
            _texture.inputMode = "Single Sprite Texture";
            break;
        case TextureInputMode::Multi:
            _texture.inputMode = "Multiple Textures / Data-based";
            break;
        case TextureInputMode::Other:
            _texture.inputMode = "Other";
            break;
        default:
            break;
    }

    if (_hasDataFile) {
        // loadDataset() also (re)loads and initializes the labels if they are created
        // from the dataset
        loadDataset();
    }
    else if (_hasLabels) {
        _labels->initialize();
    }

    _datasetInitialized = true;
}

void RenderablePointCloud::loadDataset() {
    ZoneScoped;

    if (_useCaching) {
        _dataset = dataloader::data::loadFileWithCache(_dataFile, _dataMapping);
    }
    else {
        _dataset = dataloader::data::loadFile(_dataFile, _dataMapping);
    }

    if (_skipFirstDataPoint) {
        _dataset.entries.erase(_dataset.entries.begin());
    }

    _nDataPoints = static_cast<unsigned int>(_dataset.entries.size());
    _hasOrientationData = _dataset.orientationDataIndex >= 0;

    // If no scale exponent was specified, compute one that will at least show the
    // points based on the scale of the positions in the dataset
    if (_shouldComputeScaleExponent) {
        double dist = _dataset.maxPositionComponent * toMeter(_unit);
        if (dist > 0.0) {
            float exponent = static_cast<float>(std::log10(dist));
            // Reduce the actually used exponent a little bit, as just using the
            // logarithm as is leads to very large points
            _sizeSettings.scaleExponent = 0.9f * exponent;
        }
    }

    resolvePointColorIndices();
    resolveVelocityIndices();

    if (_hasColorMapFile) {
        _colorSettings.colorMapping->initialize(_dataset, _useCaching);
    }

    if (_hasLabels) {
        if (_createLabelsFromDataset) {
            _labels->loadLabelsFromDataset(_dataset, _unit);
        }

        _labels->initialize();
    }

    _dataIsDirty = true;
}

void RenderablePointCloud::resolvePointColorIndices() {
    std::ranges::fill(_pointColorIndices, -1);

    if (_pointColorConfigured && !_dataset.entries.empty()) {
        for (int i = 0; i < 3; i++) {
            _pointColorIndices[i] = _dataset.index(_pointColorColumns[i]);
            if (_pointColorIndices[i] < 0) {
                LWARNING(std::format(
                    "Could not find color column '{}' in the dataset '{}'. Per-point "
                    "RGB colors will not be used.",
                    _pointColorColumns[i],
                    _dataFile.filename().string()
                ));
            }
        }
    }

    // The fixed color is ignored when the colors are read from the dataset
    const bool hasColors = hasPointColorData();
    _colorSettings.hasPointColorData = hasColors;
    _colorSettings.pointColor.setReadOnly(hasColors);
}

void RenderablePointCloud::resolveVelocityIndices() {
    std::ranges::fill(_velocityIndices, -1);
    if (_dataset.isEmpty()) {
        return;
    }

    auto resolveColumn = [this](const std::optional<std::string>& columnName) {
        if (!columnName.has_value()) {
            return -1;
        }

        for (const dataloader::Dataset::Variable& v : _dataset.variables) {
            if (_dataMapping.matchesColumnName(v.name, *columnName)) {
                return v.index;
            }
        }
        return -1;
    };

    _velocityIndices[0] = resolveColumn(_dataMapping.vxColumnName);
    _velocityIndices[1] = resolveColumn(_dataMapping.vyColumnName);
    _velocityIndices[2] = resolveColumn(_dataMapping.vzColumnName);
}

void RenderablePointCloud::onFilePropertyChanged() {
    const std::string& value = _fileProperty.value();

    if (value.empty()) {
        LWARNING(std::format(
            "The File property of '{}' was set to an empty value. Keeping the "
            "currently loaded data.",
            identifier()
        ));
        return;
    }

    const std::filesystem::path newPath = absPath(value);
    if (!std::filesystem::is_regular_file(newPath)) {
        LWARNING(std::format(
            "The File property of '{}' was set to '{}' which is not a valid file. "
            "Keeping the currently loaded data.",
            identifier(), newPath.string()
        ));
        return;
    }

    _dataFile = newPath;
    _hasDataFile = true;

    if (!_datasetInitialized) {
        // The initial dataset load is done in initialize()
        return;
    }

    LINFO(std::format("Reloading point cloud data from '{}'", newPath.string()));
    loadDataset();
}

bool RenderablePointCloud::hasPointColorData() const {
    if (!_pointColorConfigured) {
        return false;
    }

    return std::ranges::none_of(_pointColorIndices, [](int index) { return index < 0; });
}

void RenderablePointCloud::initializeGL() {
    ZoneScoped;

    initializeShadersAndGlExtras();

    opengl::updateUniformLocations(*_program, _uniformCache);

    if (_hasSpriteTexture) {
        switch (_textureMode) {
            case TextureInputMode::Single:
                initializeSingleTexture();
                break;
            case TextureInputMode::Multi:
                initializeMultiTextures();
                break;
            case TextureInputMode::Other:
                initializeCustomTexture();
                break;
            default:
                break;
        }
    }
}

void RenderablePointCloud::deinitializeGL() {
    glDeleteVertexArrays(1, &_vao);
    glDeleteBuffers(1, &_vbo);
    glDeleteBuffers(1, &_velocityVbo);

    deinitializeShaders();

    clearTextureDataStructures();
}

void RenderablePointCloud::initializeShadersAndGlExtras() {
    _program = BaseModule::ProgramObjectManager.request(
        "RenderablePointCloud",
        []() {
            return global::renderEngine->buildRenderProgram(
                "RenderablePointCloud",
                absPath("${MODULE_BASE}/shaders/pointcloud/pointcloud_vs.glsl"),
                absPath("${MODULE_BASE}/shaders/pointcloud/pointcloud_fs.glsl"),
                absPath("${MODULE_BASE}/shaders/pointcloud/pointcloud_gs.glsl")
            );
        }
    );

    glCreateBuffers(1, &_vbo);
    glCreateBuffers(1, &_velocityVbo);

    glCreateVertexArrays(1, &_vao);
    glVertexArrayVertexBuffer(_vao, 1, _velocityVbo, 0, sizeof(VelocityVBOLayout));

    opengl::updateUniformLocations(*_program, _properMotionUniforms);
}

void RenderablePointCloud::deinitializeShaders() {
    BaseModule::ProgramObjectManager.release(
        "RenderablePointCloud",
        [](opengl::ProgramObject* p) {
            global::renderEngine->removeRenderProgram(p);
        }
    );
    _program = nullptr;
}

void RenderablePointCloud::initializeCustomTexture() {}

void RenderablePointCloud::initializeSingleTexture() {
    if (_texture.spriteTexturePath.value().empty()) {
        return;
    }

    std::filesystem::path p = absPath(_texture.spriteTexturePath);

    if (!std::filesystem::is_regular_file(p)) {
        throw RuntimeError(std::format("Could not find image file '{}'", p));
    }

    loadTexture(p, 0);
    generateArrayTextures();
}

void RenderablePointCloud::initializeMultiTextures() {
    for (const dataloader::Dataset::Texture& tex : _dataset.textures) {
        std::filesystem::path path = _texturesDirectory / tex.file;

        if (!std::filesystem::is_regular_file(path)) {
            throw RuntimeError(std::format("Could not find image file '{}'", path));
        }
        loadTexture(path, tex.index);
    }

    generateArrayTextures();
}

void RenderablePointCloud::clearTextureDataStructures() {
    _textures.clear();
    _textureNameToIndex.clear();
    _indexInDataToTextureIndex.clear();
    _textureMapByFormat.clear();
    for (const TextureArrayInfo& arrayInfo : _textureArrays) {
        glDeleteTextures(1, &arrayInfo.renderId);
    }
    _textureArrays.clear();
    _textureIndexToArrayMap.clear();
}

void RenderablePointCloud::loadTexture(const std::filesystem::path& path, int index) {
    if (path.empty()) {
        return;
    }

    std::string filename = path.filename().string();
    auto search = _textureNameToIndex.find(filename);
    if (search != _textureNameToIndex.end()) {
        // The texture has already been loaded. Find the index
        size_t indexInTextureArray = _textureNameToIndex[filename];
        _indexInDataToTextureIndex[index] = indexInTextureArray;
        return;
    }

    // Just load the image data so we have full control of the texture formatting
    io::texture::ImageInfo imageInfo = io::texture::loadImage(path);

    if (imageInfo.data.empty()) {
        throw RuntimeError(std::format("Failed to load image data from '{}'", path));
    }

    if (imageInfo.dimensions.x == 0 || imageInfo.dimensions.y == 0) {
        throw RuntimeError(std::format("Invalid image dimensions from '{}'", path));
    }

    opengl::Texture::FormatInit formatInit = opengl::Texture::FormatInit{
        .dimensions = glm::uvec3(imageInfo.dimensions, 1),
        .type = GL_TEXTURE_2D,
        .format = opengl::Texture::formatFromNumChannels(imageInfo.nChannels),
        .dataType = GL_UNSIGNED_BYTE,
    };

    if (_texture.allowCompression) {
        formatInit.internalFormat = [](int nDim) {
            switch (nDim) {
                case 1: return GL_COMPRESSED_RED_RGTC1;
                case 2: return GL_COMPRESSED_RG_RGTC2;
                case 3: return GL_COMPRESSED_RGB_S3TC_DXT1_EXT;
                case 4: return GL_COMPRESSED_RGBA_S3TC_DXT5_EXT;
                default:
                    throw RuntimeError(std::format(
                        "Unsupported channel count: {}", nDim
                    ));
            }
        }(imageInfo.nChannels);
    }

    std::unique_ptr<opengl::Texture> t = std::make_unique<opengl::Texture>(
        formatInit,
        opengl::Texture::SamplerInit{},
        reinterpret_cast<const std::byte*>(imageInfo.data.data())
    );

    // For debugging purposes, we keep the name of the file in the texture
    t->setName(filename);

    LINFO(std::format("Loaded texture {}", path));

    TextureFormat formatInfo = {
        .resolution = glm::uvec2(t->dimensions().x, t->dimensions().y),
        .format = t->format(),
        .internalFormat = t->internalFormat(),
    };

    size_t indexInTextureArray = _textures.size();
    _textures.push_back(std::move(t));
    _textureNameToIndex[filename] = indexInTextureArray;
    _textureMapByFormat[formatInfo].push_back(indexInTextureArray);
    _indexInDataToTextureIndex[index] = indexInTextureArray;
}

void RenderablePointCloud::initAndAllocateTextureArray(unsigned int textureId,
                                                       const TextureFormat& format,
                                                       size_t nLayers)
{
    float w = static_cast<float>(format.resolution.x);
    float h = static_cast<float>(format.resolution.y);
    glm::vec2 aspectScale = w > h ? glm::vec2(1.f, h / w) : glm::vec2(w / h, 1.f);

    _textureArrays.push_back({
        .renderId = textureId,
        .aspectRatioScale = aspectScale
    });

    // Create storage for the texture
    glTextureStorage3D(
        textureId,
        1, // number of layers; we don't use mipmaps for the textures so just 1
        format.internalFormat,
        format.resolution.x,
        format.resolution.y,
        static_cast<GLsizei>(nLayers)
    );

    if (format.format == opengl::Texture::Format::Red) {
        // Swizzle for grayscale images so that the red channel is used for all RGB
        std::array<GLenum, 4> swizzleMask = { GL_RED, GL_RED, GL_RED, GL_ONE};
        glTextureParameteriv(textureId, GL_TEXTURE_SWIZZLE_RGBA, swizzleMask.data());
    }

    glTextureParameteri(textureId, GL_TEXTURE_MIN_FILTER, GL_LINEAR);
    glTextureParameteri(textureId, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
    glTextureParameteri(textureId, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
    glTextureParameteri(textureId, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
}

void RenderablePointCloud::fillAndUploadTextureLayer(unsigned int textureId,
                                                     unsigned int arrayIndex,
                                                     unsigned int layer,
                                                     size_t textureIndex,
                                                     const TextureFormat& format,
                                                  const std::vector<std::byte>& pixelData)
{
    glTextureSubImage3D(
        textureId,
        0, // Mipmap number
        0, // xoffset
        0, // yoffset
        GLint(layer), // zoffset
        GLsizei(format.resolution.x), // width
        GLsizei(format.resolution.y), // height
        1, // depth
        GLenum(format.format),
        GL_UNSIGNED_BYTE, // type
        pixelData.data()
    );

    // Keep track of which layer in which texture array corresponds to the texture with
    // this index, so we can use it when generating vertex data
    _textureIndexToArrayMap[textureIndex] = {
        .arrayId = arrayIndex,
        .layer = layer
    };
}

void RenderablePointCloud::generateArrayTextures() {
    using Entry = std::pair<const TextureFormat, std::vector<size_t>>;
    unsigned int arrayIndex = 0;
    for (const Entry& e : _textureMapByFormat) {
        const TextureFormat format = e.first;
        std::vector<size_t> textureListIndices = e.second;
        size_t nLayers = textureListIndices.size();

        // Generate an array texture storage
        unsigned int id = 0;
        glCreateTextures(GL_TEXTURE_2D_ARRAY, 1, &id);

        initAndAllocateTextureArray(id, format, nLayers);

        // Fill that storage with the data from the individual textures
        unsigned int layer = 0;
        for (const size_t& i : textureListIndices) {
            opengl::Texture* texture = _textures[i].get();
            assert_msg(texture != nullptr, "Texture pointer was null");

            fillAndUploadTextureLayer(
                id,
                arrayIndex,
                layer,
                i,
                format,
                texture->pixelData()
            );
            layer++;
        }

        int nMaxTextureLayers = 0;
        glGetIntegerv(GL_MAX_ARRAY_TEXTURE_LAYERS, &nMaxTextureLayers);
        if (static_cast<int>(layer) > nMaxTextureLayers) {
            LERROR(std::format(
                "Too many layers bound in the same texture array. Found {} textures with "
                "resolution {}x{} pixels and the same color format. Max supported is {}.",
                layer, format.resolution.x, format.resolution.y, nMaxTextureLayers
            ));
            // @TODO: Should we split the array up? Do we think this will ever become
            // a problem?
        }

        glBindTexture(GL_TEXTURE_2D_ARRAY, 0);

        arrayIndex++;
    }
}

float RenderablePointCloud::computeDistanceFadeValue(const RenderData& data) const {
    if (!_fading.enabled) {
        return 1.f;
    }

    constexpr float FadeValue = 1.f;
    glm::dmat4 invModelMatrix = glm::inverse(calcModelTransform(data));

    glm::dvec3 cameraPosModelSpace = glm::dvec3(
        invModelMatrix * glm::dvec4(data.camera.position(), 1.0)
    );

    float distCamera = static_cast<float>(
        glm::length(cameraPosModelSpace) / toMeter(_unit)
    );

    const glm::vec2 fadeRange = _fading.fadeInDistances;
    const float fadeRangeWidth = (fadeRange.y - fadeRange.x);
    float funcValue = (distCamera - fadeRange.x) / fadeRangeWidth;
    funcValue = std::clamp(funcValue, 0.f, 1.f);

    if (_fading.invert) {
        funcValue = 1.f - funcValue;
    }

    return FadeValue * funcValue;
}

void RenderablePointCloud::setExtraUniforms(const RenderData& data) {
    _program->setUniform(_properMotionUniforms.useProperMotion,
                         _dataMapping.usingProperMotion
    );

    if (_dataMapping.usingProperMotion) {
        const double epoch = _dataMapping.properMotionEpoch;
        const double curr = static_cast<double>(data.time.j2000Seconds());
        const double diffTime = curr - epoch;
        _program->setUniform(_properMotionUniforms.diffTime,static_cast<float>(diffTime));
    }
}

void RenderablePointCloud::renderPoints(const RenderData& data,
                                        const glm::dmat4& modelMatrix,
                                        const glm::dvec3& orthoRight,
                                        const glm::dvec3& orthoUp, float fadeInVariable)
{
    if (!_hasDataFile || _dataset.entries.empty()) {
        return;
    }

    glEnablei(GL_BLEND, 0);

    if (_useAdditiveBlending) {
        glDepthMask(false);
        glBlendFunc(GL_SRC_ALPHA, GL_ONE);
    }
    else {
        // Normal blending, with transparency
        glDepthMask(true);
        glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
    }

    _program->activate();

    _program->setUniform(_uniformCache.cameraPosition, data.camera.position());
    _program->setUniform(
        _uniformCache.cameraLookUp,
        glm::vec3(data.camera.lookUpVectorWorldSpace())
    );
    _program->setUniform(_uniformCache.renderOption, _renderOption.value());
    _program->setUniform(_uniformCache.modelMatrix, modelMatrix);

    _program->setUniform(
        _uniformCache.cameraViewMatrix,
        data.camera.combinedViewMatrix()
    );

    _program->setUniform(
        _uniformCache.projectionMatrix,
        glm::dmat4(data.camera.projectionMatrix())
    );

    _program->setUniform(_uniformCache.up, glm::vec3(orthoUp));
    _program->setUniform(_uniformCache.right, glm::vec3(orthoRight));
    _program->setUniform(_uniformCache.fadeInValue, fadeInVariable);

    _program->setUniform(_uniformCache.renderOption, _renderOption.value());

    _program->setUniform(_uniformCache.opacity, opacity());

    _program->setUniform(_uniformCache.scaleExponent, _sizeSettings.scaleExponent);
    _program->setUniform(_uniformCache.scaleFactor, _sizeSettings.scaleFactor);
    _program->setUniform(
        _uniformCache.enableMaxSizeControl,
        _sizeSettings.useMaxSizeControl
    );
    _program->setUniform(_uniformCache.maxAngularSize, _sizeSettings.maxAngularSize);

    bool useSizeMapping = _hasDatavarSize && _sizeSettings.sizeMapping &&
        _sizeSettings.sizeMapping->enabled;
    _program->setUniform(_uniformCache.hasDvarScaling, useSizeMapping);

    if (useSizeMapping) {
        _program->setUniform(
            _uniformCache.dvarScaleFactor,
            _sizeSettings.sizeMapping->scaleFactor
        );
    }

    _program->setUniform(_uniformCache.color, _colorSettings.pointColor);
    _program->setUniform(_uniformCache.enableOutline, _colorSettings.enableOutline);
    _program->setUniform(_uniformCache.outlineColor, _colorSettings.outlineColor);
    _program->setUniform(_uniformCache.outlineWeight, _colorSettings.outlineWidth);
    _program->setUniform(_uniformCache.outlineStyle, _colorSettings.outlineStyle);
    _program->setUniform(_uniformCache.useCmapOutline, _colorSettings.applyCmapToOutline);

    bool useColorMap = hasColorData() && _colorSettings.colorMapping->enabled &&
        _colorSettings.colorMapping->texture();

    _program->setUniform(_uniformCache.useColorMap, useColorMap);

    opengl::TextureUnit colorMapTextureUnit;
    _program->setUniform(_uniformCache.colorMapTexture, colorMapTextureUnit);

    if (useColorMap) {
        colorMapTextureUnit.bind(*_colorSettings.colorMapping->texture());

        const glm::vec2 range = _colorSettings.colorMapping->valueRange;
        _program->setUniform(_uniformCache.cmapRangeMin, range.x);
        _program->setUniform(_uniformCache.cmapRangeMax, range.y);
        _program->setUniform(
            _uniformCache.hideOutsideRange,
            _colorSettings.colorMapping->hideOutsideRange
        );

        _program->setUniform(
            _uniformCache.nanColor,
            _colorSettings.colorMapping->nanColor
        );
        _program->setUniform(
            _uniformCache.useNanColor,
            _colorSettings.colorMapping->useNanColor
        );

        _program->setUniform(
            _uniformCache.aboveRangeColor,
            _colorSettings.colorMapping->aboveRangeColor
        );
        _program->setUniform(
            _uniformCache.useAboveRangeColor,
            _colorSettings.colorMapping->useAboveRangeColor
        );

        _program->setUniform(
            _uniformCache.belowRangeColor,
            _colorSettings.colorMapping->belowRangeColor
        );
        _program->setUniform(
            _uniformCache.useBelowRangeColor,
            _colorSettings.colorMapping->useBelowRangeColor
        );
    }

    _program->setUniform(_uniformCache.useOrientationData, useOrientationData());
    _program->setUniform(_uniformCache.usePointColor, hasPointColorData());

    bool useTexture = _hasSpriteTexture && _texture.enabled;
    _program->setUniform(_uniformCache.hasSpriteTexture, useTexture);

    opengl::TextureUnit spriteTextureUnit;
    _program->setUniform(_uniformCache.spriteTexture, spriteTextureUnit);

    _program->setUniform(_uniformCache.useTextureAlpha, _texture.useAlphaChannel);

    setExtraUniforms(data);

    glBindVertexArray(_vao);

    if (useTexture && !_textureArrays.empty()) {
        for (const TextureArrayInfo& arrayInfo : _textureArrays) {
            spriteTextureUnit.bind(arrayInfo.renderId);
            _program->setUniform(
                _uniformCache.aspectRatioScale,
                arrayInfo.aspectRatioScale
            );
            glDrawArrays(
                GL_POINTS,
                arrayInfo.startOffset,
                static_cast<GLsizei>(arrayInfo.nPoints)
            );
        }
    }
    else {
        _program->setUniform(_uniformCache.aspectRatioScale, glm::vec2(1.f));
        glDrawArrays(GL_POINTS, 0, static_cast<GLsizei>(_nDataPoints));
    }

    glBindVertexArray(0);
    _program->deactivate();

    global::renderEngine->openglStateCache().resetBlendState();
    global::renderEngine->openglStateCache().resetDepthState();
}

void RenderablePointCloud::render(const RenderData& data, RendererTasks&) {
    float fadeInVar = computeDistanceFadeValue(data);

    if (fadeInVar < 0.01f) {
        return;
    }

    glm::dmat4 modelMatrix = calcModelTransform(data);

    glm::dvec3 cameraViewDirectionWorld = -data.camera.viewDirectionWorldSpace();
    glm::dvec3 cameraUpDirectionWorld = data.camera.lookUpVectorWorldSpace();
    glm::dvec3 orthoRight = glm::normalize(
        glm::cross(cameraUpDirectionWorld, cameraViewDirectionWorld)
    );
    if (orthoRight == glm::dvec3(0.0)) {
        glm::dvec3 otherVector = glm::vec3(
            cameraUpDirectionWorld.y,
            cameraUpDirectionWorld.x,
            cameraUpDirectionWorld.z
        );
        orthoRight = glm::normalize(glm::cross(otherVector, cameraViewDirectionWorld));
    }
    glm::dvec3 orthoUp = glm::normalize(glm::cross(cameraViewDirectionWorld, orthoRight));

    if (_hasDataFile && _drawElements) {
        renderPoints(data, modelMatrix, orthoRight, orthoUp, fadeInVar);
    }

    if (_hasLabels) {
        glm::dmat4 modelViewProjectionMatrix =
            calcModelViewProjectionTransform(data, modelMatrix);

        _labels->render(data, modelViewProjectionMatrix, orthoRight, orthoUp, fadeInVar);
    }
}

void RenderablePointCloud::preUpdate() {}

void RenderablePointCloud::update(const UpdateData&) {
    ZoneScoped;

    preUpdate();

    if (_hasColorMapFile) {
        _colorSettings.colorMapping->update(_dataset, _useCaching);
    }

    if (_spriteTextureIsDirty) [[unlikely]] {
        updateSpriteTexture();
    }

    if (_dataIsDirty) [[unlikely]] {
        updateBufferData();
    }
}

glm::dvec3 RenderablePointCloud::transformedPosition(
                                                const dataloader::Dataset::Entry& e) const
{
    const double unitMeter = toMeter(_unit);
    glm::dvec4 position = glm::dvec4(glm::dvec3(e.position) * unitMeter, 1.0);
    return glm::dvec3(_transformationMatrix * position);
}

glm::quat RenderablePointCloud::orientationQuaternion(
                                                const dataloader::Dataset::Entry& e) const
{
    const int orientationDataIndex = _dataset.orientationDataIndex;

    const glm::vec3 u = glm::normalize(glm::vec3(
        _transformationMatrix *
        glm::dvec4(
            e.data[orientationDataIndex + 0],
            e.data[orientationDataIndex + 1],
            e.data[orientationDataIndex + 2],
            1.f
        )
    ));

    const glm::vec3 v = glm::normalize(glm::vec3(
        _transformationMatrix *
        glm::dvec4(
            e.data[orientationDataIndex + 3],
            e.data[orientationDataIndex + 4],
            e.data[orientationDataIndex + 5],
            1.f
        )
    ));

    // Get the quaternion that represents the rotation from XY plane to the plane that is
    // spanned by the UV vectors

    // First rotate to align the z-axis with plane normal
    const glm::vec3 planeNormal = glm::normalize(glm::cross(u, v));
    glm::quat q = glm::normalize(glm::rotation(glm::vec3(0.f, 0.f, 1.f), planeNormal));

    // Add rotation around plane normal (rotate new x-axis to u)
    const glm::vec3 rotatedRight = glm::normalize(
        glm::vec3(glm::mat4_cast(q) * glm::vec4(1.f, 0.f, 0.f, 1.f))
    );
    q = glm::normalize(glm::rotation(rotatedRight, u)) * q;

    return q;
}

int RenderablePointCloud::nAttributesPerPoint() const {
    int n = 3; // Position
    n += hasColorData() ? 1 : 0;
    n += hasPointColorData() ? 3 : 0;
    n += hasSizeData() ? 1 : 0;
    n += useOrientationData() ? 4 : 0;
    n += _hasSpriteTexture ? 1 : 0; // Texture id
    return n;
}

int RenderablePointCloud::bufferVertexAttribute(const std::string& name, GLint nValues,
                                                int offset, int bindingIndex) const
{
    const GLint attrib = _program->attributeLocation(name);
    if (attrib != GL_INVALID_INDEX) {
        const GLuint relOffset = static_cast<GLuint>(offset * sizeof(float));
        glEnableVertexArrayAttrib(_vao, attrib);
        glVertexArrayAttribFormat(_vao, attrib, nValues, GL_FLOAT, GL_FALSE, relOffset);
        glVertexArrayAttribBinding(_vao, attrib, bindingIndex);
    }

    return offset + nValues;
}

void RenderablePointCloud::updateBufferData() {
    if (!_hasDataFile || _dataset.entries.empty()) {
        return;
    }

    ZoneScopedN("Data dirty");
    TracyGpuZone("Data dirty");
    LDEBUG("Regenerating data");

    std::vector<float> slice = createDataSlice();

    int size = static_cast<int>(slice.size());
    glNamedBufferData(_vbo, size * sizeof(float), slice.data(), GL_STATIC_DRAW);

    const GLsizei stride = static_cast<GLsizei>(nAttributesPerPoint() * sizeof(float));
    glVertexArrayVertexBuffer(_vao, 0, _vbo, 0, stride);

    int offset = 0;
    offset = bufferVertexAttribute("in_position", 3, offset, 0);

    if (hasColorData()) {
        offset = bufferVertexAttribute("in_colorParameter", 1, offset, 0);
    }

    if (hasPointColorData()) {
        offset = bufferVertexAttribute("in_pointColor", 3, offset, 0);
    }

    if (hasSizeData()) {
        offset = bufferVertexAttribute("in_scalingParameter", 1, offset, 0);
    }

    if (useOrientationData()) {
        offset = bufferVertexAttribute("in_orientation", 4, offset, 0);
    }

    if (_hasSpriteTexture) {
        offset = bufferVertexAttribute("in_textureLayer", 1, offset, 0);
    }

    _dataIsDirty = false;
}

void RenderablePointCloud::updateSpriteTexture() {
    const bool shouldUpdate = _hasSpriteTexture && _spriteTextureIsDirty;
    if (!shouldUpdate) [[likely]] {
        return;
    }

    ZoneScopedN("Sprite texture");
    TracyGpuZone("Sprite texture");

    clearTextureDataStructures();

    // We also have to update the dataset, to update the texture array offsets
    _dataIsDirty = true;

    // Always set the is-dirty flag, even if the loading fails, as to not try to reload
    // the texture without the input file being changed
    _spriteTextureIsDirty = false;

    switch (_textureMode) {
        case TextureInputMode::Single:
            initializeSingleTexture();
            // Note that these are usually set when the data slice initialized. However,
            // we want to avoid reinitializing the data, and here we know that all points
            // will be rendered using the same texture array and hence the data can stay
            // fixed
            _textureArrays.front().nPoints = _nDataPoints;
            _textureArrays.front().startOffset = 0;
            _dataIsDirty = false;
            break;
        case TextureInputMode::Multi:
            initializeMultiTextures();
            break;
        case TextureInputMode::Other:
            initializeCustomTexture();
            break;
        default:
            break;
    }
}

int RenderablePointCloud::currentColorParameterIndex() const {
    const OptionProperty& property = _colorSettings.colorMapping->dataColumn;

    if (!_hasColorMapFile || property.options().empty()) {
        return -1;
    }

    return _dataset.index(property.option().description);
}

int RenderablePointCloud::currentSizeParameterIndex() const {
    const OptionProperty& property = _sizeSettings.sizeMapping->parameterOption;

    if (!_hasDatavarSize || property.options().empty()) {
        return -1;
    }

    return _dataset.index(property.option().description);
}

bool RenderablePointCloud::hasColorData() const {
    const int colorParamIndex = currentColorParameterIndex();
    return _hasColorMapFile && colorParamIndex >= 0;
}

bool RenderablePointCloud::hasSizeData() const {
    const int sizeParamIndex = currentSizeParameterIndex();
    return _hasDatavarSize && sizeParamIndex >= 0;
}

bool RenderablePointCloud::hasVelocityData() const
{
    return _velocityIndices[0] > -1 ||
           _velocityIndices[1] > -1 ||
           _velocityIndices[2] > -1;
}

bool RenderablePointCloud::hasMultiTextureData() const {
    // What datavar is the texture, if any
    const int textureIdIndex = _dataset.textureDataIndex;
    return _hasSpriteTexture && textureIdIndex >= 0;
}

bool RenderablePointCloud::useOrientationData() const {
    return _hasOrientationData && _useRotation;
}

void RenderablePointCloud::addPositionDataForPoint(unsigned int index,
                                                   std::vector<float>& result,
                                                   double& maxRadius) const
{
    const dataloader::Dataset::Entry& e = _dataset.entries[index];
    glm::dvec3 position = transformedPosition(e);
    const double r = glm::length(position);

    // Add values to result
    for (int j = 0; j < 3; j++) {
        result.push_back(static_cast<float>(position[j]));
    }

    maxRadius = std::max(maxRadius, r);
}

void RenderablePointCloud::addColorAndSizeDataForPoint(unsigned int index,
                                                       std::vector<float>& result) const
{
    const dataloader::Dataset::Entry& e = _dataset.entries[index];

    if (hasColorData()) {
        const int colorParamIndex = currentColorParameterIndex();
        result.push_back(e.data[colorParamIndex]);
    }

    if (hasPointColorData()) {
        result.push_back(e.data[_pointColorIndices[0]]);
        result.push_back(e.data[_pointColorIndices[1]]);
        result.push_back(e.data[_pointColorIndices[2]]);
    }

    if (hasSizeData()) {
        const int sizeParamIndex = currentSizeParameterIndex();
        // @TODO: Consider more detailed control over the scaling. Currently the value is
        // multiplied with the value as is. Should have similar mapping properties as the
        // color mapping

        // Convert to diameter if data is given as radius
        float multiplier = _sizeSettings.sizeMapping->isRadius ? 2.f : 1.f;
        if (_sizeSettings.sizeMapping->invertScale) {
            float value = multiplier * e.data[sizeParamIndex];
            if (value != 0.f) {
                value = 1.f / value;
            }
            result.push_back(value);
        }
        else {
            result.push_back(multiplier * e.data[sizeParamIndex]);
        }
    }
}

void RenderablePointCloud::addOrientationDataForPoint(unsigned int index,
                                                      std::vector<float>& result) const
{
    const dataloader::Dataset::Entry& e = _dataset.entries[index];
    glm::quat q = orientationQuaternion(e);

    result.push_back(q.x);
    result.push_back(q.y);
    result.push_back(q.z);
    result.push_back(q.w);
}

void RenderablePointCloud::addVelocityDataForPoint(unsigned int index,
                                                   std::vector<float>& velocities) const
{
    const dataloader::Dataset::Entry& e = _dataset.entries[index];

    // Return a value of zero if index is out of bounds, NaN, or -1. Else, read the value.
    auto readOrZero = [&e](int idx) {
        if (idx < 0 || static_cast<size_t>(idx) >= e.data.size()) {
            return 0.f;
        }

        const float value = e.data[idx];
        return std::isfinite(value) ? value : 0.f;
    };

    if (hasVelocityData()) {
        const glm::dvec3 catalogVelocity(
            readOrZero(_velocityIndices[0]),
            readOrZero(_velocityIndices[1]),
            readOrZero(_velocityIndices[2])
        );

        // Apply the position transform to the catalog velocity in order to get vel value.
        const glm::vec3 velocity(glm::dmat3(_transformationMatrix) * catalogVelocity);
        velocities.insert(velocities.end(), { velocity.x, velocity.y, velocity.z });
    }
}

std::vector<float> RenderablePointCloud::createDataSlice() {
    ZoneScoped;

    if (_dataset.entries.empty()) {
        return std::vector<float>();
    }

    double maxRadius = 0.0;

    // One sub-array per texture array, since each of these will correspond to a separate
    // draw call. We need at least one sub result array
    std::vector<std::vector<float>> subResults = std::vector<std::vector<float>>(
        !_textureArrays.empty() ? _textureArrays.size() : 1
    );

    // Keep track of point indices by each subsequent texture group. This will help keep
    // track of the draw call order. 
    std::vector<std::vector<unsigned int>>
        pointIndicesOrderedByTextureGroup(subResults.size());

    // Reserve enough space for all points in each for now
    for (std::vector<float>& subres : subResults) {
        subres.reserve(nAttributesPerPoint() * _dataset.entries.size());
    }

    for (unsigned int i = 0; i < _nDataPoints; i++) {
        const dataloader::Dataset::Entry& e = _dataset.entries[i];

        unsigned int subresultIndex = 0;
        // Default texture layer for single texture is zero
        float textureLayer = 0.f;

        bool useMultiTexture = (_textureMode == TextureInputMode::Multi) &&
            hasMultiTextureData();

        if (useMultiTexture) {
            int texId = static_cast<int>(e.data[_dataset.textureDataIndex]);
            size_t texIndex = _indexInDataToTextureIndex[texId];
            textureLayer = static_cast<float>(
                _textureIndexToArrayMap[texIndex].layer
            );
            subresultIndex = _textureIndexToArrayMap[texIndex].arrayId;
        }

        std::vector<float>& subArrayToUse = subResults[subresultIndex];
        pointIndicesOrderedByTextureGroup[subresultIndex].push_back(i);

        // Add position, color and size data (subclasses may compute these differently)
        addPositionDataForPoint(i, subArrayToUse, maxRadius);
        addColorAndSizeDataForPoint(i, subArrayToUse);

        if (useOrientationData()) {
            addOrientationDataForPoint(i, subArrayToUse);
        }

        // Texture layer
        if (_hasSpriteTexture) {
            subArrayToUse.push_back(static_cast<float>(textureLayer));
        }
    }

    for (std::vector<float>& subres : subResults) {
        subres.shrink_to_fit();
    }

    // Prepare to combine subresults, which should be in same order as texture arrays
    // Also prepare an array to keep track of draw call order, which should be used for
    // configuring additional point data for VBOs outside of the main vbo. 
    std::vector<float> result;
    result.reserve(nAttributesPerPoint() * _dataset.entries.size());
    std::vector<unsigned int> drawOrder;
    drawOrder.reserve(_nDataPoints.value());

    size_t vertexCount = 0;
    for (size_t i = 0; i < subResults.size(); i++) {
        result.insert(result.end(), subResults[i].begin(), subResults[i].end());

        const std::vector<unsigned int>& indices = pointIndicesOrderedByTextureGroup[i];
        drawOrder.insert(drawOrder.end(), indices.begin(), indices.end());

        const int nVertices = static_cast<int>(indices.size());
        if (!_textureArrays.empty()) {
            _textureArrays[i].nPoints = nVertices;
            _textureArrays[i].startOffset = static_cast<GLint>(vertexCount);
        }
        vertexCount += nVertices;
    }
    result.shrink_to_fit();

    setBoundingSphere(maxRadius);
    configureAdditionalVBOs(drawOrder);

    return result;
}

void RenderablePointCloud::configureAdditionalVBOs(
                                               const std::vector<unsigned int>& drawOrder)
{
    const GLint velocityLocation = glGetAttribLocation(*_program, "in_velocity");
    const bool useVelocity = velocityLocation >= 0 && hasVelocityData();

    // Guard clause checks against stale attributes
    if (velocityLocation >= 0 && !useVelocity) {
        glDisableVertexArrayAttrib(_vao, velocityLocation);
    }

    if (!useVelocity) {
        return;
    }

    std::vector<float> velocityResult;
    if (useVelocity) {
        velocityResult.reserve(3 * drawOrder.size());
    }

    for (unsigned int entryIndex : drawOrder) {
        addVelocityDataForPoint(entryIndex, velocityResult);
    }

    // Configure Velocity VBO
    if (useVelocity && !velocityResult.empty()) {
        glNamedBufferData(
            _velocityVbo,
            velocityResult.size() * sizeof(float),
            velocityResult.data(),
            GL_STATIC_DRAW
        );
        bufferVertexAttribute("in_velocity", 3, 0, 1);
    }
}

bool operator==(const TextureFormat& l, const TextureFormat& r) {
    return (l.resolution == r.resolution) && (l.format == r.format) &&
        (l.internalFormat == r.internalFormat);
}

size_t TextureFormatHash::operator()(const TextureFormat& k) const {
    size_t seed = 0;

    // Standard hash-combine pattern (similar to boost::hash_combine)
    auto hash_combine = [](size_t& s, size_t value) {
        s ^= value + 0x9e3779b9 + (s << 6) + (s >> 2);
    };

    hash_combine(seed, std::hash<uint32_t>{}(k.resolution.x));
    hash_combine(seed, std::hash<uint32_t>{}(k.resolution.y));
    hash_combine(seed, std::hash<int>{}(static_cast<int>(k.format)));
    hash_combine(seed, std::hash<int>{}(static_cast<int>(k.internalFormat)));

    return seed;
}

} // namespace openspace
