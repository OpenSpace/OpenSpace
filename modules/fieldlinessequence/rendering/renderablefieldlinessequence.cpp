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

#include <modules/fieldlinessequence/rendering/renderablefieldlinessequence.h>

#include <modules/fieldlinessequence/fieldlinessequencemodule.h>
#include <modules/fieldlinessequence/util/kameleonfieldlinehelper.h>
#include <openspace/documentation/documentation.h>
#include <openspace/engine/globals.h>
#include <openspace/engine/windowdelegate.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/format.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/assert.h>
#include <openspace/misc/dictionary.h>
#include <openspace/misc/exception.h>
#include <openspace/opengl/openglstatecache.h>
#include <openspace/opengl/programobject.h>
#include <openspace/opengl/texture.h>
#include <openspace/opengl/textureunit.h>
#include <openspace/rendering/renderengine.h>
#include <openspace/util/time.h>
#include <openspace/util/timemanager.h>
#include <openspace/util/updatestructures.h>
#include <algorithm>
#include <cmath>
#include <filesystem>
#include <iterator>
#include <limits>
#include <unordered_map>
#include <utility>

namespace {
    using namespace openspace;

    constexpr std::string_view _loggerCat = "RenderableFieldlinesSequence";

    double extractTriggerTimeFromFilename(const std::filesystem::path& filePath) {
        // Number of characters in filename (excluding '.osfls')
        std::string fileName = filePath.stem().string(); // excludes extension

        // Ensure the separators are correct
        fileName.replace(4, 1, "-");
        fileName.replace(7, 1, "-");
        fileName.replace(10, 1, "T");
        fileName.replace(13, 1, ":");
        fileName.replace(16, 1, ":");
        fileName.replace(19, 1, ".");
        return Time::convertTime(fileName);
    }

    const PropertyOwner::PropertyOwnerInfo ColorInfo = {
        .identifier = "Color",
        .name = "Color",
        .description = "Settings for how to color the field lines. Can either be done "
            "with a fixed uniform color, or by color mapping based on a quantity in the "
            "data."
    };

    constexpr OptionPropertyInfo ColorMethodInfo = {
        .identifier = "ColorMethod",
        .name = "Color method",
        .description = "Color lines uniformly or using color tables based on extra "
            "quantities like, for examples, temperature or particle density.",
        .visibility = Visibility::User
    };

    constexpr OptionPropertyInfo ColorQuantityInfo = {
        .identifier = "ColorQuantity",
        .name = "Quantity to color by",
        .description = "Quantity used to color lines if the 'By Quantity' color method "
            "is selected.",
        .visibility = Visibility::User
    };

    constexpr Vec2PropertyInfo ColorMinMaxInfo = {
        .identifier = "ColorMinMaxRange",
        .name = "Color min max range",
        .description = "A min-max range for what the lowest and highest values of the "
            "color table can be set to.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = glm::vec2(0.f, 100.f),
            .minMax = { glm::vec2(-5000.f), glm::vec2(5000.f) }
        }
    };

    constexpr StringPropertyInfo ColorTablePathInfo = {
        .identifier = "ColorTablePath",
        .name = "Path to color table",
        .description = "Color Table/Transfer Function to use for 'By Quantity' coloring.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr Vec3PropertyInfo ColorUniformInfo = {
        .identifier = "UniformColor",
        .name = "Uniform line color",
        .description = "The uniform color of lines shown when 'Color Method' is set to "
            "'Uniform'.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = glm::vec3(0.3f, 0.57f, 0.75f),
            .minMax = { glm::vec3(0.f), glm::vec3(1.f) }
        }
    };

    constexpr FloatPropertyInfo ColorOpacityInfo = {
        .identifier = "Opacity",
        .name = "Line opacity",
        .description = "The opacity of the field lines, affecting both the uniform "
            "color and the color by quantity. Reduce this to show the animated flow "
            "particles more clearly if animation is used.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = 0.5f,
            .minMax = { 0.f, 1.f }
        }
    };

    constexpr BoolPropertyInfo ColorUseABlendingInfo = {
        .identifier = "ABlendingEnabled",
        .name = "Additive blending",
        .description = "Activate/deactivate additive blending.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = true
        }
    };

    const PropertyOwner::PropertyOwnerInfo FilterInfo = {
        .identifier = "Filter",
        .name = "Filter",
        .description = "Settings controlling filtering by spatial bounds and quantity "
            "values."
    };

    const PropertyOwner::PropertyOwnerInfo BoundsFilterInfo = {
        .identifier = "SpatialBounds",
        .name = "Spatial Bounds",
        .description = "Settings for filtering the field lines based on spatial bounds "
            "(XYZ or radial). Units depend on the simulation model: Earth radii for "
            "BATSRUS, astronomical units for ENLIL, and solar radii for PFSS. For other "
            "models, units depend on the configured distance scale."
    };

    constexpr BoolPropertyInfo UseBoundsFilterInfo = {
        .identifier = "Enabled",
        .name = "Use bounds filter",
        .description = "Enable filtering of the field lines based on the specified "
            "spatial bounds.",
        .visibility = Visibility::User,
        .defaults = {
            .value = false
        }
    };

    constexpr Vec2PropertyInfo BoundsXInfo = {
        .identifier = "LimitsX",
        .name = "X-limits",
        .description = "Valid range along the X-axis [Min, Max].",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = glm::vec2(-1.f, 1.f),
            .minMax = { glm::vec2(-1.f), glm::vec2(1.f) }
        }
    };

    constexpr Vec2PropertyInfo BoundsYInfo = {
        .identifier = "LimitsY",
        .name = "Y-limits",
        .description = "Valid range along the Y-axis [Min, Max].",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = glm::vec2(-1.f, 1.f),
            .minMax = { glm::vec2(-1.f), glm::vec2(1.f) }
        }
    };

    constexpr Vec2PropertyInfo BoundsZInfo = {
        .identifier = "LimitsZ",
        .name = "Z-limits",
        .description = "Valid range along the Z-axis [Min, Max].",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = glm::vec2(-1.f, 1.f),
            .minMax = { glm::vec2(-1.f), glm::vec2(1.f) }
        }
    };

    constexpr Vec2PropertyInfo BoundsRInfo = {
        .identifier = "LimitsR",
        .name = "Radial limits",
        .description = "Valid radial range [Min, Max].",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = glm::vec2(0.f, 1.f),
            .minMax = { glm::vec2(0.f), glm::vec2(1.f) }
        }
    };

    constexpr TriggerPropertyInfo ResetBoundsInfo = {
        .identifier = "Reset",
        .name = "Reset",
        .description = "Reset the bounds to the full extent of the dataset.",
        .visibility = Visibility::AdvancedUser
    };

    const PropertyOwner::PropertyOwnerInfo ValueFilterInfo = {
        .identifier = "ValueFilter",
        .name = "Value Filter",
        .description = "Settings for filtering the field lines based on a quantity value."
    };

    constexpr BoolPropertyInfo UseValueFilterInfo = {
        .identifier = "Enabled",
        .name = "Use value filter",
        .description = "Enable/disable filter by a quantity value.",
        .visibility = Visibility::User,
        .defaults = {
            .value = false
        }
    };

    constexpr Vec2PropertyInfo ValueRangeInfo = {
        .identifier = "Range",
        .name = "Value range",
        .description = "Lower and upper limit of the valid value range. The available "
        "range is based on the loaded data for the selected quantity.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = glm::vec2(0.f, 100.f),
            .minMax = { glm::vec2(-5000.f), glm::vec2(5000.f) }
        }
    };

    constexpr OptionPropertyInfo ValueQuantityInfo = {
        .identifier = "Quantity",
        .name = "Quantity",
        .description = "Quantity in the dataset that is used for the value filter.",
        .visibility = Visibility::AdvancedUser
    };

    const PropertyOwner::PropertyOwnerInfo AnimatedFlowInfo = {
        .identifier = "AnimatedFlow",
        .name = "Animated Flow",
        .description = "Settings for animated flow along the field lines. The flow is "
            "rendered along the lines using either a separate color or the line color at "
            "higher opacity. If it's hard to see, try lowering the line opacity or "
            "change the flow color."
    };

    constexpr BoolPropertyInfo AnimatedFlowEnabledInfo = {
        .identifier = "Enabled",
        .name = "Animated flow enabled",
        .description = "Enable/disable the animated simulated flow along the lines.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = false
        }
    };

    constexpr Vec3PropertyInfo AnimatedFlowColorInfo = {
        .identifier = "Color",
        .name = "Color",
        .description = "Color of particles flow direction indication. If not enabled, "
            "the particle will have the same color as the line and its visibility "
            "depends on the line opacity.",
        .visibility = Visibility::NoviceUser,
        .isEnablable = IsEnablable::Yes,
        .defaults = {
            .value = glm::vec3(0.96f, 0.88f, 0.8f),
            .minMax = { glm::vec3(0.f), glm::vec3(1.f) }
        }
    };

    constexpr FloatPropertyInfo AnimatedFlowOpacityInfo = {
        .identifier = "Opacity",
        .name = "Opacity",
        .description = "Opacity of particles flow direction indication. If the flow is "
            "not visible even at max opacity, try reducing the opacity of the lines "
            "themselves in the 'Color' settings.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = 1.f,
            .minMax = { 0.f, 1.f }
        }
    };

    constexpr BoolPropertyInfo AnimatedFlowReversedInfo = {
        .identifier = "Reversed",
        .name = "Reversed",
        .description = "Toggle to make the animated flow move in the opposite direction.",
        .visibility = Visibility::User,
        .defaults = {
            .value = false
        }
    };

    constexpr IntPropertyInfo AnimatedFlowParticleSizeInfo = {
        .identifier = "ParticleSize",
        .name = "Particle size",
        .description = "Size of the moving particles, given as number of samples along "
            "the fieldline.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 5,
            .minMax = { 0, 500 }
        }
    };

    constexpr IntPropertyInfo AnimatedFlowParticleSpacingInfo = {
        .identifier = "ParticleSpacing",
        .name = "Particle spacing",
        .description = "Spacing between particles, given as number of samples along "
            "the fieldline.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 60,
            .minMax = { 0, 500 }
        }
    };

    constexpr IntPropertyInfo AnimatedFlowSpeedInfo = {
        .identifier = "Speed",
        .name = "Speed",
        .description = "Speed of the animated flow, given as number of fieldline samples "
            "per second.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 20,
            .minMax = { 0, 1000 }
        }
    };

    constexpr FloatPropertyInfo LineWidthInfo = {
        .identifier = "LineWidth",
        .name = "Line width",
        .description = "This value specifies the line width of the fieldlines.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = 1.f,
            .minMax = { 1.f, 20.f }
        }
    };

    constexpr TriggerPropertyInfo TimeJumpButtonInfo = {
        .identifier = "TimeJumpToStart",
        .name = "Jump to start of sequence",
        .description = "Performs a time jump to the start of the sequence.",
        .visibility = Visibility::NoviceUser
    };

    constexpr BoolPropertyInfo SaveDownloadsOnShutdown = {
        .identifier = "SaveDownloadsOnShutdown",
        .name = "Save downloads on shutdown",
        .description = "This is an option for if dynamically downloaded should be saved "
            "between runs or not.",
        .visibility = Visibility::User,
        .defaults = {
            .value = false
        }
    };

    // Visualizes field lines, typically across a sequence of time steps, but also
    // supports a single step. A sequence is a data source consisting of multiple data
    // files that each correspond to a specific time.
    //
    // `LoadingType` can be specified in two ways;
    //
    // 1. `StaticLoading`: In this case all data is loaded when starting OpenSpace. A
    //    `SourceFolder` is then required. The data format is also required to be set with
    //    `InputFileType`.
    //
    // 2. `DynamicDownloading`: This case downloads the data during runtime. For this, a
    //    few parameters are required: `InfoURL` together with `DataID` will construct a
    //    URL that is used for a HTTP request that returns meta data. `DataURL` and
    //    `DataID`, together with this meta data, will be used in constructing another
    //    HTTP request that returns the list with data files. The `DataID` specify which
    //    data source to use.
    //
    // When using CDF data `SeedPointDirectory` is required. Some prior knowledge of the
    // data is needed to use it in this way. `TracingVariable` needs to be set and
    // `ExtraVariables` will have to match what parameters are in the CDF data. Using CDF
    // directly in this `Renderable` is not recommended. Rather use the
    // `KameleonVolumeToFieldlinesTask` task first, to save the data to .osfls or .json.
    struct [[codegen::Dictionary(RenderableFieldlinesSequence)]] Parameters {
        struct Color {
            enum class [[codegen::map(
                openspace::RenderableFieldlinesSequence::ColorMethod)]] ColorMethod
            {
                Uniform,
                ByQuantity [[codegen::key("By Quantity")]]
            };
            std::optional<ColorMethod> method [[codegen::Info(ColorMethodInfo)]];

            std::optional<glm::vec3> uniformColor
                [[codegen::Info(ColorUniformInfo), codegen::color()]];

            std::optional<float> opacity
                [[codegen::Info(ColorOpacityInfo), codegen::inrange(0.f, 1.f)]];

            std::optional<int> quantity [[codegen::Info(ColorQuantityInfo)]];

            struct QuantityColorMapping {
                // Exact quantity name or zero-based index of the quantity to color.
                std::variant<std::string, int> key;
                // Path to the transfer function for this quantity.
                std::optional<std::filesystem::path> path;
                // Optional color range; defaults to the range observed in the data.
                std::optional<glm::vec2> range;
            };
            // Transfer functions and optional ranges for individual quantities.
            std::optional<std::vector<QuantityColorMapping>> quantityColorMappings;

            std::optional<glm::vec2> minMaxRange [[codegen::Info(ColorMinMaxInfo)]];
        };
        std::optional<Color> color [[codegen::Info(ColorInfo)]];

        struct AnimatedFlow {
            std::optional<bool> enabled
                [[codegen::Info(AnimatedFlowEnabledInfo)]];

            std::optional<glm::vec3> color
                [[codegen::Info(AnimatedFlowColorInfo), codegen::color()]];

            std::optional<float> opacity
                [[codegen::Info(AnimatedFlowOpacityInfo), codegen::inrange(0.f, 1.f)]];

            std::optional<int> particleSize
                [[codegen::Info(AnimatedFlowParticleSizeInfo)]];

            std::optional<int> particleSpacing
                [[codegen::Info(AnimatedFlowParticleSpacingInfo)]];

            std::optional<bool> reversed
                [[codegen::Info(AnimatedFlowReversedInfo)]];

            std::optional<int> speed [[codegen::Info(AnimatedFlowSpeedInfo)]];
        };
        std::optional<AnimatedFlow> animatedFlow [[codegen::Info(AnimatedFlowInfo)]];

        struct Filter {
            struct Bounds {
                std::optional<bool> enabled [[codegen::Info(UseBoundsFilterInfo)]];
                std::optional<glm::vec2> x [[codegen::Info(BoundsXInfo)]];
                std::optional<glm::vec2> y [[codegen::Info(BoundsYInfo)]];
                std::optional<glm::vec2> z [[codegen::Info(BoundsZInfo)]];
                std::optional<glm::vec2> r [[codegen::Info(BoundsRInfo)]];
            };
            std::optional<Bounds> spatialBounds [[codegen::Info(BoundsFilterInfo)]];

            struct ValueFilter {
                std::optional<bool> enabled [[codegen::Info(UseValueFilterInfo)]];

                // Key of the quantity to select by default.
                std::optional<std::string> quantity [[codegen::Info(ValueQuantityInfo)]];

                // Initial range for the selected quantity, overridden by a keyed entry.
                std::optional<glm::vec2> range;

                struct QuantityRange {
                    // Exact quantity name or zero-based index of the quantity to filter.
                    std::variant<std::string, int> key;

                    // An optional value range to use when this quantity is selected.
                    std::optional<glm::vec2> range;
                };
                // Optional ranges for quantities that will be set if the quantity is
                // selected in the UI. The default quantity and range is automatically
                // stored in this list.
                std::optional<std::vector<QuantityRange>> mappedRanges;
            };
            std::optional<ValueFilter> valueFilter [[codegen::Info(ValueFilterInfo)]];
        };
        std::optional<Filter> filter [[codegen::Info(FilterInfo)]];

        std::optional<float> lineWidth [[codegen::Info(LineWidthInfo)]];

        std::optional<bool> alphaBlendingEnabled [[codegen::Info(ColorUseABlendingInfo)]];

        // Set if first/last file should render when time is outside of the sequence
        // interval. This can be used regardless of LoadingType. If this value is not
        // specified, the field lines are shown at all times.
        std::optional<bool> showAtAllTimes;

        // If data sets parameter start_time differ from start of run,
        // elapsed_time_in_seconds might be in relation to start of run. ManualTimeOffset
        // will be added to trigger time.
        std::optional<float> manualTimeOffset;

        enum class [[codegen::map(openspace::Model)]] Model {
            Batsrus,
            Enlil,
            Pfss
        };

        // If the simulation model is not specified, it means that the scaleFactor
        // (scaleToMeters) will be 1.0 assuming meter as input.
        std::optional<Model> simulationModel;

        // Convert the models distance unit, ex. AU to meters for Enlil. 1.0 is default,
        // assuming meters as input. Does not need to be specified if simulationModel is
        // specified. When using a different model, use this value to scale your vertex
        // positions to meters.
        std::optional<float> scaleToMeters;

        enum class [[codegen::map(openspace::RenderableFieldlinesSequence::LoadingType)]]
        LoadingType {
            // Download and load files on startup.
            StaticLoading,
            // Download and load files during run time.
            DynamicDownloading
        };

        // Choose type of loading.
        std::optional<LoadingType> loadingType;

        // A maximum number to limit the number of files being downloaded simultaneously.
        std::optional<int> numberOfFilesToQueue;

        // A data ID that corresponds to what dataset to use if using dynamic data
        // downloading.
        std::optional<int> dataID;

        // A URL to a JSON-formatted page with metadata for the `DataURL`.
        // Required if using dynamic downloading.
        std::optional<std::string> infoURL;

        // A URL to a JSON-formatted page with a list of each available data file.
        // Required if using dynamic downloading.
        std::optional<std::string> dataURL;

        enum class
        [[codegen::map(openspace::RenderableFieldlinesSequence::SourceFileType)]]
        SourceFileType {
            Cdf,
            Json,
            Osfls
        };

        // Specify the file format of the data used.
        SourceFileType inputFileType;

        // Path to folder containing the input files.
        std::optional<std::filesystem::path> sourceFolder [[codegen::directory()]];

        // Path to a directory including .txt files that contain seed points. The files
        // need a file name with a timestamp in the format: yyyymmdd_hhmmss.txt.
        // Required if CDF is used as input.
        std::optional<std::filesystem::path> seedPointDirectory [[codegen::directory()]];

        // Extra variables that can be used to color the field lines.
        std::optional<std::vector<std::string>> extraVariables;

        // Which variable in CDF file that represents which vector field in the data to
        // trace field lines in.
        std::optional<std::string> tracingVariable;

        // Decides whether or not to cache the downloaded data between runs. By default,
        // caching is disabled and all downloaded content will be deleted when OpenSpace
        // is shut down. Set to true to save all the downloaded files.
        std::optional<bool> cacheData;
    };
} // namespace
#include "renderablefieldlinessequence_codegen.cpp"

namespace openspace {

Documentation RenderableFieldlinesSequence::Documentation() {
    return codegen::doc<Parameters>(
        "fieldlinessequence_renderable_fieldlinessequence",
        Renderable::Documentation()
    );
}

RenderableFieldlinesSequence::Color::Color(const Dictionary& dictionary,
                                           const std::vector<DataRange>& dataRanges)
    : PropertyOwner(ColorInfo)
    , method(ColorMethodInfo)
    , quantity(ColorQuantityInfo)
    , selectedRange(ColorMinMaxInfo)
    , colormapPath(ColorTablePathInfo)
    , uniformColor(ColorUniformInfo)
    , opacity(ColorOpacityInfo)
    , _dataRanges(dataRanges)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    if (p.color.has_value()) {
        const Parameters::Color& c = *p.color;
        uniformColor = c.uniformColor.value_or(uniformColor);
        opacity = c.opacity.value_or(opacity);
        quantityTemp = c.quantity.value_or(quantityTemp);
        _minMaxRange = c.minMaxRange;
        if (c.quantityColorMappings.has_value()) {
            for (const Parameters::Color::QuantityColorMapping& mapping :
                 *c.quantityColorMappings)
            {
                const bool isDuplicate = std::ranges::contains(
                    _configuredColorMappings,
                    mapping.key,
                    &QuantityColorMapping::key
                );
                if (isDuplicate) {
                    throw RuntimeError("Duplicate color mappings for the same quantity");
                }

                if (mapping.path.has_value() && !std::filesystem::exists(*mapping.path)) {
                    throw RuntimeError(std::format(
                        "Color table path '{}' is not a valid file", *mapping.path
                    ));
                }

                _configuredColorMappings.push_back({
                    .key = mapping.key,
                    .path = mapping.path,
                    .range = mapping.range
                });
            }
        }
    }

    addProperty(opacity);

    uniformColor.setViewOption(Property::ViewOptions::Color);
    addProperty(uniformColor);

    method.addOption(std::to_underlying(ColorMethod::Uniform), "Uniform");
    method.addOption(std::to_underlying(ColorMethod::ByQuantity), "By Quantity");
    if (p.color.has_value() && p.color->method.has_value()) {
        method = std::to_underlying(codegen::map<ColorMethod>(*p.color->method));
    }
    addProperty(method);

    quantity.onChange([this]() { updateSelection(); });
    addProperty(quantity);

    selectedRange = glm::vec2(0.f, 1.f);
    selectedRange.onChange([this]() {
        const int index = quantity;
        // Save changes done in the UI so they stay when switching back to this option
        if (!_isUpdatingRangeInternally && index >= 0 &&
            static_cast<size_t>(index) < _storedRanges.size())
        {
            _storedRanges[index] = selectedRange.value();
            updateRange();
        }
    });

    selectedRange.setViewOption(Property::ViewOptions::MinMaxRange);
    addProperty(selectedRange);

    colormapPath.onChange([this]() {
        if (std::filesystem::exists(colormapPath.value())) {
            transferFunction = std::make_unique<TransferFunction>(colormapPath.value());
        }
        else {
            LERROR(std::format(
                "Invalid path '{}' to transfer function. Please enter new path",
                colormapPath.value()
            ));
        }
    });
    colormapPath = FieldlinesSequenceModule::DefaultTransferFunctionFile.string();
    addProperty(colormapPath);
}

void RenderableFieldlinesSequence::Color::initializeColorMappings(
                                            const std::vector<std::string>& quantityNames)
{
    _colorTablePaths.assign(
        quantityNames.size(),
        FieldlinesSequenceModule::DefaultTransferFunctionFile
    );
    _storedRanges.assign(quantityNames.size(), std::nullopt);
    std::vector<bool> hasMapping(quantityNames.size(), false);

    for (const QuantityColorMapping& mapping : _configuredColorMappings) {
        size_t index = 0;
        if (const std::string* name = std::get_if<std::string>(&mapping.key)) {
            const auto it = std::ranges::find(quantityNames, *name);
            if (it == quantityNames.end()) {
                LWARNING(std::format(
                    "Could not find quantity '{}' for a configured color mapping", *name
                ));
                continue;
            }
            index = static_cast<size_t>(std::distance(quantityNames.begin(), it));
        }
        else {
            const int configuredIndex = std::get<int>(mapping.key);
            if (configuredIndex < 0 ||
                static_cast<size_t>(configuredIndex) >= quantityNames.size())
            {
                LWARNING(std::format(
                    "Invalid quantity index {} for a configured color mapping",
                    configuredIndex
                ));
                continue;
            }
            index = static_cast<size_t>(configuredIndex);
        }
        if (hasMapping[index]) {
            throw RuntimeError(std::format(
                "Duplicate color mappings for quantity '{}'", quantityNames[index]
            ));
        }
        hasMapping[index] = true;
        if (mapping.path.has_value()) {
            _colorTablePaths[index] = *mapping.path;
        }
        _storedRanges[index] = mapping.range;
    }
}

void RenderableFieldlinesSequence::Color::updateRange() {
    const int index = quantity;
    if (index < 0 || static_cast<size_t>(index) >= _storedRanges.size()) {
        return;
    }
    const size_t i = static_cast<size_t>(index);
    const DataRange dataRange =
        i < _dataRanges.size() ? _dataRanges[i] : std::nullopt;
    const glm::vec2 value = _storedRanges[i].value_or(
        dataRange.value_or(glm::vec2(0.f, 1.f))
    );
    glm::vec2 bounds = _minMaxRange.value_or(
        dataRange.value_or(glm::vec2(-5000.f, 5000.f))
    );
    if (dataRange.has_value()) {
        bounds.x = std::min(bounds.x, dataRange->x);
        bounds.y = std::max(bounds.y, dataRange->y);
    }
    selectedRange.setMinValue(glm::vec2(std::min({ bounds.x, value.x, value.y })));
    selectedRange.setMaxValue(glm::vec2(std::max({ bounds.y, value.x, value.y })));
    _isUpdatingRangeInternally = true;
    selectedRange = value;
    _isUpdatingRangeInternally = false;
}

void RenderableFieldlinesSequence::Color::updateSelection() {
    const int index = quantity;
    if (index < 0 || static_cast<size_t>(index) >= _colorTablePaths.size()) {
        return;
    }
    shouldUpdateBuffer = true;
    updateRange();
    colormapPath = _colorTablePaths[index].string();
}

RenderableFieldlinesSequence::BoundsFilter::BoundsFilter(const Dictionary& dictionary,
                                                       const DatasetBounds& datasetBounds)
    : PropertyOwner(BoundsFilterInfo)
    , enabled(UseBoundsFilterInfo)
    , x(BoundsXInfo)
    , y(BoundsYInfo)
    , z(BoundsZInfo)
    , r(BoundsRInfo)
    , reset(ResetBoundsInfo)
    , _datasetBounds(datasetBounds)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    if (p.filter.has_value() && p.filter->spatialBounds.has_value()) {
        const Parameters::Filter::Bounds& bParams = *p.filter->spatialBounds;
        enabled = bParams.enabled.value_or(enabled);
        x = bParams.x.value_or(x);
        y = bParams.y.value_or(y);
        z = bParams.z.value_or(z);
        r = bParams.r.value_or(r);
        _xEdited = bParams.x.has_value();
        _yEdited = bParams.y.has_value();
        _zEdited = bParams.z.has_value();
        _rEdited = bParams.r.has_value();
    }

    addProperty(enabled);

    x.setViewOption(Property::ViewOptions::MinMaxRange);
    x.onChange([this]() {
        if (!_isUpdatingFromData) {
            _xEdited = true;
        }
    });
    addProperty(x);

    y.setViewOption(Property::ViewOptions::MinMaxRange);
    y.onChange([this]() {
        if (!_isUpdatingFromData) {
            _yEdited = true;
        }
    });
    addProperty(y);

    z.setViewOption(Property::ViewOptions::MinMaxRange);
    z.onChange([this]() {
        if (!_isUpdatingFromData) {
            _zEdited = true;
        }
    });
    addProperty(z);

    r.setViewOption(Property::ViewOptions::MinMaxRange);
    r.onChange([this]() {
        if (!_isUpdatingFromData) {
            _rEdited = true;
        }
    });
    addProperty(r);

    reset.onChange([this]() {
        glm::vec2 boundsX = glm::vec2(_datasetBounds.min.x, _datasetBounds.max.x);
        glm::vec2 boundsY = glm::vec2(_datasetBounds.min.y, _datasetBounds.max.y);
        glm::vec2 boundsZ = glm::vec2(_datasetBounds.min.z, _datasetBounds.max.z);
        glm::vec2 boundsR = glm::vec2(0.f, static_cast<float>(_datasetBounds.maxRadius));

        x = _datasetBounds.hasBounds ? boundsX : BoundsXInfo.defaults.value;
        y = _datasetBounds.hasBounds ? boundsY : BoundsYInfo.defaults.value;
        z = _datasetBounds.hasBounds ? boundsZ : BoundsZInfo.defaults.value;
        r = _datasetBounds.hasBounds ? boundsR : BoundsRInfo.defaults.value;
        _xEdited = false;
        _yEdited = false;
        _zEdited = false;
        _rEdited = false;
    });
    addProperty(reset);
}

void RenderableFieldlinesSequence::BoundsFilter::updateRangesFromData() {
    const auto updateRange = [](Vec2Property& property, glm::vec2 range, bool edited) {
        const glm::vec2 v = property.value();
        const float min = edited ? std::min({ range.x, v.x, v.y }) : range.x;
        const float max = edited ? std::max({ range.y, v.x, v.y }) : range.y;
        property.setMinValue(glm::vec2(min));
        property.setMaxValue(glm::vec2(max));
        if (!edited) {
            property = range;
        }
    };

    _isUpdatingFromData = true;
    updateRange(x, glm::vec2(_datasetBounds.min.x, _datasetBounds.max.x), _xEdited);
    updateRange(y, glm::vec2(_datasetBounds.min.y, _datasetBounds.max.y), _yEdited);
    updateRange(z, glm::vec2(_datasetBounds.min.z, _datasetBounds.max.z), _zEdited);
    updateRange(
        r,
        glm::vec2(0.f, static_cast<float>(_datasetBounds.maxRadius)),
        _rEdited
    );
    _isUpdatingFromData = false;
}

RenderableFieldlinesSequence::ValueFilter::ValueFilter(const Dictionary& dictionary,
                                                 const std::vector<DataRange>& dataRanges)
    : PropertyOwner(ValueFilterInfo)
    , enabled(UseValueFilterInfo)
    , quantity(ValueQuantityInfo)
    , range(ValueRangeInfo)
    , _dataRanges(dataRanges)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    if (p.filter.has_value() && p.filter->valueFilter.has_value()) {
        const Parameters::Filter::ValueFilter& vParams = *p.filter->valueFilter;
        enabled = vParams.enabled.value_or(enabled);
        quantityTemp = vParams.quantity;
        _initialRange = vParams.range;

        if (vParams.mappedRanges.has_value()) {
            using QuantityRange = Parameters::Filter::ValueFilter::QuantityRange;
            for (const QuantityRange& quantityRange : *vParams.mappedRanges) {
                _configuredRangeOptions.push_back({
                    .key = quantityRange.key,
                    .range = quantityRange.range
                });
            }
        }
    }

    addProperty(enabled);

    quantity.onChange([this]() {
        isDirty = true;
        updateFilterRange();
    });
    addProperty(quantity);

    if (_storedRanges.empty()) {
        range = glm::vec2(0.f, 1.f);
    }

    range.onChange([this]() {
        if (_isUpdatingRangeInternally) {
            return;
        }
        const int index = quantity.value();
        // Save changes done in the UI so they stay when switching back to this option
        if (index >= 0) {
            if (static_cast<size_t>(index) >= _storedRanges.size()) {
                _storedRanges.resize(static_cast<size_t>(index) + 1);
            }
            _storedRanges[index] = range.value();
            updateFilterRange();
        }
    });
    range.setViewOption(Property::ViewOptions::MinMaxRange);
    addProperty(range);

    updateFilterRange();
}

RenderableFieldlinesSequence::Filter::Filter(const Dictionary& dictionary,
                                             const std::vector<DataRange>& dataRanges,
                                             const DatasetBounds& datasetBounds)
    : PropertyOwner(FilterInfo)
    , valueFilter(dictionary, dataRanges)
    , bounds(dictionary, datasetBounds)
{
    addPropertySubOwner(valueFilter);
    addPropertySubOwner(bounds);
}

RenderableFieldlinesSequence::AnimatedFlow::AnimatedFlow(const Dictionary& dictionary)
    : PropertyOwner(AnimatedFlowInfo)
    , enabled(AnimatedFlowEnabledInfo)
    , color(AnimatedFlowColorInfo)
    , opacity(AnimatedFlowOpacityInfo)
    , particleSize(AnimatedFlowParticleSizeInfo)
    , particleSpacing(AnimatedFlowParticleSpacingInfo)
    , reversed(AnimatedFlowReversedInfo)
    , speed(AnimatedFlowSpeedInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    addProperty(Fadeable::_fade);

    if (p.animatedFlow.has_value()) {
        const Parameters::AnimatedFlow& animatedFlow = *p.animatedFlow;
        enabled = animatedFlow.enabled.value_or(enabled);
        reversed = animatedFlow.reversed.value_or(reversed);
        color = animatedFlow.color.value_or(color);
        opacity = animatedFlow.opacity.value_or(opacity);
        particleSize = animatedFlow.particleSize.value_or(particleSize);
        particleSpacing = animatedFlow.particleSpacing.value_or(particleSpacing);
        speed = animatedFlow.speed.value_or(speed);
    }

    addProperty(enabled);
    addProperty(reversed);

    // A separate property lets us customize documentation and visibility, unlike
    // Fadeable::_opacity (emmbr)
    addProperty(opacity);

    color.setViewOption(Property::ViewOptions::Color);
    addProperty(color);

    addProperty(particleSize);
    addProperty(particleSpacing);
    addProperty(speed);
}

void RenderableFieldlinesSequence::ValueFilter::initializeRanges(
                                            const std::vector<std::string>& quantityNames)
{
    _storedRanges.assign(quantityNames.size(), std::nullopt);

    const int selectedIndex = quantity;
    if (_initialRange.has_value() && selectedIndex >= 0 &&
        static_cast<size_t>(selectedIndex) < _storedRanges.size())
    {
        _storedRanges[selectedIndex] = _initialRange;
    }

    for (const QuantityRangeOption& option : _configuredRangeOptions) {
        size_t index = 0;
        if (const std::string* name = std::get_if<std::string>(&option.key)) {
            const auto quantityIter = std::ranges::find(quantityNames, *name);
            if (quantityIter == quantityNames.end()) {
                LWARNING(std::format(
                    "Could not find quantity '{}' for a configured value filter range",
                    *name
                ));
                continue;
            }
            index = static_cast<size_t>(
                std::distance(quantityNames.begin(), quantityIter)
            );
        }
        else {
            const int configuredIndex = std::get<int>(option.key);
            if (configuredIndex < 0 ||
                static_cast<size_t>(configuredIndex) >= quantityNames.size())
            {
                LWARNING(std::format(
                    "Invalid quantity index {} for a configured value filter range",
                    configuredIndex
                ));
                continue;
            }
            index = static_cast<size_t>(configuredIndex);
        }
        _storedRanges[index] = option.range;
    }
}

void RenderableFieldlinesSequence::ValueFilter::updateFilterRange() {
    const int index = quantity;

    if (index < 0) {
        return;
    }

    const size_t selectedIndex = static_cast<size_t>(index);

    const DataRange dataRange = selectedIndex < _dataRanges.size() ?
        _dataRanges[selectedIndex] : std::nullopt;

    const DataRange savedRange = selectedIndex < _storedRanges.size() ?
        _storedRanges[selectedIndex] : std::nullopt;

    const glm::vec2 minMax = dataRange.value_or(glm::vec2(-5000.f, 5000.f));

    // Update the range property with the computed min and max values
    range.setMinValue(glm::vec2(minMax.x));
    range.setMaxValue(glm::vec2(minMax.y));
    _isUpdatingRangeInternally = true;
    // Prefer a saved range, then the range computed from data
    range = savedRange.value_or(dataRange.value_or(glm::vec2(0.f, 1.f)));
    _isUpdatingRangeInternally = false;
}

RenderableFieldlinesSequence::RenderableFieldlinesSequence(const Dictionary& dictionary)
    : Renderable(dictionary)
    , _color(dictionary, _dataRanges)
    , _filter(dictionary, _dataRanges, _datasetBounds)
    , _animatedFlow(dictionary)
    , _useAdditiveBlending(ColorUseABlendingInfo)
    , _lineWidth(LineWidthInfo)
    , _jumpToStart(TimeJumpButtonInfo)
    , _saveDownloadsOnShutdown(SaveDownloadsOnShutdown)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    addProperty(Fadeable::_opacity);

    _inputFileType = codegen::map<SourceFileType>(p.inputFileType);
    if (p.loadingType.has_value()) {
        _loadingType = codegen::map<LoadingType>(*p.loadingType);
    }
    else {
        _loadingType = LoadingType::StaticLoading;
    }

    if (_loadingType == LoadingType::DynamicDownloading &&
        _inputFileType == SourceFileType::Cdf)
    {
        throw RuntimeError(
            "Dynamic loading (or downloading) is only supported for .osfls and .json "
            "files"
        );
    }

    if (_loadingType == LoadingType::StaticLoading && !p.sourceFolder.has_value()) {
        throw RuntimeError(
            "Either dynamic downloading parameters or a sync folder must be specified"
        );
    }

    if (p.simulationModel.has_value()) {
        _model = codegen::map<Model>(*p.simulationModel);
    }
    else {
        _model = Model::Invalid;
    }

    setModelDependentConstants();

    // Setting the scaling factor after model to support the case with unknown models
    // (model = invalid), but scaling factor being specified
    _scalingFactor = p.scaleToMeters.value_or(_scalingFactor);
    if (!std::isfinite(_scalingFactor) || _scalingFactor <= 0.f) {
        LWARNING("Cannot calculate filter limits with a non-positive or invalid scale");
    }

    if (_loadingType == LoadingType::DynamicDownloading) {
        if (!p.dataID.has_value()) {
            throw RuntimeError(
                "If running with dynamic downloading, DataID needs to be specified"
            );
        }
        _dataID = *p.dataID;

        _nFilesToQueue = static_cast<size_t>(
            p.numberOfFilesToQueue.value_or(_nFilesToQueue)
        );

        if (!p.infoURL.has_value()) {
            throw RuntimeError("InfoURL has to be provided");
        }
        _infoURL = *p.infoURL;

        if (!p.dataURL.has_value()) {
            throw RuntimeError("DataURL has to be provided");
        }
        _dataURL = *p.dataURL;
    }
    else {
        assert_msg(
            p.sourceFolder.has_value(),
            "sourceFolder not specified though it should not be able to get here"
        );
        std::filesystem::path path = p.sourceFolder.value();
        namespace fs = std::filesystem;
        for (const fs::directory_entry& e : fs::directory_iterator(path)) {
            if (!e.is_regular_file()) {
                continue;
            }
            File file = {
                .status = File::FileStatus::Downloaded,
                .path = e.path(),
                .timestamp = -1.0
            };
            _files.push_back(std::move(file));
            if (_files[0].path.empty()) {
                throw RuntimeError(std::format(
                    "Error finding file '{}' in folder '{}'",
                    e.path().filename(), path
                ));
            }
        }
        _maxLoadedFiles = _files.size();
    }

    _extraVars = p.extraVariables.value_or(_extraVars);

    _useAdditiveBlending = p.alphaBlendingEnabled.value_or(_useAdditiveBlending);
    addProperty(_useAdditiveBlending);

    _lineWidth = p.lineWidth.value_or(_lineWidth);
    addProperty(_lineWidth);

    _renderForever = p.showAtAllTimes.value_or(_renderForever);
    _manualTimeOffset = p.manualTimeOffset.value_or(_manualTimeOffset);

    if (_loadingType == LoadingType::StaticLoading){
        staticallyLoadFiles(p.seedPointDirectory, p.tracingVariable);
        computeSequenceEndTime();
    }

    _jumpToStart.onChange([this]() {
        if (_atLeastOneFileLoaded) {
            global::timeManager->setTimeNextFrame(Time(_files[0].timestamp));
        }
    });

    addProperty(_jumpToStart);

    _saveDownloadsOnShutdown = p.cacheData.value_or(_saveDownloadsOnShutdown);
    addProperty(_saveDownloadsOnShutdown);

    addPropertySubOwner(_color);
    addPropertySubOwner(_filter);
    addPropertySubOwner(_animatedFlow);
}

void RenderableFieldlinesSequence::staticallyLoadFiles(
                           const std::optional<std::filesystem::path>& seedPointDirectory,
                                        const std::optional<std::string>& tracingVariable)
{
    switch (_inputFileType) {
        case SourceFileType::Cdf:
            _seedPointDirectory = seedPointDirectory.value_or(_seedPointDirectory);
            _tracingVariable = tracingVariable.value_or(_tracingVariable);
            for (File& file : _files) {
                if (!tracingVariable.has_value()) {
                    throw RuntimeError("No tracing variable specified");
                }
                std::vector<std::string> extraMagVars =
                    extractMagnitudeVarsFromStrings(_extraVars);
                std::unordered_map<std::string, std::vector<glm::vec3>> seedsPerFiles =
                    extractSeedPointsFromFiles(_seedPointDirectory);
                if (seedsPerFiles.empty()) {
                    throw RuntimeError("No seed files found");
                }
                const bool success = convertCdfToFieldlinesState(
                    file.state,
                    file.path.string(),
                    seedsPerFiles,
                    _manualTimeOffset,
                    _tracingVariable,
                    _extraVars,
                    extraMagVars
                );
                if (success) {
                    updateRangesFromData(file.state);
                }
            }
            break;
        case SourceFileType::Json:
            for (File& file : _files) {
                const bool success = file.state.loadStateFromJson(
                    file.path.string(),
                    _model,
                    _scalingFactor
                );
                if (success) {
                    updateRangesFromData(file.state);
                }
            }
            break;
        case SourceFileType::Osfls:
            for (File& file : _files) {
                loadFile(file);
                updateRangesFromData(file.state);
            }
            break;
        default:
            throw MissingCaseException();
    }

    _isLoadingStateFromDisk = false;
    for (File& file : _files) {
        if (!file.path.empty() && file.status != File::FileStatus::Loaded) {
            file.status = File::FileStatus::Loaded;
            file.timestamp = extractTriggerTimeFromFilename(file.path);
            _atLeastOneFileLoaded = true;
        }
    }
    std::ranges::sort(_files, std::ranges::less{}, &File::timestamp);
}

void RenderableFieldlinesSequence::updateRangesFromData(const FieldlinesState& state) {
    bool boundsChanged = false;
    if (std::isfinite(_scalingFactor) && _scalingFactor > 0.f) {
        for (const glm::vec3& position : state.vertexPositions()) {
            const glm::dvec3 point = glm::dvec3(position) /
                static_cast<double>(_scalingFactor);
            const double radius = glm::length(point);
            constexpr double limit = std::numeric_limits<float>::max();
            if (!std::isfinite(point.x) || !std::isfinite(point.y) ||
                !std::isfinite(point.z) || !std::isfinite(radius) || radius > limit)
            {
                continue;
            }

            if (!_datasetBounds.hasBounds) {
                _datasetBounds.min = point;
                _datasetBounds.max = point;
                _datasetBounds.hasBounds = true;
                boundsChanged = true;
            }
            else {
                const glm::dvec3 min = glm::min(_datasetBounds.min, point);
                const glm::dvec3 max = glm::max(_datasetBounds.max, point);
                boundsChanged |= min != _datasetBounds.min || max != _datasetBounds.max;
                _datasetBounds.min = min;
                _datasetBounds.max = max;
            }
            boundsChanged |= radius > _datasetBounds.maxRadius;
            _datasetBounds.maxRadius = std::max(_datasetBounds.maxRadius, radius);
        }
    }
    if (boundsChanged) {
        _filter.bounds.updateRangesFromData();
        setBoundingSphere(
            _datasetBounds.maxRadius * static_cast<double>(_scalingFactor)
        );
    }
    const std::vector<std::vector<float>>& quantities = state.extraQuantities();
    if (_dataRanges.size() < quantities.size()) {
        _dataRanges.resize(quantities.size());
    }
    assert_msg(quantities.size() == _dataRanges.size(), "Mismatching sizes");

    for (size_t index = 0; index < quantities.size(); index++) {
        for (float value : quantities[index]) {
            if (!std::isfinite(value)) {
                continue;
            }
            if (!_dataRanges[index].has_value()) {
                _dataRanges[index] = glm::vec2(value);
            }
            else {
                glm::vec2& dataRange = *_dataRanges[index];
                dataRange.x = std::min(dataRange.x, value);
                dataRange.y = std::max(dataRange.y, value);
            }
        }
    }
    _filter.valueFilter.updateFilterRange();
    _color.updateRange();
}

void RenderableFieldlinesSequence::initialize() {
    _isFirstLoad = true;
}

void RenderableFieldlinesSequence::initializeGL() {
    _shaderProgram = global::renderEngine->buildRenderProgram(
        "FieldlinesSequence",
        absPath("${MODULE_FIELDLINESSEQUENCE}/shaders/fieldlinessequence_vs.glsl"),
        absPath("${MODULE_FIELDLINESSEQUENCE}/shaders/fieldlinessequence_fs.glsl")
    );

    glCreateVertexArrays(1, &_vao);

    glEnableVertexArrayAttrib(_vao, 0);
    glVertexArrayAttribFormat(_vao, 0, 3, GL_FLOAT, GL_FALSE, 0);
    glVertexArrayAttribBinding(_vao, 0, 0);

    glDisableVertexArrayAttrib(_vao, 1);
    glVertexArrayAttribFormat(_vao, 1, 1, GL_FLOAT, GL_FALSE, 0);
    glVertexArrayAttribBinding(_vao, 1, 1);

    glDisableVertexArrayAttrib(_vao, 2);
    glVertexArrayAttribFormat(_vao, 2, 1, GL_FLOAT, GL_FALSE, 0);
    glVertexArrayAttribBinding(_vao, 2, 2);

    // Needed for additive blending
    setRenderBin(Renderable::RenderBin::Overlay);
}

void RenderableFieldlinesSequence::setModelDependentConstants() {
    switch (_model) {
        case Model::Batsrus:
            _scalingFactor = ReToMeter;
            break;
        case Model::Enlil:
            _animatedFlow.reversed = true;
            _scalingFactor = AuToMeter;
            break;
        case Model::Pfss:
            _scalingFactor = RsToMeter;
            break;
        default:
            break;
    }
}

void RenderableFieldlinesSequence::deinitializeGL() {
    glDeleteVertexArrays(1, &_vao);
    glDeleteBuffers(1, &_vboPosition);
    glDeleteBuffers(1, &_vboColor);
    glDeleteBuffers(1, &_vboMasking);

    if (_shaderProgram) {
        global::renderEngine->removeRenderProgram(_shaderProgram.get());
        _shaderProgram = nullptr;
    }

    _files.clear();

    if (_loadingType == LoadingType::DynamicDownloading && _dynamicFileDownloader) {
        _dynamicFileDownloader->deinitialize(_saveDownloadsOnShutdown);
    }
}

void RenderableFieldlinesSequence::computeSequenceEndTime() {
    if (_files.empty()) {
        _sequenceEndTime = 0.f;
    }
    else if (_files.size() == 1) {
        _sequenceEndTime = _files[0].timestamp + 7200.f;
        if (_loadingType == LoadingType::StaticLoading && !_renderForever) {
            // TODO (2025-06-10, Elon) Alternativly check at construction and throw
            // exception
            LWARNING(
                "Only one file in data set, but ShowAtAllTimes set to false. Using a 2h "
                "window after the files time stamp to visualize the data"
            );
        }
    }
    else if (_files.size() > 1) {
        const double lastTriggerTime = _files.back().timestamp;
        const double sequenceDuration = lastTriggerTime - _files[0].timestamp;
        const double averageCadence = sequenceDuration / (_files.size() - 1);
        // A multiplier of 3 to the average cadence is added at the end as a buffer
        // 3 because if you start it just before new data came in, you might just be
        // outside the sequence end time otherwise
        _sequenceEndTime = lastTriggerTime + 3 * averageCadence;
    }
}

void RenderableFieldlinesSequence::loadFile(File& file) {
    _isLoadingStateFromDisk = true;
    try {
        if (_inputFileType == SourceFileType::Osfls) {
            file.state = FieldlinesState::createStateFromOsfls(file.path.string());
        }
        else if (_inputFileType == SourceFileType::Json) {
            file.state.loadStateFromJson(
                file.path.string(),
                Model::Invalid,
                _scalingFactor
            );
        }
    }
    catch (const RuntimeError& e) {
        LERRORC(e.component, e.message);
    }
}

void RenderableFieldlinesSequence::trackOldest(File& file) {
    if (file.status == File::FileStatus::Loaded) {
        std::deque<File*>::iterator it = std::ranges::find(_loadedFiles, &file);
        if (it == _loadedFiles.end()) {
            _loadedFiles.push_back(&file);
        }
        // Repopulate the queue if new File makes the queue full
        if (!_loadedFiles.empty() &&
            _loadingType == LoadingType::DynamicDownloading &&
            _loadedFiles.size() >= _maxLoadedFiles)
        {
            File* oldest = _loadedFiles.front();
            // The edge case of when queue just got full and user jumped back to where
            // they started which would make the oldes file in queue to be the active
            // file. In that case we need to make sure we do not unload it
            if (oldest == &file) {
                return;
            }
            oldest->status = File::FileStatus::Downloaded;
            oldest->state.clear();
            _loadedFiles.pop_front();
        }
    }
}

int RenderableFieldlinesSequence::updateActiveIndex(double currentTime) {
    if (_files.empty()) {
        return -1;
    }
    // Sets index to 0 if time is at the first file time stamp and also, if size == 1 then
    // we can expect to not have a sequence and wants to show the one file of fieldlines
    // at all points in time
    if (_files.begin()->timestamp == currentTime || _files.size() == 1) {
        return 0;
    }

    const std::deque<File>::const_iterator iter = std::ranges::upper_bound(
        _files,
        currentTime,
        std::ranges::less{},
        & File::timestamp
    );

    if (iter == _files.begin()) {
        return 0;
    }
    else if (iter != _files.end()) {
        return static_cast<int>(std::distance(_files.cbegin(), iter));
    }
    else {
        return static_cast<int>(_files.size()) - 1;
    }
}

void RenderableFieldlinesSequence::updateDynamicDownloading(double currentTime,
                                                            double deltaTime)
{
    _dynamicFileDownloader->update(currentTime, deltaTime);
    const std::vector<std::filesystem::path>& filesToRead =
        _dynamicFileDownloader->downloadedFiles();
    for (const std::filesystem::path& filePath : filesToRead) {
        File newFile = {
            .status = File::FileStatus::Downloaded,
            .path = filePath,
            .timestamp = extractTriggerTimeFromFilename(filePath.filename())
        };
        const std::deque<File>::const_iterator iter = std::ranges::upper_bound(
            _files,
            currentTime,
            std::ranges::less{},
            &File::timestamp
        );
        std::deque<File>::iterator it = _files.insert(iter, std::move(newFile));
        trackOldest(*it);
    }

    // If all files are moved into _sourceFiles then we can empty the
    // DynamicFileSequenceDownloader's downloaded files list
    _dynamicFileDownloader->clearDownloaded();
}

void RenderableFieldlinesSequence::firstUpdate() {
    std::deque<File>::iterator file = std::ranges::find_if(
        _files,
        [](File& f) { return f.status == File::FileStatus::Loaded; }
    );
    if (file == _files.end()) {
        return;
    }

    const std::vector<std::vector<float>>& quantities = file->state.extraQuantities();
    const std::vector<std::string>& extraNamesVec =
        file->state.extraQuantityNames();

    for (size_t i = 0; i < quantities.size(); i++) {
        _color.quantity.addOption(static_cast<int>(i), extraNamesVec[i]);
        _filter.valueFilter.quantity.addOption(static_cast<int>(i), extraNamesVec[i]);
    }
    _color.initializeColorMappings(extraNamesVec);
    if (!quantities.empty()) {
        _color.quantity.setValue(_color.quantityTemp);
        _color.updateSelection();
    }

    int quantityIndex = 0;
    if (_filter.valueFilter.quantityTemp.has_value()) {
        const std::string& name = *_filter.valueFilter.quantityTemp;
        const auto quantityIter = std::ranges::find(extraNamesVec, name);
        if (quantityIter == extraNamesVec.end()) {
            LWARNING(std::format(
                "Could not find quantity '{}' for the value filter",
                name
            ));
        }
        else {
            quantityIndex = static_cast<int>(
                std::distance(extraNamesVec.begin(), quantityIter)
            );
        }
    }
    if (!quantities.empty()) {
        _filter.valueFilter.quantity.setValue(quantityIndex);
    }
    _filter.valueFilter.initializeRanges(extraNamesVec);
    _filter.valueFilter.updateFilterRange();

    if (std::filesystem::exists(_color.colormapPath.value())) {
        _color.transferFunction =
            std::make_unique<TransferFunction>(_color.colormapPath.value());
    }
    else {
        LWARNING("Invalid path to transfer function, please enter new path");
        _color.colormapPath =
            FieldlinesSequenceModule::DefaultTransferFunctionFile.string();

        _color.transferFunction =
            std::make_unique<TransferFunction>(_color.colormapPath.stringValue());
    }

    _color.shouldUpdateBuffer = true;
    _filter.valueFilter.isDirty = true;

    _isFirstLoad = false;
}

void RenderableFieldlinesSequence::update(const UpdateData& data) {
    if (_shaderProgram->isDirty()) {
        _shaderProgram->rebuildFromFile();
    }
    const double currentTime = data.time.j2000Seconds();
    const double deltaTime = global::timeManager->deltaTime();

    if (_loadingType == LoadingType::DynamicDownloading) {
        if (!_dynamicFileDownloader) {
            const std::string& identifier = parent()->identifier();
            _dynamicFileDownloader = std::make_unique<DynamicFileSequenceDownloader>(
                _dataID,
                identifier,
                _infoURL,
                _dataURL,
                _nFilesToQueue
            );
        }
        updateDynamicDownloading(currentTime, deltaTime);
        computeSequenceEndTime();
    }
    // At least one file in data set needs to be loaded to read extra variables
    if (_isFirstLoad && _atLeastOneFileLoaded) {
        firstUpdate();
    }

    _inInterval = !_files.empty() &&
        currentTime >= _files[0].timestamp &&
        currentTime < _sequenceEndTime;

    // Track if we need to update buffers
    bool needsBufferUpdate = false;
    bool fileWasJustLoaded = false;

    // For the sake of this if statement, it is easiest to think of activeIndex as the
    // previous index and nextIndex as the current
    const int nextIndex = _activeIndex + 1;
    // If _activeIndex is -1 but we are in interval, it means we were before the start of
    // the sequence in the previous frame
    if (_activeIndex == -1 ||
        // If currentTime < active timestamp, it means that we stepped back to a time
        // represented by another state
        // _activeIndex has already been checked if it is <0 in the line above
        currentTime < _files[_activeIndex].timestamp ||
        // If currentTime >= next timestamp, it means that we stepped forward to a time
        // represented by another state
        (nextIndex < static_cast<int>(_files.size()) &&
        currentTime >= _files[nextIndex].timestamp) ||
        // The case when we jumped passed last file. where nextIndex is not < file.size()
        currentTime >= _files[_activeIndex].timestamp)
    {
        int previousIndex = _activeIndex;
        _activeIndex = updateActiveIndex(currentTime);
        // Check index again after updating
        if (_activeIndex == -1) {
            return;
        }
        File& file = _files[_activeIndex];
        if (file.status == File::FileStatus::Downloaded) {
            // If LoadingType is StaticLoading all files will be Loaded would be optimal
            // if loading of next file would happen in the background
            loadFile(file);
            updateRangesFromData(file.state);
            _isLoadingStateFromDisk = false;
            file.status = File::FileStatus::Loaded;
            file.timestamp = extractTriggerTimeFromFilename(file.path);
            _atLeastOneFileLoaded = true;
            computeSequenceEndTime();
            trackOldest(file);
            fileWasJustLoaded = true;
        }

        // If we have a new index or just loaded a file, buffers need to update
        if (previousIndex != _activeIndex || fileWasJustLoaded) {
            needsBufferUpdate = true;
        }
    }

    // Update all buffers together to maintain consistency
    if (needsBufferUpdate) {
        const FieldlinesState& state = _files[_activeIndex].state;
        const std::vector<glm::vec3>& vertPos = state.vertexPositions();

        glDeleteBuffers(1, &_vboPosition);
        glCreateBuffers(1, &_vboPosition);
        glVertexArrayVertexBuffer(_vao, 0, _vboPosition, 0, 3 * sizeof(float));
        glNamedBufferStorage(
            _vboPosition,
            vertPos.size() * sizeof(glm::vec3),
            vertPos.data(),
            GL_NONE_BIT
        );

        _hasQuantityBuffer = state.nExtraQuantities() > 0;
        _color.shouldUpdateBuffer = true;
        _filter.valueFilter.isDirty = true;
    }

    if (_color.shouldUpdateBuffer) {
        const FieldlinesState& state = _files[_activeIndex].state;
        const int index = _color.quantity.value();
        bool success = false;
        std::vector<float> quantities;
        if (index >= 0 && static_cast<size_t>(index) < state.nExtraQuantities()) {
            quantities = state.extraQuantity(static_cast<size_t>(index), success);
        }

        if (success) {
            glEnableVertexArrayAttrib(_vao, 1);

            glDeleteBuffers(1, &_vboColor);
            glCreateBuffers(1, &_vboColor);
            glVertexArrayVertexBuffer(_vao, 1, _vboColor, 0, sizeof(float));
            glNamedBufferStorage(
                _vboColor,
                quantities.size() * sizeof(float),
                quantities.data(),
                GL_NONE_BIT
            );
        }
        else {
            glDisableVertexArrayAttrib(_vao, 1);
        }
        _color.shouldUpdateBuffer = false;
    }

    if (_filter.valueFilter.isDirty) {
        const FieldlinesState& state = _files[_activeIndex].state;
        const int index = _filter.valueFilter.quantity.value();
        bool success = false;
        std::vector<float> quantities;
        if (index >= 0 && static_cast<size_t>(index) < state.nExtraQuantities()) {
            quantities = state.extraQuantity(static_cast<size_t>(index), success);
        }

        if (success) {
            glEnableVertexArrayAttrib(_vao, 2);

            glDeleteBuffers(1, &_vboMasking);
            glCreateBuffers(1, &_vboMasking);
            glVertexArrayVertexBuffer(_vao, 2, _vboMasking, 0, sizeof(float));

            glNamedBufferStorage(
                _vboMasking,
                quantities.size() * sizeof(float),
                quantities.data(),
                GL_NONE_BIT
            );
        }
        else {
            glDisableVertexArrayAttrib(_vao, 2);
        }
        _filter.valueFilter.isDirty = false;
    }
}

void RenderableFieldlinesSequence::render(const RenderData& data, RendererTasks&) {
    if (_files.empty() || _isFirstLoad) {
        return;
    }
    if (!_inInterval && !_renderForever) {
        return;
    }

    _shaderProgram->activate();

    // Calculate Model View MatrixProjection
    const glm::dmat4 rotMat = glm::dmat4(data.modelTransform.rotation);
    const glm::dmat4 modelMat =
        glm::translate(glm::dmat4(1.0), data.modelTransform.translation) *
        rotMat *
        glm::dmat4(glm::scale(glm::dmat4(1), glm::dvec3(data.modelTransform.scale)));
    const glm::dmat4 modelViewMat = data.camera.combinedViewMatrix() * modelMat;

    _shaderProgram->setUniform(
        "modelViewProjection",
        data.camera.sgctInternal.projectionMatrix() * glm::mat4(modelViewMat)
    );

    const bool colorByQuantity = _hasQuantityBuffer &&
        _color.method == std::to_underlying(ColorMethod::ByQuantity);

    const bool useMasking = _filter.valueFilter.enabled && _hasQuantityBuffer;

    _shaderProgram->setUniform(
        "colorMethod",
        std::to_underlying(
            colorByQuantity ? ColorMethod::ByQuantity : ColorMethod::Uniform
        )
    );
    _shaderProgram->setUniform("uniformColor", _color.uniformColor);
    _shaderProgram->setUniform("lineOpacity", _color.opacity);
    _shaderProgram->setUniform("usingDomain", _filter.bounds.enabled);
    _shaderProgram->setUniform("usingMasking", useMasking);

    if (colorByQuantity) {
        _color.transferFunction->update();
        opengl::TextureUnit textureUnit;
        textureUnit.bind(_color.transferFunction->texture());
        _shaderProgram->setUniform("transferFunction", textureUnit);
        _shaderProgram->setUniform("selectedColorRange", _color.selectedRange);
    }

    if (useMasking) {
        _shaderProgram->setUniform("maskingRange", _filter.valueFilter.range.value());
    }

    _shaderProgram->setUniform("domainLimR", _filter.bounds.r.value() * _scalingFactor);
    _shaderProgram->setUniform("domainLimX", _filter.bounds.x.value() * _scalingFactor);
    _shaderProgram->setUniform("domainLimY", _filter.bounds.y.value() * _scalingFactor);
    _shaderProgram->setUniform("domainLimZ", _filter.bounds.z.value() * _scalingFactor);

    // Animated flow / particles
    _shaderProgram->setUniform("flowColor", _animatedFlow.color);
    _shaderProgram->setUniform(
        "flowOpacity",
        _animatedFlow.opacity * _animatedFlow.Fadeable::opacity()
    );
    _shaderProgram->setUniform("useFlowColor", _animatedFlow.color.isEnabled());
    _shaderProgram->setUniform("showParticles", _animatedFlow.enabled);
    _shaderProgram->setUniform("particleSize", _animatedFlow.particleSize);
    _shaderProgram->setUniform("particleSpacing", _animatedFlow.particleSpacing);
    _shaderProgram->setUniform("particleSpeed", _animatedFlow.speed);
    _shaderProgram->setUniform(
        "time",
        global::windowDelegate->applicationTime() * (_animatedFlow.reversed ? -1 : 1)
    );

    _shaderProgram->setUniform("opacity", opacity());

    if (_useAdditiveBlending) {
        glDepthMask(false);
        glBlendFunc(GL_SRC_ALPHA, GL_ONE);
    }

    glBindVertexArray(_vao);
    glLineWidth(_lineWidth);

    int loadedIndex = _activeIndex;
    if (loadedIndex == -1) {
        return;
    }
    while (_files[loadedIndex].status != File::FileStatus::Loaded) {
        --loadedIndex;
        if (loadedIndex < 0) {
            LWARNING("No file at or before current time is loaded");
            return;
        }
    }

    const FieldlinesState& state = _files[loadedIndex].state;
    glMultiDrawArrays(
        GL_LINE_STRIP,
        state.lineStart().data(),
        state.lineCount().data(),
        static_cast<GLsizei>(state.lineStart().size())
    );

    glBindVertexArray(0);
    _shaderProgram->deactivate();

    global::renderEngine->openglStateCache().resetBlendState();
    global::renderEngine->openglStateCache().resetDepthState();
}

} // namespace openspace
