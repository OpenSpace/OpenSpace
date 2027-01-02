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

#include <modules/base/rendering/renderablechernofffaces.h>

#include <modules/base/basemodule.h>
#include <openspace/documentation/documentation.h>
#include <openspace/engine/globals.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/glm.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/dictionary.h>
#include <openspace/opengl/openglstatecache.h>
#include <openspace/opengl/programobject.h>
#include <openspace/rendering/renderengine.h>
#include <openspace/util/updatestructures.h>
#include <algorithm>
#include <cctype>
#include <cstddef>
#include <filesystem>
#include <format>
#include <fstream>
#include <limits>
#include <memory>
#include <optional>
#include <sstream>

namespace {
    using namespace openspace;

    constexpr std::string_view _loggerCat = "RenderableChernoffFaces";

    struct GPUPoint {
        glm::vec3 pos;
        float faceWidth;
        float faceHeight;
        float eyeSize;
        float eyeSlant;
        float pupil;
        float brow;
        float smile;
        float mouthWidth;
        float nose;
        float color;
    };

    constexpr StringPropertyInfo CsvFileInfo = {
        .identifier = "File",
        .name = "CSV file",
        .description = "The path to the CSV file containing 3D point coordinates and feature columns.",
        .visibility = Visibility::NoviceUser
    };

    constexpr FloatPropertyInfo BaseSizeInfo = {
        .identifier = "BaseSize",
        .name = "Base face size",
        .description = "Base radius of the Chernoff face billboards.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = 15.f,
            .minMax = { 0.1f, 200.f }
        }
    };

    constexpr FloatPropertyInfo ScaleExponentInfo = {
        .identifier = "ScaleExponent",
        .name = "Scale exponent",
        .description = "Distance scale attenuation exponent.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = 1.5f,
            .minMax = { 0.f, 5.f }
        }
    };

    constexpr OptionPropertyInfo FaceWidthInfo = {
        .identifier = "FaceWidth",
        .name = "Face width",
        .description = "CSV column mapped to face aspect width.",
        .visibility = Visibility::NoviceUser
    };

    constexpr OptionPropertyInfo FaceHeightInfo = {
        .identifier = "FaceHeight",
        .name = "Face height",
        .description = "CSV column mapped to face aspect height.",
        .visibility = Visibility::NoviceUser
    };

    constexpr OptionPropertyInfo EyeSizeInfo = {
        .identifier = "EyeSize",
        .name = "Eye size",
        .description = "CSV column mapped to eye scale.",
        .visibility = Visibility::NoviceUser
    };

    constexpr OptionPropertyInfo EyeSlantInfo = {
        .identifier = "EyeSlant",
        .name = "Eye slant",
        .description = "CSV column mapped to eye tilt.",
        .visibility = Visibility::NoviceUser
    };

    constexpr OptionPropertyInfo PupilSizeInfo = {
        .identifier = "PupilSize",
        .name = "Pupil size",
        .description = "CSV column mapped to pupil radius.",
        .visibility = Visibility::NoviceUser
    };

    constexpr OptionPropertyInfo BrowAngleInfo = {
        .identifier = "BrowAngle",
        .name = "Eyebrow angle",
        .description = "CSV column mapped to eyebrow tilt.",
        .visibility = Visibility::NoviceUser
    };

    constexpr OptionPropertyInfo MouthSmileInfo = {
        .identifier = "MouthSmile",
        .name = "Mouth smile",
        .description = "CSV column mapped to mouth curvature (smile/frown).",
        .visibility = Visibility::NoviceUser
    };

    constexpr OptionPropertyInfo MouthWidthInfo = {
        .identifier = "MouthWidth",
        .name = "Mouth width",
        .description = "CSV column mapped to mouth width.",
        .visibility = Visibility::NoviceUser
    };

    constexpr OptionPropertyInfo NoseSizeInfo = {
        .identifier = "NoseSize",
        .name = "Nose size",
        .description = "CSV column mapped to nose height and width.",
        .visibility = Visibility::NoviceUser
    };

    constexpr OptionPropertyInfo ColorParamInfo = {
        .identifier = "ColorParam",
        .name = "Color attribute",
        .description = "CSV column mapped to face hue.",
        .visibility = Visibility::NoviceUser
    };

    // Renders a 3D point cloud where each data point is represented as a billboarded
    // Chernoff face driven by normalized columns from a CSV file.
    struct [[codegen::Dictionary(RenderableChernoffFaces)]] Parameters {
        std::filesystem::path file [[codegen::Info(CsvFileInfo)]];

        std::optional<float> baseSize [[codegen::Info(BaseSizeInfo)]];
        std::optional<float> scaleExponent [[codegen::Info(ScaleExponentInfo)]];

        std::optional<std::string> faceWidth [[codegen::Info(FaceWidthInfo)]];
        std::optional<std::string> faceHeight [[codegen::Info(FaceHeightInfo)]];
        std::optional<std::string> eyeSize [[codegen::Info(EyeSizeInfo)]];
        std::optional<std::string> eyeSlant [[codegen::Info(EyeSlantInfo)]];
        std::optional<std::string> pupilSize [[codegen::Info(PupilSizeInfo)]];
        std::optional<std::string> browAngle [[codegen::Info(BrowAngleInfo)]];
        std::optional<std::string> mouthSmile [[codegen::Info(MouthSmileInfo)]];
        std::optional<std::string> mouthWidth [[codegen::Info(MouthWidthInfo)]];
        std::optional<std::string> noseSize [[codegen::Info(NoseSizeInfo)]];
        std::optional<std::string> colorParam [[codegen::Info(ColorParamInfo)]];
    };
} // namespace
#include "renderablechernofffaces_codegen.cpp"

namespace openspace {

Documentation RenderableChernoffFaces::Documentation() {
    return codegen::doc<Parameters>(
        "base_renderable_chernoff_faces",
        Renderable::Documentation()
    );
}

RenderableChernoffFaces::RenderableChernoffFaces(const Dictionary& dictionary)
    : Renderable(dictionary)
    , _csvFile(CsvFileInfo)
    , _baseSize(BaseSizeInfo)
    , _faceScaleExponent(ScaleExponentInfo)
    , _mapFaceWidth{ OptionProperty(FaceWidthInfo), -1, "" }
    , _mapFaceHeight{ OptionProperty(FaceHeightInfo), -1, "" }
    , _mapEyeSize{ OptionProperty(EyeSizeInfo), -1, "" }
    , _mapEyeSlant{ OptionProperty(EyeSlantInfo), -1, "" }
    , _mapPupilSize{ OptionProperty(PupilSizeInfo), -1, "" }
    , _mapBrowAngle{ OptionProperty(BrowAngleInfo), -1, "" }
    , _mapMouthSmile{ OptionProperty(MouthSmileInfo), -1, "" }
    , _mapMouthWidth{ OptionProperty(MouthWidthInfo), -1, "" }
    , _mapNoseSize{ OptionProperty(NoseSizeInfo), -1, "" }
    , _mapColorParameter{ OptionProperty(ColorParamInfo), -1, "" }
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    addProperty(Fadeable::_opacity);

    _csvFile = p.file.string();
    _csvFile.onChange([this]() { _dataDirty = true; });
    addProperty(_csvFile);

    _baseSize = p.baseSize.value_or(_baseSize);
    addProperty(_baseSize);

    _faceScaleExponent = p.scaleExponent.value_or(_faceScaleExponent);
    addProperty(_faceScaleExponent);

    auto setupMapping = [this](FeatureMapping& m, const std::optional<std::string>& initial) {
        m.property.addOption(-1, "None (Default 0.5)");
        m.property.onChange([this, &m]() {
            m.activeColumnIndex = m.property.value();
            _bufferDirty = true;
        });
        addProperty(m.property);

        if (initial.has_value()) {
            m.initialColumnName = *initial;
        }
    };

    setupMapping(_mapFaceWidth, p.faceWidth);
    setupMapping(_mapFaceHeight, p.faceHeight);
    setupMapping(_mapEyeSize, p.eyeSize);
    setupMapping(_mapEyeSlant, p.eyeSlant);
    setupMapping(_mapPupilSize, p.pupilSize);
    setupMapping(_mapBrowAngle, p.browAngle);
    setupMapping(_mapMouthSmile, p.mouthSmile);
    setupMapping(_mapMouthWidth, p.mouthWidth);
    setupMapping(_mapNoseSize, p.noseSize);
    setupMapping(_mapColorParameter, p.colorParam);
}

void RenderableChernoffFaces::initializeGL() {
    _program = BaseModule::ProgramObjectManager.request(
        "ChernoffFacesProgram",
        []() -> std::unique_ptr<opengl::ProgramObject> {
            return global::renderEngine->buildRenderProgram(
                "ChernoffFacesProgram",
                absPath("${MODULE_BASE}/shaders/chernoff_vs.glsl"),
                absPath("${MODULE_BASE}/shaders/chernoff_fs.glsl"),
                absPath("${MODULE_BASE}/shaders/chernoff_gs.glsl")
            );
        }
    );

    glCreateBuffers(1, &_vbo);
    glCreateVertexArrays(1, &_vao);
    glVertexArrayVertexBuffer(_vao, 0, _vbo, 0, sizeof(GPUPoint));

    // Location 0: Position (vec3)
    glEnableVertexArrayAttrib(_vao, 0);
    glVertexArrayAttribFormat(_vao, 0, 3, GL_FLOAT, GL_FALSE, offsetof(GPUPoint, pos));
    glVertexArrayAttribBinding(_vao, 0, 0);

    // Location 1: Face Features A (faceW, faceH, eyeSize, eyeSlant)
    glEnableVertexArrayAttrib(_vao, 1);
    glVertexArrayAttribFormat(_vao, 1, 4, GL_FLOAT, GL_FALSE, offsetof(GPUPoint, faceW));
    glVertexArrayAttribBinding(_vao, 1, 0);

    // Location 2: Face Features B (pupil, brow, smile, mouthW)
    glEnableVertexArrayAttrib(_vao, 2);
    glVertexArrayAttribFormat(_vao, 2, 4, GL_FLOAT, GL_FALSE, offsetof(GPUPoint, pupil));
    glVertexArrayAttribBinding(_vao, 2, 0);

    // Location 3: Face Features C (nose, colorVal)
    glEnableVertexArrayAttrib(_vao, 3);
    glVertexArrayAttribFormat(_vao, 3, 2, GL_FLOAT, GL_FALSE, offsetof(GPUPoint, nose));
    glVertexArrayAttribBinding(_vao, 3, 0);
}

void RenderableChernoffFaces::deinitializeGL() {
    glDeleteVertexArrays(1, &_vao);
    glDeleteBuffers(1, &_vbo);

    BaseModule::ProgramObjectManager.release(
        "ChernoffFacesProgram",
        [](opengl::ProgramObject* p) {
            global::renderEngine->removeRenderProgram(p);
        }
    );
    _program = nullptr;
}

void RenderableChernoffFaces::update(const UpdateData&) {
    if (_dataDirty) {
        loadCsvData(_csvFile);
    }
    if (_bufferDirty && !_points.empty()) {
        createBufferObjects();
    }
}

void RenderableChernoffFaces::loadCsvData(const std::filesystem::path& filepath) {
    std::ifstream file(resolved);
    if (!file.is_open()) {
        LERROR(std::format("Failed to open CSV file: {}", resolved.string()));
        _dataDirty = false;
        return;
    }

    _points.clear();
    _csvHeaderNames.clear();

    std::string line;
    if (!std::getline(file, line)) {
        _dataDirty = false;
        return;
    }

    std::stringstream ss(line);
    std::string cell;
    while (std::getline(ss, cell, ',')) {
        std::erase_if(cell, [](unsigned char c) { return std::isspace(c); });
        _csvHeaderNames.push_back(cell);
    }

    auto populateProp = [this](FeatureMapping& m) {
        m.property.clearOptions();
        m.property.addOption(-1, "None (Default 0.5)");
        int targetIdx = -1;

        for (int i = 0; i < static_cast<int>(_csvHeaderNames.size()); i++) {
            m.property.addOption(i, _csvHeaderNames[i]);
            if (_csvHeaderNames[i] == m.initialColumnName) {
                targetIdx = i;
            }
        }
        m.property = targetIdx;
        m.activeColumnIndex = targetIdx;
    };

    populateProp(_mapFaceWidth);
    populateProp(_mapFaceHeight);
    populateProp(_mapEyeSize);
    populateProp(_mapEyeSlant);
    populateProp(_mapPupilSize);
    populateProp(_mapBrowAngle);
    populateProp(_mapMouthSmile);
    populateProp(_mapMouthWidth);
    populateProp(_mapNoseSize);
    populateProp(_mapColorParameter);

    const auto itX = std::ranges::find(_csvHeaderNames, "X");
    const auto itY = std::ranges::find(_csvHeaderNames, "Y");
    const auto itZ = std::ranges::find(_csvHeaderNames, "Z");

    if (itX == _csvHeaderNames.end() || itY == _csvHeaderNames.end() ||
        itZ == _csvHeaderNames.end())
    {
        LERROR("CSV file must contain 'X', 'Y', and 'Z' coordinate columns");
        _dataDirty = false;
        return;
    }

    const size_t xIdx = static_cast<size_t>(std::distance(_csvHeaderNames.begin(), itX));
    const size_t yIdx = static_cast<size_t>(std::distance(_csvHeaderNames.begin(), itY));
    const size_t zIdx = static_cast<size_t>(std::distance(_csvHeaderNames.begin(), itZ));

    std::vector<float> mins(_csvHeaderNames.size(), std::numeric_limits<float>::max());
    std::vector<float> maxs(_csvHeaderNames.size(), std::numeric_limits<float>::lowest());
    std::vector<std::vector<float>> rawRows;

    while (std::getline(file, line)) {
        if (line.empty()) {
            continue;
        }
        std::stringstream lineStream(line);
        std::vector<float> row;
        while (std::getline(lineStream, cell, ',')) {
            try {
                row.push_back(std::stof(cell));
            }
            catch (...) {
                row.push_back(0.f);
            }
        }
        if (row.size() == _csvHeaderNames.size()) {
            rawRows.push_back(row);
            for (size_t i = 0; i < row.size(); ++i) {
                mins[i] = std::min(mins[i], row[i]);
                maxs[i] = std::max(maxs[i], row[i]);
            }
        }
    }

    _points.reserve(rawRows.size());
    for (const std::vector<float>& row : rawRows) {
        PointData pt;
        pt.position = glm::vec3(row[xIdx], row[yIdx], row[zIdx]);
        pt.features.reserve(row.size());
        for (size_t i = 0; i < row.size(); i++) {
            const float range = maxs[i] - mins[i];
            pt.features[i] = (range > 1e-5f) ? (row[i] - mins[i]) / range : 0.5f;
        }
        _points.push_back(std::move(pt));
    }

    LINFO(std::format("Loaded {} points from {}", _points.size(), resolved.string()));
    _dataDirty = false;
    _bufferDirty = true;
}

void RenderableChernoffFaces::createBufferObjects() {
    std::vector<GPUPoint> gpuData;
    gpuData.reserve(_points.size());

    auto getVal = [](const PointData& pt, int idx) -> float {
        return (idx >= 0 && idx < static_cast<int>(pt.features.size()))
            ? pt.features[idx]
            : 0.5f;
    };

    for (const PointData& pt : _points) {
        gpuData.push_back(GPUPoint{
            .pos = pt.position,
            .faceW = getVal(pt, _mapFaceWidth.activeColumnIndex),
            .faceH = getVal(pt, _mapFaceHeight.activeColumnIndex),
            .eyeSize = getVal(pt, _mapEyeSize.activeColumnIndex),
            .eyeSlant = getVal(pt, _mapEyeSlant.activeColumnIndex),
            .pupil = getVal(pt, _mapPupilSize.activeColumnIndex),
            .brow = getVal(pt, _mapBrowAngle.activeColumnIndex),
            .smile = getVal(pt, _mapMouthSmile.activeColumnIndex),
            .mouthW = getVal(pt, _mapMouthWidth.activeColumnIndex),
            .nose = getVal(pt, _mapNoseSize.activeColumnIndex),
            .colorVal = getVal(pt, _mapColorParameter.activeColumnIndex)
        });
    }

    glNamedBufferData(
        _vbo,
        gpuData.size() * sizeof(GPUPoint),
        gpuData.data(),
        GL_STATIC_DRAW
    );

    _bufferDirty = false;
}

void RenderableChernoffFaces::render(const RenderData& data, RendererTasks&) {
    if (_points.empty() || !_program) {
        return;
    }

    _program->activate();

    const glm::dmat4 modelViewTransform = calcModelViewTransform(data);
    _program->setUniform("modelViewTransform", glm::mat4(modelViewTransform));
    _program->setUniform("projectionTransform", data.camera.projectionMatrix());
    _program->setUniform("baseSize", _baseSize);
    _program->setUniform("scaleExponent", _faceScaleExponent);
    _program->setUniform("opacity", opacity());

    glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
    glEnablei(GL_BLEND, 0);

    glBindVertexArray(_vao);
    glDrawArrays(GL_POINTS, 0, static_cast<GLsizei>(_points.size()));
    glBindVertexArray(0);

    _program->deactivate();

    global::renderEngine->openglStateCache().resetBlendState();
}

} // namespace openspace
