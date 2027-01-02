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

#ifndef __OPENSPACE_MODULE_BASE___RENDERABLECHERNOFFFACES___H__
#define __OPENSPACE_MODULE_BASE___RENDERABLECHERNOFFFACES___H__

#include <openspace/rendering/renderable.h>

#include <openspace/opengl/gl.h>
#include <openspace/properties/misc/optionproperty.h>
#include <openspace/properties/misc/stringproperty.h>
#include <openspace/properties/scalar/floatproperty.h>
#include <string>
#include <vector>

namespace openspace {

class RenderableChernoffFaces : public Renderable {
public:
    explicit RenderableChernoffFaces(const Dictionary& dictionary);
    ~RenderableChernoffFaces() override = default;

    void initializeGL() override;
    void deinitializeGL() override;

    void render(const RenderData& data, RendererTasks& rendererTask) override;
    void update(const UpdateData& data) override;

    static openspace::Documentation Documentation();

private:
    struct PointData {
        glm::vec3 position = glm::vec3(0.f);
        std::vector<float> features;
    };

    struct FeatureMapping {
        OptionProperty property;
        int activeColumnIndex = -1;
        std::string initialColumnName;
    };

    void loadCsvData(const std::string& filepath);
    void createBufferObjects();

    StringProperty _csvFile;
    FloatProperty _baseSize;
    FloatProperty _faceScaleExponent;

    FeatureMapping _mapFaceWidth;
    FeatureMapping _mapFaceHeight;
    FeatureMapping _mapEyeSize;
    FeatureMapping _mapEyeSlant;
    FeatureMapping _mapPupilSize;
    FeatureMapping _mapBrowAngle;
    FeatureMapping _mapMouthSmile;
    FeatureMapping _mapMouthWidth;
    FeatureMapping _mapNoseSize;
    FeatureMapping _mapColorParameter;

    opengl::ProgramObject* _program = nullptr;
    GLuint _vao = 0;
    GLuint _vbo = 0;

    std::vector<std::string> _csvHeaderNames;
    std::vector<PointData> _points;
    bool _dataDirty = true;
    bool _bufferDirty = true;
};

} // namespace openspace

#endif // __OPENSPACE_MODULE_BASE___RENDERABLECHERNOFFFACES___H__