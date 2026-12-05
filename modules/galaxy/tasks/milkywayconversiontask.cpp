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

#include <modules/galaxy/tasks/milkywayconversiontask.h>

#include <modules/volume/rawvolumewriter.h>
#include <modules/volume/textureslicevolumereader.h>
#include <modules/volume/volumesampler.h>
#include <openspace/documentation/documentation.h>
#include <openspace/misc/dictionary.h>
#include <format>
#include <vector>

namespace {
    struct [[codegen::Dictionary(MilkywayConversionTask)]] Parameters {
        std::string inFilenamePrefix;
        std::string inFilenameSuffix;
        int inFirstIndex;
        int inNSlices;
        std::string outFilename;
        glm::ivec3 outDimensions;
    };
} // namespace
#include "milkywayconversiontask_codegen.cpp"

namespace openspace {

Documentation MilkywayConversionTask::Documentation() {
    return codegen::doc<Parameters>(
        "galaxy_task_milkywayconversion",
        Task::Documentation()
    );
}

MilkywayConversionTask::MilkywayConversionTask(const Dictionary& dictionary) {
    const Parameters p = codegen::bake<Parameters>(dictionary);
    _inFilenamePrefix = p.inFilenamePrefix;
    _inFilenameSuffix = p.inFilenameSuffix;
    _inFirstIndex = p.inFirstIndex;
    _inNSlices = p.inNSlices;
    _outFilename = p.outFilename;
    _outDimensions = p.outDimensions;
}

std::string MilkywayConversionTask::description() {
    return std::string();
}

void MilkywayConversionTask::perform(const Task::ProgressCallback& onProgress) {
    std::vector<std::string> filenames;
    for (size_t i = 0; i < _inNSlices; i++) {
        filenames.push_back(
            std::format("{}{}{}", _inFilenamePrefix, i + _inFirstIndex, _inFilenameSuffix)
        );
    }

    TextureSliceVolumeReader<glm::tvec4<GLfloat>> sliceReader =
        TextureSliceVolumeReader<glm::tvec4<GLfloat>>(filenames, _inNSlices, 10);
    sliceReader.initialize();

    RawVolumeWriter<glm::tvec4<GLfloat>> rawWriter =
        RawVolumeWriter<glm::tvec4<GLfloat>>(_outFilename);
    rawWriter.setDimensions(_outDimensions);

    const glm::vec3 resolutionRatio = static_cast<glm::vec3>(sliceReader.dimensions()) /
                                      static_cast<glm::vec3>(rawWriter.dimensions());

    const VolumeSampler<TextureSliceVolumeReader<glm::tvec4<GLfloat>>> sampler =
        VolumeSampler<TextureSliceVolumeReader<glm::tvec4<GLfloat>>>(
            &sliceReader,
            resolutionRatio
        );
    auto sampleFunction = [resolutionRatio, sampler](const glm::ivec3& outCoord) {
        const glm::vec3 inCoord =
            ((glm::vec3(outCoord) + glm::vec3(0.5f)) * resolutionRatio) - glm::vec3(0.5f);
        const glm::tvec4<GLfloat> value = sampler.sample(inCoord);
        return value;
    };

    rawWriter.write(sampleFunction, onProgress);
}

} // namespace openspace
