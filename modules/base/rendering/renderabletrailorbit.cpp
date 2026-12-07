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

#include <modules/base/rendering/renderabletrailorbit.h>

#include <openspace/documentation/documentation.h>
#include <openspace/misc/dictionary.h>
#include <openspace/scene/translation.h>
#include <openspace/util/timeconstants.h>
#include <openspace/util/updatestructures.h>
#include <openspace/util/time.h>
#include <algorithm>
#include <chrono>
#include <cmath>
#include <cstdint>
#include <cstdlib>
#include <numeric>

namespace {
    using namespace openspace;

    constexpr double Epsilon = 1e-7;

    constexpr DoublePropertyInfo PeriodInfo = {
        .identifier = "Period",
        .name = "Period (in days)",
        .description = "The objects period, i.e. the length of its orbit around the "
            "parent object given in (Earth) days. In the case of Earth, this would be a "
            "sidereal year (=365.242 days). If this values is specified as multiples of "
            "the period, it is possible to show the effects of precession.",
        .visibility = Visibility::User,
        .defaults = {
            .value = 0.0,
            .minMax = { 0.0, 250.0 * 365.25 }  // 250 years should be enough I guess
        }
    };

    constexpr IntPropertyInfo ResolutionInfo = {
        .identifier = "Resolution",
        .name = "Number of samples along the orbit",
        .description = "The number of samples along the orbit. This determines the "
            "resolution of the trail; the tradeoff being that a higher resolution is "
            "able to resolve more detail, but will take more resources while rendering, "
            "too. The higher, the smoother the trail, but also more memory will be used.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 10000,
            .minMax = { 1, 1000000 }
        }
    };

    struct [[codegen::Dictionary(RenderableTrailOrbit)]] Parameters {
        double period [[codegen::Info(PeriodInfo), codegen::greater(0.0)]];

        int resolution [[codegen::Info(ResolutionInfo), codegen::greater(1)]];
    };
} // namespace
#include "renderabletrailorbit_codegen.cpp"

namespace openspace {

// This class is using a VBO ring buffer + a constantly updated point as follows:
// Structure of the array with a _resolution of 16. FF denotes the floating position that
// is updated every frame:
//  ---------------------------------------------------------------------------------
//  | FF |    |    |    |    |    |    |    |    |    |    |    |    |    |    |    |
//  ---------------------------------------------------------------------------------
//    0     1    2    3    4    5    6    7    8    9   10   11   12   13   14   15
//                    <------ newer in time                                    oldest
//
// In the beginning the floating value starts at 0; this means that array element 0 is
// updated and uploaded to the GPU at every frame. The FF+1 element is the newest fixed
// location and FF-1 element is the oldest fixed location (including wrapping around the
// array) with the times of _lastPointTime and _firstPointTime.
//
// If the time progresses forwards and abs(time - _lastPointTime) becomes big enough, the
// oldest point is removed and a new fixed location is added. In the ring buffer this
// would be represented as:
//  ---------------------------------------------------------------------------------
//  |    |    |    |    |    |    |    |    |    |    |    |    |    |    |    | FF |
//  ---------------------------------------------------------------------------------
//    0     1    2    3    4    5    6    7    8    9   10   11   12   13   14   15
//                    <------ newer in time                              oldest
//
// Thus making the floating point traverse backwards through the array and element 0 being
// the newest fixed point. If the time processes backwards, the floating point moves
// towards the upper areas of the array instead.
// In both cases, only the values that have been changed will be uploaded to the GPU.
//
// For the rendering, this is achieved by using an index buffer that is twice the size of
// the vertex buffer containing identical two sequences indexing the vertex array.
// In an example of size 8:
// ---------------------------------------------------------------------------------------
// |0|1|2|3|4|5|6|7|8|9|10|11|12|13|14|15| 0| 1| 2| 3| 4| 5| 6| 7| 8|9|10|11|12|13|14|15|
// ---------------------------------------------------------------------------------------
//  0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31
//
// The rendering step needs to know only the offset into the array (denoted by FF as the
// floating position above) and use the index array from the position. Since the indices
// in this array wrap around, so will the rendering of the vertices. Example:
// FF := 10
// Rendering 16 elements will 'generate' the index buffer:
// 10 11 12 13 14 15 00 01 02 03 04 05 06 07 08 09
//
// NB: This method was implemented without a ring buffer before by manually shifting the
// items in memory as was shown to be much slower than the current system         ---abock

Documentation RenderableTrailOrbit::Documentation() {
    return codegen::doc<Parameters>(
        "base_renderable_trailorbit",
        RenderableTrail::Documentation()
    );
}

RenderableTrailOrbit::RenderableTrailOrbit(const Dictionary& dictionary)
    : RenderableTrail(dictionary)
    , _period(PeriodInfo)
    , _resolution(ResolutionInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    // Period is in days
    _period = p.period;
    _period.onChange([this]() { _needsFullSweep = true; });
    _period.setExponent(3.f);
    addProperty(_period);

    _resolution = p.resolution;
    _resolution.onChange([this]() { _needsFullSweep = true; });
    _resolution.setExponent(3.5f);
    addProperty(_resolution);

    // We store the vertices with (excluding the wrapping) descending temporal order
    _renderInformation.sorting = RenderInformation::VertexSorting::NewestFirst;
}

void RenderableTrailOrbit::initializeGL() {
    RenderableTrail::initializeGL();

    createBuffers();

    // Create the index buffer used for the vertex (ring) buffer and attach it
    glCreateBuffers(1, &_renderInformation._ibo);
    glVertexArrayElementBuffer(
        _renderInformation._vao,
        _renderInformation._ibo
    );
}

void RenderableTrailOrbit::deinitializeGL() {
    deleteBuffers();

    RenderableTrail::deinitializeGL();
}

void RenderableTrailOrbit::update(const UpdateData& data) {
    const double time = data.time.j2000Seconds();

    // When time stands still (at the iron hill), we don't need to perform any work
    if (!_needsFullSweep && std::abs(time - _previousTime) < Epsilon) {
        return;
    }
    _previousTime = time;

    // Bring the trail to the current time. This changes the vertices and stores which
    // chunks were changed, unless the entire trail was swept, which also uploads it
    if (_needsFullSweep) {
        fullSweep(time);
    }
    else {
        advanceTo(time);
    }

    // The floating position is rendered from a uniform instead of from the vertex buffer
    _headVertex = _renderInformation.first;
    _headPosition = translationPosition(Time(time));

    // Upload the parts of the array that changed
    for (const int chunk : _dirtyChunks) {
        uploadChunk(chunk);
    }
    _dirtyChunks.clear();
}

void RenderableTrailOrbit::writeVertex(int slot, const glm::dvec3& position) {
    _positions[slot] = position;
    const int chunk = slot / ChunkSize;
    if (chunk != _recentChunk) {
        rebaseChunk(chunk, position);
        _recentChunk = chunk;
    }
    else {
        _vertexArray[slot] = glm::vec3(position - _anchors[chunk]);
    }

    // Consecutive writes are mostly to the same chunk, so this avoids most duplicates
    if (_dirtyChunks.empty() || _dirtyChunks.back() != chunk) {
        _dirtyChunks.push_back(chunk);
    }
}

void RenderableTrailOrbit::advanceTo(double time) {
    // How much time has passed since the last permanent point
    const double delta = time - _lastPointTime;

    // If time is at the newest permanent point, delta should be 0. But due to rounding
    // issues it can end up slightly below 0, which would be rounded down to -1 below and
    // drop a point even though the trail doesn't need to change
    if (std::abs(delta) < Epsilon) {
        return;
    }

    const double periodSeconds = _period * timeconstants::SecondsPerDay;
    const double secondsPerPoint = periodSeconds / (_resolution - 1);

    // The number of new points. They are added at the newest end if time has moved
    // forward and at the oldest end if it has moved backward (negative). A new permanent
    // point is only added if enough (> secondsPerPoint) time has passed since the last
    // permanent point
    const long long nNewPoints = static_cast<long long>(
        floor(delta / secondsPerPoint)
    );

    // If we would need to generate more new points than there are total points in the
    // array, it is faster to regenerate the entire array
    if (std::abs(nNewPoints) >= static_cast<long long>(_resolution)) {
        fullSweep(time);
        return;
    }

    // Casting to int is fine since we know that the number of new points is smaller than
    // the resolution
    if (nNewPoints > 0) {
        stepForward(static_cast<int>(nNewPoints), secondsPerPoint);
    }
    else if (nNewPoints < 0) {
        stepBackward(static_cast<int>(-nNewPoints), secondsPerPoint);
    }
}

void RenderableTrailOrbit::stepForward(int nSteps, double secondsPerPoint) {
    for (int i = 1; i <= nSteps; i++) {
        // Get the new permanent point and write it into the (previously) floating
        // location
        writeVertex(
            _renderInformation.first,
            translationPosition(Time(_lastPointTime + i * secondsPerPoint))
        );

        // The oldest point is dropped and its location, which is the one before the
        // floating location, is used as the new floating location. Loop around if
        // necessary
        _renderInformation.first =
            (_renderInformation.first + _renderInformation.count - 1) %
            _renderInformation.count;
    }

    // The previously newest permanent point has moved nSteps steps into the future, and
    // so has the previously oldest permanent point
    _lastPointTime += nSteps * secondsPerPoint;
    _firstPointTime += nSteps * secondsPerPoint;
}

void RenderableTrailOrbit::stepBackward(int nSteps, double secondsPerPoint) {
    for (int i = 1; i <= nSteps; i++) {
        // Get the new permanent point and write it into the (previously) floating
        // location
        writeVertex(
            _renderInformation.first,
            translationPosition(Time(_firstPointTime - i * secondsPerPoint))
        );

        // The newest point is dropped and its location, which is the one after the
        // floating location, is used as the new floating location. Loop around if
        // necessary
        _renderInformation.first =
            (_renderInformation.first + 1) % _renderInformation.count;
    }

    // The previously oldest permanent point has become nSteps steps older, and so has
    // the previously newest permanent point
    _firstPointTime -= nSteps * secondsPerPoint;
    _lastPointTime -= nSteps * secondsPerPoint;
}

void RenderableTrailOrbit::fullSweep(double time) {
    // Reserve the space for the positions. The vertices are created below
    _positions.resize(_resolution);

    // The index buffer stays constant until we change the size of the array
    if (_indexArray.size() != 2 * static_cast<size_t>(_resolution.value())) {
        // Create the index buffer and fill it with two ranges for [0, _resolution)
        _indexArray.clear();
        _indexArray.resize(_resolution * 2);
        std::iota(_indexArray.begin(), _indexArray.begin() + _resolution, 0);
        std::iota(_indexArray.begin() + _resolution, _indexArray.end(), 0);

        glNamedBufferData(
            _renderInformation._ibo,
            _indexArray.size() * sizeof(unsigned int),
            _indexArray.data(),
            GL_STATIC_DRAW
        );
    }

    using namespace std::chrono;
    const double periodSeconds = _period * duration_cast<seconds>(hours(24)).count();
    const double secondsPerPoint = periodSeconds / (_resolution - 1);

    _lastPointTime = time;

    for (int i = 0; i < _resolution; i++) {
        _positions[i] = translationPosition(Time(time));

        time -= secondsPerPoint;
    }

    rebaseAllChunks();
    // The newest points are in the first chunk, whose anchor is close to them
    _recentChunk = 0;

    _renderInformation.first = 0;
    _renderInformation.count = _resolution;

    _firstPointTime = time + secondsPerPoint;

    updateBoundingSphere();

    uploadAll(GL_STREAM_DRAW);
    _dirtyChunks.clear();
    _needsFullSweep = false;
}

} // namespace openspace
