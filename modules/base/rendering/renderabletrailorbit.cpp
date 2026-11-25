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

    constexpr BoolPropertyInfo ForceFullOrbitTrailInfo = {
        .identifier = "ForceFullOrbitTrail",
        .name = "Force full orbit trail",
        .description = "Forces the trail to always have a visible length of one orbit. "
            "If the time from the start date of the trail and the current time in "
            "OpenSpace is less than one period (full rotation), then the trail will "
            "extends into the future compared to the current OpenSpace time. If the "
            "current time in OpenSpace has passed the end date, the last full period of "
            "the trail will be shown. Only works if there exist a Start Time and End "
            "Time for the orbit data.",
        .visibility = Visibility::User,
        .defaults = {
            .value = false
        }
    };

    constexpr BoolPropertyInfo LimitToTimeRangeInfo = {
        .identifier = "LimitToTimeRange",
        .name = "Limit to time range",
        .description = "Only forces full trail orbit trail between start time and one "
            "orbital period after the end time.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = true
        }
    };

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
        std::optional<bool> forceFullOrbitTrail
            [[codegen::Info(ForceFullOrbitTrailInfo)]];

        std::optional<bool> limitToTimeRange [[codegen::Info(LimitToTimeRangeInfo)]];

        std::optional<std::string> startTime
            [[codegen::Info(RenderableTrail::StartTimeInfo),
            codegen::annotation("A valid date in ISO 8601 format")]];

        std::optional<std::string> endTime
            [[codegen::Info(RenderableTrail::EndTimeInfo),
            codegen::annotation("A valid date in ISO 8601 format")]];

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
    , _forceFullOrbitTrail(ForceFullOrbitTrailInfo)
    , _limitToTimeRange(LimitToTimeRangeInfo)
    , _period(PeriodInfo)
    , _resolution(ResolutionInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    _forceFullOrbitTrail = p.forceFullOrbitTrail.value_or(_forceFullOrbitTrail);
    _forceFullOrbitTrail.onChange([this]() { _needsFullSweep = true; });
    addProperty(_forceFullOrbitTrail);

    _limitToTimeRange = p.limitToTimeRange.value_or(_limitToTimeRange);
    _limitToTimeRange.onChange([this]() { _needsFullSweep = true; });
    addProperty(_limitToTimeRange);

    // Start time in ISO 8601 format
    _startTime = p.startTime.value_or(_startTime);
    addProperty(_startTime);

    // End time in ISO 8601 format
    _endTime = p.endTime.value_or(_endTime);
    addProperty(_endTime);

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

    // Overview:
    //   1. Update trails
    //   2. Update floating position
    //   3. Upload the parts of the array that changed

    // 1
    updateTrails(time); 

    // 2
    // The floating position is rendered from a uniform instead of from the vertex buffer
    if (trailPhase(time) == PhaseType::Normal) {
        _headVertex = _renderInformation.first;
        _headPosition = translationPosition(data.time);
    }
    else {
        _headVertex = -1;
    }

    // 3
    if (_needsFullUpload) {
        // All of the values have been invalidated, so we need to upload the entire array
        uploadAll(GL_STREAM_DRAW);

        if (_indexBufferDirty) {
            // We only need to upload the index buffer if it has been invalidated by
            // changing the number of values we want to represent
            glNamedBufferData(
                _renderInformation._ibo,
                _indexArray.size() * sizeof(unsigned int),
                _indexArray.data(),
                GL_STATIC_DRAW
            );
            _indexBufferDirty = false;
        }
        _needsFullUpload = false;
    }
    else {
        for (const int chunk : _dirtyChunks) {
            uploadChunk(chunk);
        }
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

RenderableTrailOrbit::PhaseType RenderableTrailOrbit::trailPhase(double time) {
    // The phases need both dates
    const bool missingDates = _startTime.value().empty() || _endTime.value().empty();
    if (!_forceFullOrbitTrail || missingDates) {
        return PhaseType::Normal;
    }

    const double startTime = _startJ2000;
    const double endTime = _endJ2000;
    const double periodSeconds = _period * timeconstants::SecondsPerDay;
    PhaseType phase = PhaseType::Normal;

    if (time < startTime) {
        phase = PhaseType::Pre;
    }
    else if (time < startTime + periodSeconds) {
        phase = PhaseType::Beginning;
    }
    else if (time > endTime + periodSeconds) {
        phase = PhaseType::Post;
    }
    else if (time > endTime) {
        phase = PhaseType::Ending;
    }

    if (_limitToTimeRange && (phase == PhaseType::Pre || phase == PhaseType::Post)) {
        phase = PhaseType::Normal;
    }

    return phase;
}

void RenderableTrailOrbit::updateTrails(double time) {
    if (_needsFullSweep) {
        fullSweep(time);
        _previousPhase = trailPhase(time);
        return;
    }

    const PhaseType currentPhase = trailPhase(time);
    if (currentPhase != PhaseType::Normal) {
        // _forceFullOrbitTrail = true and PhaseType is Pre, Beginning, Ending or Post.
        // The trail doesn't move, so it only changes when entering the phase
        if (_previousPhase != currentPhase) {
            fullSweep(time);
        }
        _previousPhase = currentPhase;
        return;
    }
    _previousPhase = currentPhase;

    const double periodSeconds = _period * timeconstants::SecondsPerDay;
    const double secondsPerPoint = periodSeconds / (_resolution - 1);

    // How much time has passed since the last permanent point
    const double delta = time - _lastPointTime;

    // We'd like to test for equality with 0 here, but due to rounding issues, we won't
    // get there. If this check is not here, we will trigger the positive or negative
    // branch below even though we don't have to
    //
    // This might become a bigger issue if we are starting to look at very short time
    // intervals
    if (std::abs(delta) < Epsilon) {
        return;
    }

    if (delta > 0.0) {
        // See how many new points needs to be generated and check if we require
        // fullsweep or not. A new permanent point is only dropped if enough (>
        // secondsPerPoint) time has passed since the last permanent point
        const bool needsFullSweep =
            static_cast<long long>(floor(delta / secondsPerPoint))
            >= static_cast<long long>(_resolution);

        // If we would need to generate more new points than there are total points in
        // the array, it is faster to regenerate the entire array
        if (needsFullSweep) {
            fullSweep(time);
            return;
        }

        // Casting to int here is fine since needsFullSweep is false, thus the number
        // of new points fits within an integer
        const int nNewPoints = static_cast<int>(floor(delta / secondsPerPoint));

        for (int i = 0; i < nNewPoints; i++) {
            _lastPointTime += secondsPerPoint;

            // Get the new permanent point and write it into the (previously) floating
            // location
            writeVertex(
                _renderInformation.first,
                translationPosition(Time(_lastPointTime))
            );

            // Move the current pointer back one step to be used as the new floating
            // location
            --_renderInformation.first;
            // And loop around if necessary
            if (_renderInformation.first < 0) {
                _renderInformation.first += _renderInformation.count;
            }
        }

        // The previously oldest permanent point has been moved nNewPoints steps into
        // the future
        _firstPointTime += nNewPoints * secondsPerPoint;
    }
    else {
        // See how many new points needs to be generated and check if we require
        // fullsweep or not. Delta is negative, so we need to invert the ratio
        const bool needsFullSweep =
            std::abs(static_cast<long long>(floor(delta / secondsPerPoint)))
            >= static_cast<long long>(_resolution);

        // If we would need to generate more new points than there are total points in
        // the array, it is faster to regenerate the entire array
        if (needsFullSweep) {
            fullSweep(time);
            return;
        }

        // Casting to int here is fine since needsFullSweep is false, thus the number
        // of new points fits within an integer
        const int nNewPoints =
            std::abs(static_cast<int>(floor(delta / secondsPerPoint)));

        for (int i = 0; i < nNewPoints; i++) {
            _firstPointTime -= secondsPerPoint;

            // Get the new permanent point and write it into the (previously)
            // floating location
            writeVertex(
                _renderInformation.first,
                translationPosition(Time(_firstPointTime))
            );

            // if we are on the upper bounds of the array, we start at 0
            if (_renderInformation.first == _renderInformation.count - 1) {
                // If it is at the beginning, set it to the end first
                _renderInformation.first = 0;
            }
            else {
                // Move the current pointer forwards one step to be used as the new
                // floating
                _renderInformation.first++;
            }
        }

        // The previously youngest point has become nNewPoints steps older
        _lastPointTime -= nNewPoints * secondsPerPoint;
    }
}

void RenderableTrailOrbit::fullSweep(double time) {
    updateTimeRange();

    // Reserve the space for the positions. The vertices are created below
    _positions.resize(_resolution);

    // The index buffer stays constant until we change the size of the array
    if (_indexArray.size() != 2 * static_cast<size_t>(_resolution.value())) {
        // Create the index buffer and fill it with two ranges for [0, _resolution)
        _indexArray.clear();
        _indexArray.resize(_resolution * 2);
        std::iota(_indexArray.begin(), _indexArray.begin() + _resolution, 0);
        std::iota(_indexArray.begin() + _resolution, _indexArray.end(), 0);
        _indexBufferDirty = true;
    }

    using namespace std::chrono;
    const double periodSeconds = _period * duration_cast<seconds>(hours(24)).count();
    const double secondsPerPoint = periodSeconds / (_resolution - 1);

    const PhaseType phase = trailPhase(time);

    if ((phase == PhaseType::Beginning) || (phase == PhaseType::Pre)) {
        time = _startJ2000 + periodSeconds;
    }
    else if ((phase == PhaseType::Ending) || (phase == PhaseType::Post)) {
        time = _endJ2000;
    }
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

    _dirtyChunks.clear();
    _needsFullUpload = true;
    _needsFullSweep = false;
}

} // namespace openspace
