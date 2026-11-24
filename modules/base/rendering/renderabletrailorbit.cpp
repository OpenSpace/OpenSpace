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
#include <limits>
#include <numeric>

namespace {
    using namespace openspace;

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

    constexpr StringPropertyInfo StartTimeInfo = {
        .identifier = "StartTime",
        .name = "Start Time",
        .description = "The start time for the range of this orbit. The date must be in "
            "ISO 8601.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr StringPropertyInfo EndTimeInfo = {
        .identifier = "EndTime",
        .name = "End Time",
        .description = "The end time for the range of this orbit. The date must be in "
            "ISO 8601.",
        .visibility = Visibility::AdvancedUser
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

        std::optional<std::string> startTime [[codegen::Info(StartTimeInfo),
            codegen::annotation("A valid date in ISO 8601 format")]];

        std::optional<std::string> endTime [[codegen::Info(EndTimeInfo),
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
    , _startTime(StartTimeInfo)
    , _endTime(EndTimeInfo)
    , _period(PeriodInfo)
    , _resolution(ResolutionInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    _translation->onParameterChange([this]() { _needsFullSweep = true; });

    _forceFullOrbitTrail = p.forceFullOrbitTrail.value_or(_forceFullOrbitTrail);
    _forceFullOrbitTrail.onChange([&]() {
        _needsFullSweep = true;
        _indexBufferDirty = true;
    });
    addProperty(_forceFullOrbitTrail);

    _limitToTimeRange = p.limitToTimeRange.value_or(_limitToTimeRange);
    _limitToTimeRange.onChange([&]() {
        _needsFullSweep = true;
        _indexBufferDirty = true;
    });
    addProperty(_limitToTimeRange);

    // Start time in ISO 8601 format
    _startTime = p.startTime.value_or(_startTime);
    _startTime.onChange([&]() {
        _needsFullSweep = true;
        _indexBufferDirty = true;
    });
    addProperty(_startTime);

    // End time in ISO 8601 format
    _endTime = p.endTime.value_or(_endTime);
    _endTime.onChange([&]() {
        _needsFullSweep = true;
        _indexBufferDirty = true;
    });
    addProperty(_endTime);

    // Period is in days
    _period = p.period;
    _period.onChange([&]() {
        _needsFullSweep = true;
        _indexBufferDirty = true;
    });
    _period.setExponent(3.f);
    addProperty(_period);

    _resolution = p.resolution;
    _resolution.onChange([&]() {
        _needsFullSweep = true;
        _indexBufferDirty = true;
    });
    _resolution.setExponent(3.5f);
    addProperty(_resolution);

    // We store the vertices with (excluding the wrapping) descending temporal order
    _primaryRenderInformation.sorting = RenderInformation::VertexSorting::NewestFirst;
    _primaryRenderInformation.chunkSize = ChunkSize;
}

void RenderableTrailOrbit::initializeGL() {
    RenderableTrail::initializeGL();

    glCreateBuffers(1, &_primaryRenderInformation._vbo);
    glCreateBuffers(1, &_primaryRenderInformation._ibo);
    glCreateBuffers(1, &_primaryRenderInformation._anchorBuffer);
    glCreateVertexArrays(1, &_primaryRenderInformation._vao);
    glVertexArrayVertexBuffer(
        _primaryRenderInformation._vao,
        0,
        _primaryRenderInformation._vbo,
        0,
        sizeof(TrailVBOLayout<float>)
    );
    glVertexArrayElementBuffer(
        _primaryRenderInformation._vao,
        _primaryRenderInformation._ibo
    );

    glEnableVertexArrayAttrib(_primaryRenderInformation._vao, 0);
    glVertexArrayAttribFormat(
        _primaryRenderInformation._vao,
        0,
        3,
        GL_FLOAT,
        GL_FALSE,
        0
    );
    glVertexArrayAttribBinding(_primaryRenderInformation._vao, 0, 0);
}

void RenderableTrailOrbit::deinitializeGL() {
    glDeleteVertexArrays(1, &_primaryRenderInformation._vao);
    glDeleteBuffers(1, &_primaryRenderInformation._vbo);
    glDeleteBuffers(1, &_primaryRenderInformation._ibo);
    glDeleteBuffers(1, &_primaryRenderInformation._anchorBuffer);

    RenderableTrail::deinitializeGL();
}

void RenderableTrailOrbit::update(const UpdateData& data) {
    // Overview:
    //   1. Update trails
    //   2. Update floating position
    //   3. Determine which parts of the array to upload and upload the data

    // 1
    // Update the trails; the report contains whether any of the other values has been
    // touched and if so, how many
    const UpdateReport report = updateTrails(data);
    _previousTime = data.time.j2000Seconds();

    // Do not do anything if no point needs to be updated
    if (!report.permanentPointsNeedUpdate && !report.floatingPointNeedsUpdate) {
        return;
    }

    // 2
    const PhaseType phase = trailPhase(data.time.j2000Seconds());
    if (phase == PhaseType::Normal) {
        // Write the current location into the floating position
        writeVertex(_primaryRenderInformation.first, translationPosition(data.time));
    }

    // 3
    if (!report.permanentPointsNeedUpdate) {
        if (report.floatingPointNeedsUpdate) {
            // If no other values have been touched, we only need to upload the floating
            // value
            glNamedBufferSubData(
                _primaryRenderInformation._vbo,
                _primaryRenderInformation.first * sizeof(TrailVBOLayout<float>),
                sizeof(TrailVBOLayout<float>),
                _vertexArray.data() + _primaryRenderInformation.first
            );
        }
    }
    else {
        // Otherwise we need to check how many values have been changed
        if (report.nUpdated == UpdateReport::All) {
            // If all of the values have been invalidated, we need to upload the entire
            // array
            glNamedBufferData(
                _primaryRenderInformation._vbo,
                _vertexArray.size() * sizeof(TrailVBOLayout<float>),
                _vertexArray.data(),
                GL_STREAM_DRAW
            );

            if (_indexBufferDirty) {
                // We only need to upload the index buffer if it has been invalidated by
                // changing the number of values we want to represent
                glNamedBufferData(
                    _primaryRenderInformation._ibo,
                    _indexArray.size() * sizeof(unsigned int),
                    _indexArray.data(),
                    GL_STATIC_DRAW
                );
                _indexBufferDirty = false;
            }

            glNamedBufferData(
                _primaryRenderInformation._anchorBuffer,
                _anchors.size() * sizeof(glm::dvec3),
                _anchors.data(),
                GL_STREAM_DRAW
            );
        }
        else {
            // The lambda expression that will upload parts of the array starting at begin
            // and containing length number of elements
            auto upload = [this](int begin, int length) {
                glNamedBufferSubData(
                    _primaryRenderInformation._vbo,
                    begin * sizeof(TrailVBOLayout<float>),
                    sizeof(TrailVBOLayout<float>) * length,
                    _vertexArray.data() + begin
                );
            };

            // Only update the changed ones
            // Since we are using a ring buffer, the number of updated needed might be
            // bigger than our current points, which means we have to split the upload
            // into two calls
            if (report.nUpdated > 0) {
                // deltaT is positive, so the pointer is moving backwards and update has
                // to happen towards the front

                // Starting index
                const int i = _primaryRenderInformation.first;
                // Number of values
                const int n = report.nUpdated + 1; // +1 for the floating position
                // Total size of the array
                const int s = _primaryRenderInformation.count;

                if (i + n <= s) {
                    // The current index is small enough to just use one upload call
                    upload(i, n);
                }
                else {
                    // The current index is too close to the wrap around part, so we need
                    // to split the upload into two parts:
                    // 1. from the current index to the end of the array
                    // 2. the rest starting from the beginning of the array
                    const int first = s - i;
                    const int second = n - first;
                    upload(i, first);  // 1
                    upload(0, second); // 2
                }
            }
            else {
                // `deltaT` is negative, so the pointer is moving forwards

                // The current index
                const int i = _primaryRenderInformation.first;
                // Number of values
                const int n = std::abs(report.nUpdated) + 1; // +1 for the floating pos
                // Total size of the array
                const int s = _primaryRenderInformation.count;

                if (i + 1 >= n) {
                    // The current index is big enough to fit everything into one call
                    upload(i+1 - n, n);
                }
                else {
                    // The current index is too close to the beginning of the array, so we
                    // need to split the upload into two parts:
                    //   1. From the beginning of the array to the current index
                    //   2. Filling the back of the array with the rest
                    const int b = n - (i + 1);
                    upload(0, i + 1); // 1
                    upload(s-b, b);   // 2
                }
            }
        }
    }

    // Rebasing a chunk changes all of its vertices and its anchor, also outside of the
    // ranges uploaded above. A full upload has already included them
    const bool hasUploadedAll =
        report.permanentPointsNeedUpdate && report.nUpdated == UpdateReport::All;
    if (!hasUploadedAll) {
        for (const int chunk : _dirtyChunks) {
            const int begin = chunk * ChunkSize;
            const int n = std::min(
                ChunkSize,
                static_cast<int>(_positions.size()) - begin
            );
            glNamedBufferSubData(
                _primaryRenderInformation._vbo,
                begin * sizeof(TrailVBOLayout<float>),
                sizeof(TrailVBOLayout<float>) * n,
                _vertexArray.data() + begin
            );
            glNamedBufferSubData(
                _primaryRenderInformation._anchorBuffer,
                chunk * sizeof(glm::dvec3),
                sizeof(glm::dvec3),
                &_anchors[chunk]
            );
        }
    }
    _dirtyChunks.clear();
}

void RenderableTrailOrbit::rebaseChunk(int chunk, const glm::dvec3& anchor) {
    _anchors[chunk] = anchor;
    const int begin = chunk * ChunkSize;
    const int end = std::min(begin + ChunkSize, static_cast<int>(_positions.size()));
    for (int i = begin; i < end; i++) {
        const glm::vec3 offset = glm::vec3(_positions[i] - anchor);
        _vertexArray[i] = { offset.x, offset.y, offset.z };
    }
}

void RenderableTrailOrbit::writeVertex(int slot, const glm::dvec3& position) {
    _positions[slot] = position;
    const int chunk = slot / ChunkSize;
    if (chunk != _recentChunk) {
        rebaseChunk(chunk, position);
        _recentChunk = chunk;
        _dirtyChunks.push_back(chunk);
    }
    else {
        const glm::vec3 offset = glm::vec3(position - _anchors[chunk]);
        _vertexArray[slot] = { offset.x, offset.y, offset.z };
    }
}

RenderableTrailOrbit::PhaseType RenderableTrailOrbit::trailPhase(double time) {
    const bool missingDates = _startTime.value().empty() || _endTime.value().empty();
    if (!_forceFullOrbitTrail || missingDates) {
        return PhaseType::Normal;
    }

    const double startTime = Time::convertTime(_startTime);
    const double endTime = Time::convertTime(_endTime);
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

RenderableTrailOrbit::UpdateReport RenderableTrailOrbit::updateTrails(
                                                                   const UpdateData& data)
{
    const double time = data.time.j2000Seconds();
    if (_needsFullSweep) {
        fullSweep(time);
        _previousPhase = trailPhase(time);
        return {
            .floatingPointNeedsUpdate = false,
            .permanentPointsNeedUpdate = true,
            .nUpdated = UpdateReport::All
         };
    }

    constexpr double Epsilon = 1e-7;
    // When time stands still (at the iron hill), we don't need to perform any work
    if (std::abs(time - _previousTime) < Epsilon) {
        return {
            .floatingPointNeedsUpdate = false,
            .permanentPointsNeedUpdate = false,
            .nUpdated = 0
        };
    }

    const double periodSeconds = _period * timeconstants::SecondsPerDay;
    const double secondsPerPoint = periodSeconds / (_resolution - 1);

    const PhaseType currentPhase = trailPhase(time);
    if (currentPhase == PhaseType::Normal) {
        _previousPhase = currentPhase;
        // How much time has passed since the last permanent point
        const double delta = time - _lastPointTime;

        // We'd like to test for equality with 0 here, but due to rounding issues, we
        // won't get there. If this check is not here, we will trigger the positive or
        // negative branch below even though we don't have to
        //
        // This might become a bigger issue if we are starting to look at very short time
        // intervals

        if (std::abs(delta) < Epsilon) {
            return {
                .floatingPointNeedsUpdate = false,
                .permanentPointsNeedUpdate = false,
                .nUpdated = 0
            };
        }

        if (delta > 0.0) {
            // Check whether we need to drop a new permanent point. This is only the case
            // if enough (> secondsPerPoint) time has passed since the last permanent
            // point
            if (std::abs(delta) < secondsPerPoint) {
                return {
                    .floatingPointNeedsUpdate = true,
                    .permanentPointsNeedUpdate = false,
                    .nUpdated = 0
                };
            }

            // See how many new points needs to be generated and check if we require
            // fullsweep or not
            const bool needsFullSweep =
                static_cast<long long>(floor(delta / secondsPerPoint))
                >= static_cast<long long>(_resolution);

            // If we would need to generate more new points than there are total points in
            // the array, it is faster to regenerate the entire array
            if (needsFullSweep) {
                fullSweep(time);
                return {
                    .floatingPointNeedsUpdate = false,
                    .permanentPointsNeedUpdate = true,
                    .nUpdated = UpdateReport::All
                };
            }

            // Casting to int here is fine since needsFullSweep is false, thus the number
            // of new points fits within an integer
            const int nNewPoints = static_cast<int>(floor(delta / secondsPerPoint));

            for (int i = 0; i < nNewPoints; i++) {
                _lastPointTime += secondsPerPoint;

                // Get the new permanent point and write it into the (previously) floating
                // location
                writeVertex(
                    _primaryRenderInformation.first,
                    translationPosition(Time(_lastPointTime))
                );

                // Move the current pointer back one step to be used as the new floating
                // location
                --_primaryRenderInformation.first;
                // And loop around if necessary
                if (_primaryRenderInformation.first < 0) {
                    _primaryRenderInformation.first += _primaryRenderInformation.count;
                }
            }

            // The previously oldest permanent point has been moved nNewPoints steps into
            // the future
            _firstPointTime += nNewPoints * secondsPerPoint;

            return {
                .floatingPointNeedsUpdate = false,
                .permanentPointsNeedUpdate = true,
                .nUpdated = nNewPoints
            };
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
                return {
                    .floatingPointNeedsUpdate = false,
                    .permanentPointsNeedUpdate = true,
                    .nUpdated = UpdateReport::All
                };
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
                    _primaryRenderInformation.first,
                    translationPosition(Time(_firstPointTime))
                );

                // if we are on the upper bounds of the array, we start at 0
                if (_primaryRenderInformation.first ==
                    _primaryRenderInformation.count - 1)
                {
                    // If it is at the beginning, set it to the end first
                    _primaryRenderInformation.first = 0;
                }
                else {
                    // Move the current pointer forwards one step to be used as the new
                    // floating
                    _primaryRenderInformation.first++;
                }
            }

            // The previously youngest point has become nNewPoints steps older
            _lastPointTime -= nNewPoints * secondsPerPoint;

            return {
                .floatingPointNeedsUpdate = false,
                .permanentPointsNeedUpdate = true,
                .nUpdated = -nNewPoints
            };
        }
    }
    else {
        // _forceFullOrbitTrail = true and PhaseType is Pre, Beginning, Ending or Post
        bool permanentPointsNeedUpdate = false;
        bool nUpdated = 0;
        if (_previousPhase != currentPhase) {
            fullSweep(time);
            permanentPointsNeedUpdate = true;
            nUpdated = UpdateReport::All;
        }

        _previousPhase = currentPhase;
        return {
            .floatingPointNeedsUpdate = false,
            .permanentPointsNeedUpdate = permanentPointsNeedUpdate,
            .nUpdated = nUpdated
        };
    }
}

void RenderableTrailOrbit::fullSweep(double time) {
    // Reserve the space for the vertices
    _vertexArray.clear();
    _vertexArray.resize(_resolution);
    _positions.resize(_resolution);
    _anchors.resize((_resolution + ChunkSize - 1) / ChunkSize);
    _dirtyChunks.clear();

    // The index buffer stays constant until we change the size of the array
    if (_indexBufferDirty) {
        // Create the index buffer and fill it with two ranges for [0, _resolution)
        _indexArray.clear();
        _indexArray.resize(_resolution * 2);
        std::iota(_indexArray.begin(), _indexArray.begin() + _resolution, 0);
        std::iota(_indexArray.begin() + _resolution, _indexArray.end(), 0);
    }

    using namespace std::chrono;
    const double periodSeconds = _period * duration_cast<seconds>(hours(24)).count();
    const double secondsPerPoint = periodSeconds / (_resolution - 1);

    const PhaseType phase = trailPhase(time);

    if ((phase == PhaseType::Beginning) || (phase == PhaseType::Pre)) {
        time = Time::convertTime(_startTime) + periodSeconds;
    }
    else if ((phase == PhaseType::Ending) || (phase == PhaseType::Post)) {
        time = Time::convertTime(_endTime);
    }
    _lastPointTime = time;


    for (int i = 0; i < _resolution; i++) {
        _positions[i] = translationPosition(Time(time));

        time -= secondsPerPoint;
    }

    // The mid-point of a chunk minimizes the largest offset inside of it
    for (int chunk = 0; chunk < static_cast<int>(_anchors.size()); chunk++) {
        const int mid = std::min(chunk * ChunkSize + ChunkSize / 2, _resolution - 1);
        rebaseChunk(chunk, _positions[mid]);
    }
    // The head starts in the first chunk, whose anchor is then close enough to it
    _recentChunk = 0;

    _primaryRenderInformation.first = 0;
    _primaryRenderInformation.count = _resolution;

    _firstPointTime = time + secondsPerPoint;

    // Updating bounding sphere
    glm::dvec3 maxVertex(-std::numeric_limits<double>::max());
    glm::dvec3 minVertex(std::numeric_limits<double>::max());
    for (const glm::dvec3& p : _positions) {
        maxVertex = glm::max(maxVertex, p);
        minVertex = glm::min(minVertex, p);
    }

    setBoundingSphere(glm::distance(maxVertex, minVertex) / 2.0);

    _needsFullSweep = false;
}

} // namespace openspace
