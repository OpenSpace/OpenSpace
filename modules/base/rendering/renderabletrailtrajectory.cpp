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

#include <modules/base/rendering/renderabletrailtrajectory.h>

#include <openspace/documentation/documentation.h>
#include <openspace/logging/logmanager.h>
#include <openspace/scene/translation.h>
#include <openspace/util/time.h>
#include <openspace/util/timeconstants.h>
#include <openspace/util/updatestructures.h>
#include <algorithm>
#include <cmath>
#include <iterator>
#include <optional>

namespace {
    using namespace openspace;

    constexpr std::string_view _loggerCat = "RenderableTrailTrajectory";

    constexpr StringPropertyInfo StartTimeInfo = {
        .identifier = "StartTime",
        .name = "Start time",
        .description = "The start time for the range of this trail. The date must be in "
            "ISO 8601 format: YYYY MM DD HH:mm:ss.xxx.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr StringPropertyInfo EndTimeInfo = {
        .identifier = "EndTime",
        .name = "End time",
        .description = "The end time for the range of this trail. The date must be in "
            "ISO 8601 format: YYYY MM DD HH:mm:ss.xxx.",
        .visibility = Visibility::AdvancedUser
    };

    constexpr DoublePropertyInfo SampleIntervalInfo = {
        .identifier = "SampleInterval",
        .name = "Sample interval",
        .description = "The interval between samples of the trajectory. This value "
            "(together with 'TimeStampSubsampleFactor') determines how far apart (in "
            "seconds) the samples are spaced along the trajectory.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = timeconstants::SecondsPerDay / 2.0,
            .minMax = { 1.0, 1e6 }
        }
    };

    constexpr IntPropertyInfo TimeSubSampleInfo = {
        .identifier = "TimeStampSubsampleFactor",
        .name = "Time stamp subsampling factor",
        .description = "The factor that is used to create subsamples along the "
            "trajectory. This value (together with 'SampleInterval') determines how far "
            "apart (in seconds) the samples are spaced along the trajectory. Subsamples "
            "are rendered as smaller points compared to normal samples (from "
            "'SampleInterval') when rendering the trail as points.",
        .visibility = Visibility::AdvancedUser,
        .defaults = {
            .value = 1,
            .minMax = { 1, 100 }
        }
    };

    constexpr BoolPropertyInfo RenderFullPathInfo = {
        .identifier = "ShowFullTrail",
        .name = "Render full trail",
        .description = "If true, the entire trail will be rendered. If false, only the "
            "trail until the current time in the application will be shown.",
        .visibility = Visibility::NoviceUser,
        .defaults = {
            .value = false
        }
    };

    struct [[codegen::Dictionary(RenderableTrailTrajectory)]] Parameters {
        std::string startTime [[codegen::Info(StartTimeInfo),
            codegen::annotation("A valid date in ISO 8601 format")]];

        std::string endTime [[codegen::Info(EndTimeInfo),
            codegen::annotation("A valid date in ISO 8601 format")]];

        // The final interval is calculated as SampleInterval/TimeStampSubsampleFactor. If
        // SampleInterval is not specified, it will be automatically calculated to produce
        // two samples per day between the 'StartTime' and 'EndTime'.
        std::optional<double> sampleInterval [[codegen::Info(SampleIntervalInfo)]];

        // The final interval is calculated as SampleInterval/TimeStampSubsampleFactor.
        std::optional<int> timeStampSubsampleFactor
            [[codegen::Info(TimeSubSampleInfo), codegen::greater(0)]];

        std::optional<bool> showFullTrail [[codegen::Info(RenderFullPathInfo)]];
    };
} // namespace
#include "renderabletrailtrajectory_codegen.cpp"

namespace openspace {

// This class creates the entire trajectory at once and keeps it in memory the entire
// time. This means that there is no need for updating the trail at runtime, but also that
// the whole trail has to fit in memory.
// Opposed to the RenderableTrailOrbit, no index buffer is needed as the vertex can be
// written into the vertex buffer object continuously and then selected by using the count
// variable from the RenderInformation struct to toggle rendering of the entire path or
// subpath.
// The vertices are stored in chunks, as offsets from an anchor position per chunk, which
// keeps the float precision high also far from the origin. The vertex that is closest to
// the object in time is rendered at the exact position of the object instead, which
// makes the trail connect to the object without any rounding error.

Documentation RenderableTrailTrajectory::Documentation() {
    return codegen::doc<Parameters>(
        "base_renderable_trailtrajectory",
        RenderableTrail::Documentation()
    );
}

RenderableTrailTrajectory::RenderableTrailTrajectory(const Dictionary& dictionary)
    : RenderableTrail(dictionary)
    , _startTime(StartTimeInfo)
    , _endTime(EndTimeInfo)
    , _sampleInterval(SampleIntervalInfo)
    , _timeStampSubsamplingFactor(TimeSubSampleInfo)
    , _renderFullTrail(RenderFullPathInfo)
{
    const Parameters p = codegen::bake<Parameters>(dictionary);

    _renderFullTrail = p.showFullTrail.value_or(_renderFullTrail);
    addProperty(_renderFullTrail);

    _startTime = p.startTime;
    _startTime.onChange([this]() { _needsFullSweep = true; });
    addProperty(_startTime);

    _endTime = p.endTime;
    _endTime.onChange([this]() { _needsFullSweep = true; });
    addProperty(_endTime);

    _sampleInterval = p.sampleInterval.value_or(_sampleInterval);
    _sampleInterval.onChange([this]() { _needsFullSweep = true; });
    addProperty(_sampleInterval);

    _timeStampSubsamplingFactor =
        p.timeStampSubsampleFactor.value_or(_timeStampSubsamplingFactor);
    _timeStampSubsamplingFactor.onChange([this]() { _needsFullSweep = true; });
    addProperty(_timeStampSubsamplingFactor);

    // We store the vertices with ascending temporal order
    _renderInformation.sorting = RenderInformation::VertexSorting::OldestFirst;
}

void RenderableTrailTrajectory::initializeGL() {
    RenderableTrail::initializeGL();

    createBuffers();
}

void RenderableTrailTrajectory::deinitializeGL() {
    deleteBuffers();

    RenderableTrail::deinitializeGL();
}

void RenderableTrailTrajectory::fullSweep() {
    _startJ2000 = Time::convertTime(_startTime);
    _endJ2000 = Time::convertTime(_endTime);

    if (_endJ2000 < _startJ2000) {
        LWARNING(std::format(
            "'{}': The end time '{}' is before the start time '{}'. The trail will be "
            "empty", uri(), _endTime.value(), _startTime.value()
        ));
    }

    // The time between two vertices
    const double subSampleInterval = _sampleInterval / _timeStampSubsamplingFactor;
    // The number of intervals needed to cover the time range. The last interval is
    // shorter if the range is not exactly a multiple of the interval. If the end is
    // before the start, there are no intervals
    const double timeRange = std::max(0.0, _endJ2000 - _startJ2000);
    const unsigned int nIntervals = static_cast<unsigned int>(
        std::ceil(timeRange / subSampleInterval)
    );

    // There is one vertex at the start of each interval, and one at the end of the last
    const unsigned int nVertices = nIntervals + 1;
    _positions.resize(nVertices);
    _timeVector.resize(nVertices);

    // Calculate each vertex except for the last one
    for (unsigned int i = 0; i < nVertices - 1; i++) {
        const double sampleTime = _startJ2000 + i * subSampleInterval;
        _positions[i] = translationPosition(Time(sampleTime));
        _timeVector[i] = sampleTime;
    }

    // Set the last vertex to exactly the end time, as it would overshoot the range if we
    // used the above for-loop for the last vertex
    _positions[nVertices - 1] = translationPosition(Time(_endJ2000));
    _timeVector[nVertices - 1] = _endJ2000;

    updateBoundingSphere();

    // Create the vertices, stored as offsets from the anchor of their chunk
    rebaseAllChunks();
    // Use static draw as we write rarely and draw many times
    uploadAll(GL_STATIC_DRAW);

    _renderInformation.stride = _timeStampSubsamplingFactor;
    _needsFullSweep = false;
}

void RenderableTrailTrajectory::update(const UpdateData& data) {
    if (_needsFullSweep) {
        fullSweep();
    }

    // The current simulation time, in j2000 seconds
    const double nowJ2000 = data.time.j2000Seconds();

    const GLsizei nVertices = static_cast<GLsizei>(_vertexArray.size());
    _headVertex = -1;

    // Before the time range -> render nothing or full trail, depending on flag
    if (nowJ2000 < _startJ2000) {
        _renderInformation.count = _renderFullTrail ? nVertices : 0;
        return;
    }
    // After the time range -> render all
    if (nowJ2000 >= _endJ2000) {
        _renderInformation.count = nVertices;
        return;
    }

    // The object is on the trail and we need to ensure that the trail goes through the
    // object. Get the exact double position for the trail head
    _headPosition = translationPosition(data.time);

    // Get the index of the first vertex at or after the current time
    const int next = static_cast<int>(
        std::distance(
            _timeVector.begin(),
            std::lower_bound(_timeVector.begin(), _timeVector.end(), nowJ2000)
        )
    );

    if (_renderFullTrail) {
        // The sample closest to the object is rendered at the position of the object
        // instead, such that the trail passes through the object
        const bool isPreviousCloser = next > 0 &&
            (nowJ2000 - _timeVector[next - 1]) < (_timeVector[next] - nowJ2000);
        _headVertex = isPreviousCloser ? next - 1 : next;
        _renderInformation.count = nVertices;
        return;
    }

    // The trail ends at the object, which replaces the next sample
    _headVertex = next;
    _renderInformation.count = next + 1;
}

} // namespace openspace
