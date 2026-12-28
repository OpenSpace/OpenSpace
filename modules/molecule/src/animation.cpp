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

#include <modules/molecule/src/animation.h>

#include <openspace/misc/assert.h>
#include <algorithm>
#include <cmath>

namespace molecule {

double timeToFrame(double time, int64_t numFrames, AnimationRepeatMode mode) {
    if (numFrames <= 1) {
        return 0.0;
    }

    const double lastFrame = static_cast<double>(numFrames - 1);
    switch (mode) {
        case AnimationRepeatMode::PingPong:
        {
            const double frame = std::fmod(std::abs(time), 2.0 * lastFrame);
            return frame > lastFrame ? 2.0 * lastFrame - frame : frame;
        }
        case AnimationRepeatMode::Wrap:
        {
            const double length = static_cast<double>(numFrames);
            const double frame = std::fmod(time, length);
            // There is nothing between the last frame and the first one, so the last one
            // is shown until the animation starts over
            return std::min(frame < 0.0 ? frame + length : frame, lastFrame);
        }
        case AnimationRepeatMode::Clamp:
            return std::clamp(time, 0.0, lastFrame);
        default:
            throw openspace::MissingCaseException();
    }
}

std::vector<int64_t> upcomingFrames(double time, double timeStep, int64_t numFrames,
                                    AnimationRepeatMode mode)
{
    // The number of steps that are looked ahead. A step is at least a whole frame, as
    // slower animations would otherwise only find the frames that are already in use
    constexpr int NumSteps = 4;

    std::vector<int64_t> result;
    if (timeStep == 0.0 || numFrames == 0) {
        return result;
    }

    const double step = std::copysign(std::max(std::abs(timeStep), 1.0), timeStep);
    for (int i = 1; i <= NumSteps; i++) {
        const double frame = timeToFrame(time + i * step, numFrames, mode);
        const int64_t index = static_cast<int64_t>(frame);
        for (const int64_t idx : { index, std::min(index + 1, numFrames - 1) }) {
            if (std::find(result.begin(), result.end(), idx) == result.end()) {
                result.push_back(idx);
            }
        }
    }
    return result;
}

} // namespace molecule
