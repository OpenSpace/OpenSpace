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

#ifndef __OPENSPACE_MODULE_MOLECULE___ANIMATION___H__
#define __OPENSPACE_MODULE_MOLECULE___ANIMATION___H__

#include <cstdint>
#include <vector>

namespace molecule {

/// What happens when the animation reaches the last frame of a trajectory
enum class AnimationRepeatMode {
    PingPong,
    Wrap,
    Clamp
};

/**
 * Converts the time of an animation into a frame of the trajectory. The fractional part
 * of the result is how far the animation has advanced towards the next frame.
 *
 * \param time The time of the animation in frames, which can be negative
 * \param numFrames The number of frames in the trajectory
 * \param mode What happens outside of the trajectory
 * \return The frame, which is at least 0 and at most the index of the last frame
 */
double timeToFrame(double time, int64_t numFrames, AnimationRepeatMode mode);

/**
 * Returns the frames that will be needed soon if the animation continues at its current
 * speed. No frame is contained more than once.
 *
 * \param time The current time of the animation in frames
 * \param timeStep How much the time changes between two rendered images
 * \param numFrames The number of frames in the trajectory
 * \param mode What happens outside of the trajectory
 */
std::vector<int64_t> upcomingFrames(double time, double timeStep, int64_t numFrames,
    AnimationRepeatMode mode);

} // namespace molecule

#endif // __OPENSPACE_MODULE_MOLECULE___ANIMATION___H__
