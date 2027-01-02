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

#include <openspace/rendering/relativetoeye.h>

namespace openspace {

glm::vec2 splitDouble(double value) {
    const float high = static_cast<float>(value);
    const float low = static_cast<float>(value - static_cast<double>(high));
    return glm::vec2(high, low);
}

RelativeToEye relativeToEye(const glm::dmat4& transform, const glm::dvec3& eye) {
    const glm::dmat3 linear = glm::dmat3(transform);
    const glm::dvec3 translation = glm::dvec3(transform[3]);

    RelativeToEye res;
    res.transform = glm::mat4(glm::mat3(linear));
    if (glm::determinant(linear) == 0.0) {
        // The reference position can't be expressed in the source coordinate system, so
        // we fall back to applying the translation after the linear part
        res.transform[3] = glm::vec4(glm::vec3(translation - eye), 1.f);
        return res;
    }

    const glm::dvec3 c = glm::inverse(linear) * (eye - translation);
    const glm::vec2 x = splitDouble(c.x);
    const glm::vec2 y = splitDouble(c.y);
    const glm::vec2 z = splitDouble(c.z);
    res.eyeHigh = glm::vec3(x.x, y.x, z.x);
    res.eyeLow = glm::vec3(x.y, y.y, z.y);
    return res;
}

glm::mat4 relativeViewMatrix(const glm::dmat4& viewMatrix, const glm::dvec3& eye) {
    return glm::mat4(viewMatrix * glm::translate(glm::dmat4(1.0), eye));
}

} // namespace openspace
