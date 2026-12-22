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

#ifndef __OPENSPACE_CORE___RELATIVETOEYE___H__
#define __OPENSPACE_CORE___RELATIVETOEYE___H__

#include <openspace/glm.h>

namespace openspace {

/**
 * The representation of an affine transformation `T(p) = A * p + t` that can be evaluated
 * in single precision on the GPU relative to a reference position `e` (usually the
 * camera) without catastrophic cancellation, even if `A * p` and `t - e` are large and
 * almost cancel each other out. As `T(p) - e = A * (p - c)` with
 * `c = A^-1 * (e - t)`, the reference position `c` is expressed in the source coordinate
 * system, where it can be subtracted from the single precision positions `p` with a
 * high/low split of `c`. The resulting small difference is then transformed by the
 * linear part `A`.
 *
 * In GLSL, this is evaluated as
 * `transform * vec4(relativeToEye(p, eyeHigh, eyeLow), 1.0)` using the `relativeToEye`
 * function from `relativetoeye.glsl`.
 */
struct RelativeToEye {
    /// The transformation that is applied to the difference between a position and the
    /// reference position. The linear part is `A` and the translation part is zero,
    /// unless `A` is singular, see #relativeToEye
    glm::mat4 transform = glm::mat4(1.f);

    /// The high part of the reference position `c` in the source coordinate system
    glm::vec3 eyeHigh = glm::vec3(0.f);

    /// The low part of the reference position `c` in the source coordinate system, such
    /// that `eyeHigh + eyeLow` represents `c` with close to double precision
    glm::vec3 eyeLow = glm::vec3(0.f);
};

/**
 * Splits the provided \p value into two single precision values whose sum represents the
 * \p value with close to double precision. The first returned value is the closest single
 * precision value and the second value is the remaining difference.
 *
 * \param value The value that should be split
 * \return The high (`x`) and low (`y`) parts of the \p value
 */
glm::vec2 splitDouble(double value);

/**
 * Creates the RelativeToEye representation of the affine \p transform relative to the
 * reference position \p eye, which is expressed in the target coordinate system of the
 * \p transform. For a `modelViewTransform` the reference position is the origin, for a
 * `modelTransform` it is the camera position in world coordinates.
 *
 * If the linear part of the \p transform is not invertible (for example if it contains a
 * scale of 0), the reference position cannot be expressed in the source coordinate
 * system. In that case, the reference position is set to 0 and the translation `t - e`
 * is stored in the RelativeToEye::transform instead, which loses the additional
 * precision, but produces the same result as the \p transform for such a degenerate
 * case.
 *
 * \param transform The affine transformation that should be converted
 * \param eye The reference position in the target coordinate system of the \p transform
 * \return The RelativeToEye representation of the \p transform
 */
RelativeToEye relativeToEye(const glm::dmat4& transform,
    const glm::dvec3& eye = glm::dvec3(0.0));

/**
 * Returns the \p viewMatrix for world space positions that are expressed relative to the
 * reference position \p eye. This matrix is used together with a RelativeToEye that was
 * created for a model transformation and the same \p eye.
 *
 * \param viewMatrix The view matrix for absolute world space positions
 * \param eye The reference position in world space
 * \return The view matrix for world space positions relative to the \p eye
 */
glm::mat4 relativeViewMatrix(const glm::dmat4& viewMatrix, const glm::dvec3& eye);

} // namespace openspace

#endif // __OPENSPACE_CORE___RELATIVETOEYE___H__
