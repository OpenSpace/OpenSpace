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

#include <catch2/catch_test_macros.hpp>

#include <openspace/rendering/relativetoeye.h>
#include <array>
#include <cmath>

namespace {
    using namespace openspace;

    // Evaluates the transformation in single precision in the same way as the shaders do
    // using the `relativeToEye` function of `relativetoeye.glsl`
    glm::dvec3 evaluate(const RelativeToEye& rte, const glm::vec3& position) {
        const glm::vec3 high = position - rte.eyeHigh;
        const glm::vec3 rel = high - rte.eyeLow;
        return glm::dvec3(glm::vec3(rte.transform * glm::vec4(rel, 1.f)));
    }

    // The exact result that the shaders computed with double precision
    glm::dvec3 reference(const glm::dmat4& transform, const glm::vec3& position,
                         const glm::dvec3& eye)
    {
        return glm::dvec3(transform * glm::dvec4(glm::dvec3(position), 1.0)) - eye;
    }

    // Returns the error of the single precision evaluation relative to the length of the
    // exact result
    double relativeError(const glm::dmat4& transform, const glm::vec3& position,
                         const glm::dvec3& eye)
    {
        const RelativeToEye rte = relativeToEye(transform, eye);
        const glm::dvec3 ref = reference(transform, position, eye);
        const glm::dvec3 res = evaluate(rte, position);
        return glm::length(res - ref) / glm::length(ref);
    }

    // A few positions around a far away point, mimicking vertices of a trail at the
    // distance of the Earth from the Sun
    constexpr std::array<glm::vec3, 4> Positions = {
        glm::vec3(1.496e11f, 0.f, 0.f),
        glm::vec3(1.496e11f, 1.234e5f, -2.5e4f),
        glm::vec3(-1.0e11f, 1.1e11f, 3.2e9f),
        glm::vec3(1.0f, 2.0f, 3.0f)
    };
} // namespace

TEST_CASE("RelativeToEye: Split double", "[relativetoeye]") {
    constexpr std::array<double, 5> Values = {
        0.0, 1.0, 1.0 / 3.0, 8.0e8 + 1.0 / 7.0, -6.123456789e16
    };
    for (const double v : Values) {
        const glm::vec2 split = splitDouble(v);
        CHECK(split.x == static_cast<float>(v));
        const double sum = static_cast<double>(split.x) + static_cast<double>(split.y);
        CHECK(std::abs(sum - v) <= std::abs(v) * 1e-14);
    }
}

TEST_CASE("RelativeToEye: Model view transform close to the camera", "[relativetoeye]") {
    // The camera is 20000 km away from a point that is 1 AU away from the model origin
    const glm::dvec3 cameraWorld = glm::dvec3(1.496e11, 1.2e7, 1.6e7);
    const glm::dmat4 model = glm::rotate(
        glm::translate(glm::dmat4(1.0), glm::dvec3(-1.3e9, 2.4e8, 5.1e7)),
        0.4,
        glm::dvec3(0.3, 0.2, 0.9)
    );
    const glm::dmat4 view = glm::lookAt(cameraWorld, glm::dvec3(0.0), glm::dvec3(0, 1, 0));
    const glm::dmat4 modelView = view * model;

    // Move the camera so that it is close to the first position in model space
    const glm::dvec3 nearVertex = glm::dvec3(model * glm::dvec4(Positions[0], 1.0));
    const glm::dmat4 closeView = glm::lookAt(
        nearVertex + glm::dvec3(1.2e7, 0.0, 1.6e7),
        nearVertex,
        glm::dvec3(0.0, 1.0, 0.0)
    );

    for (const glm::vec3& p : Positions) {
        CHECK(relativeError(modelView, p, glm::dvec3(0.0)) < 1e-6);
        CHECK(relativeError(closeView * model, p, glm::dvec3(0.0)) < 1e-6);
    }
}

TEST_CASE("RelativeToEye: Model transform with world camera", "[relativetoeye]") {
    const glm::dmat4 model = glm::scale(
        glm::translate(glm::dmat4(1.0), glm::dvec3(4.0e16, -2.0e16, 1.0e15)),
        glm::dvec3(3.0856775814913673e16)
    );

    // The camera is 1e12 m away from a star that is ~1.3 pc away from the model origin
    const glm::vec3 star = glm::vec3(0.96500835f, -0.94033601f, -0.01609384f);
    const glm::dvec3 starWorld = glm::dvec3(model * glm::dvec4(glm::dvec3(star), 1.0));
    const glm::dvec3 eye = starWorld + glm::dvec3(1.0e12, -3.0e11, 2.0e11);
    CHECK(relativeError(model, star, eye) < 1e-6);
}

TEST_CASE("RelativeToEye: Singular transform", "[relativetoeye]") {
    const glm::dmat4 model = glm::scale(
        glm::translate(glm::dmat4(1.0), glm::dvec3(10.0, -20.0, 30.0)),
        glm::dvec3(2.0, 0.0, 1.0)
    );
    const glm::dvec3 eye = glm::dvec3(1.0, 2.0, 3.0);

    const RelativeToEye rte = relativeToEye(model, eye);
    CHECK(rte.eyeHigh == glm::vec3(0.f));
    CHECK(rte.eyeLow == glm::vec3(0.f));
    for (const glm::vec3& p : { glm::vec3(1.f, 2.f, 3.f), glm::vec3(-5.f, 0.f, 8.f) }) {
        CHECK(relativeError(model, p, eye) < 1e-6);
    }
}

TEST_CASE("RelativeToEye: Relative view matrix", "[relativetoeye]") {
    const glm::dvec3 eye = glm::dvec3(1.496e11, -2.0e9, 3.0e8);
    const glm::dmat4 view = glm::lookAt(
        eye,
        eye + glm::dvec3(-1.0, 0.5, 0.25),
        glm::dvec3(0.0, 0.0, 1.0)
    );
    const glm::mat4 relativeView = relativeViewMatrix(view, eye);

    for (const glm::dvec3& offset : { glm::dvec3(10.0, 20.0, -5.0),
                                      glm::dvec3(-1.0e7, 2.0e6, 3.0e5) })
    {
        const glm::dvec3 ref = glm::dvec3(view * glm::dvec4(eye + offset, 1.0));
        const glm::dvec3 res = glm::dvec3(
            glm::vec3(relativeView * glm::vec4(glm::vec3(offset), 1.f))
        );
        CHECK(glm::length(res - ref) / glm::length(ref) < 1e-6);
    }
}
