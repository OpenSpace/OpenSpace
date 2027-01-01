/*****************************************************************************************
 *                                                                                       *
 * OpenSpace                                                                             *
 *                                                                                       *
 * Copyright (c) 2014-2027                                                               *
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

#ifndef __OPENSPACE_MODULE_MOLECULE___DEF___H__
#define __OPENSPACE_MODULE_MOLECULE___DEF___H__

#include <openspace/glm.h>
#include <openspace/misc/boolean.h>

namespace molecule::rep {

enum class Type {
    SpaceFill,
    Licorice,
    BallAndStick,
    Ribbons,
    Cartoon
};

enum class Color {
    ParticleType,
    ParticleIndex,
    ResType,
    ResName,
    ResSeqId,
    ResIndex,
    ChainId,
    ChainIndex,
    PartIndex,
    SecondaryStructure,
    Uniform,

    // The former names, which are only accepted so that existing assets can be loaded
    Cpk = ParticleType,
    AtomIndex = ParticleIndex,
    ResId = ResName
};

} // namespace molecule::rep

namespace molecule {

BooleanType(ApplyPbc);

/// The transformation from the space of a molecule, which is in ångström, into world
/// space. It can only contain translations, a rotation, and the same scale for all axes
struct ModelMatrix {
    glm::dmat4 current = glm::dmat4(1.0);
    /// The one of the previous frame, from which the motion of the molecule follows
    glm::dmat4 previous = glm::dmat4(1.0);
};

/// How all molecules are lit
struct RenderSettings {
    float exposure = 1.f;
    bool useAmbientOcclusion = true;
    float ambientOcclusionIntensity = 5.f;
    bool useShadows = true;
    /// The angular radius of the light source in degrees
    float shadowSoftness = 10.f;
};

} // namespace molecule

#endif // __OPENSPACE_MODULE_MOLECULE___DEF___H__
