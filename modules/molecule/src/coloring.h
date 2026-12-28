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

#ifndef __OPENSPACE_MODULE_MOLECULE___COLORING___H__
#define __OPENSPACE_MODULE_MOLECULE___COLORING___H__

#include <modules/molecule/src/def.h>
#include <openspace/glm.h>
#include <cstdint>
#include <span>

struct md_system_state_t;
struct md_system_t;

namespace molecule {

/**
 * Determines a color for each atom of the \p system, with 8 bits per channel and the red
 * channel in the lowest bits.
 *
 * \param colors The colors of the atoms that are written
 * \param system The system that contains the atoms
 * \param state The current state of the system, which provides the secondary structure
 * \param color How the colors are chosen
 * \param uniformColor The color that is used for rep::Color::Uniform
 *
 * \pre \p colors must have one element for each atom of the \p system
 */
void colorAtoms(std::span<uint32_t> colors, const md_system_t& system,
    const md_system_state_t& state, rep::Color color, const glm::vec4& uniformColor);

} // namespace molecule

#endif // __OPENSPACE_MODULE_MOLECULE___COLORING___H__
