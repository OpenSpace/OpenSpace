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

#include <modules/molecule/src/coloring.h>

#include <openspace/misc/assert.h>
#include <md_color.h>
#include <md_system.h>
#include <algorithm>

namespace {
    using namespace openspace;

    constexpr md_secondary_structure_colors_t SecondaryStructureColors = {
        .coil = 0xFFDDDDDD,
        .helix = 0xFF22DD22,
        .sheet = 0xFFDD2222,
        .other = 0xFFFFFFFF
    };

    uint32_t toColor(const glm::vec4& color) {
        const glm::uvec4 c = glm::uvec4(glm::clamp(color, 0.f, 1.f) * 255.f + 0.5f);
        return c.r | (c.g << 8) | (c.b << 16) | (c.a << 24);
    }
} // namespace

namespace molecule {

void colorAtoms(std::span<uint32_t> colors, const md_system_t& system,
                const md_system_state_t& state, rep::Color color,
                const glm::vec4& uniformColor)
{
    assert_msg(colors.size() == system.atom.count, "One color per atom is required");

    auto colorBy = [&colors, &system](md_color_by_t value) {
        md_system_atom_colors(colors.data(), colors.size(), &system, value);
    };
    // Many formats, such as GRO, do not store any chains. The strands of the polymers,
    // which were found through the bonds, are what is closest to them
    const bool hasChains = md_system_chain_count(&system) > 0;

    switch (color) {
        case rep::Color::Cpk:
            colorBy(MD_COLOR_BY_PARTICLE_TYPE);
            break;
        case rep::Color::AtomIndex:
            colorBy(MD_COLOR_BY_ATOM_INDEX);
            break;
        case rep::Color::ResId:
            colorBy(MD_COLOR_BY_RESIDUE_NAME);
            break;
        case rep::Color::ResIndex:
            colorBy(MD_COLOR_BY_RESIDUE_INDEX);
            break;
        case rep::Color::ChainId:
            colorBy(hasChains ? MD_COLOR_BY_CHAIN_ID : MD_COLOR_BY_STRAND_INDEX);
            break;
        case rep::Color::ChainIndex:
            colorBy(hasChains ? MD_COLOR_BY_CHAIN_INDEX : MD_COLOR_BY_STRAND_INDEX);
            break;
        case rep::Color::SecondaryStructure:
            md_system_atom_colors_secondary_structure(
                colors.data(),
                colors.size(),
                &system,
                md_system_state_secondary_structure(&state, &system),
                &SecondaryStructureColors
            );
            break;
        case rep::Color::Uniform:
            std::fill(colors.begin(), colors.end(), toColor(uniformColor));
            break;
        default:
            throw MissingCaseException();
    }
}

} // namespace molecule
