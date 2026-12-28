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

// Parts of the following code were taken from VIAMD (MIT license)
// https://github.com/scanberg/viamd

#include <modules/molecule/src/coloring.h>

#include <openspace/misc/assert.h>
#include <core/md_hash.h>
#include <md_backbone.h>
#include <md_element.h>
#include <md_system.h>
#include <algorithm>
#include <array>
#include <cmath>

namespace {
    using namespace openspace;

    constexpr uint32_t White = 0xFFFFFFFF;

    constexpr uint32_t CoilColor = 0xFFDDDDDD;
    constexpr uint32_t HelixColor = 0xFF22DD22;
    constexpr uint32_t SheetColor = 0xFFDD2222;

    // Colors of similar luminance, https://github.com/uekstrom/colorwheel
    constexpr std::array<glm::vec3, 32> ColorWheel = {
        glm::vec3(0.965246549f, 0.813827873f, 0.035499548f),
        glm::vec3(1.f, 0.754400671f, 0.f),
        glm::vec3(1.f, 0.689975121f, 0.f),
        glm::vec3(1.f, 0.62405581f, 0.f),
        glm::vec3(1.f, 0.556388222f, 0.0237011569f),
        glm::vec3(1.f, 0.488310276f, 0.107342654f),
        glm::vec3(1.f, 0.414139317f, 0.145399871f),
        glm::vec3(0.996733205f, 0.332898008f, 0.183204421f),
        glm::vec3(0.955860966f, 0.267691368f, 0.229196088f),
        glm::vec3(0.916812299f, 0.2290079f, 0.316986609f),
        glm::vec3(0.874115199f, 0.21257646f, 0.4007479f),
        glm::vec3(0.826373747f, 0.215992904f, 0.479921197f),
        glm::vec3(0.773442962f, 0.235149069f, 0.555273021f),
        glm::vec3(0.713797072f, 0.268304699f, 0.622764084f),
        glm::vec3(0.646284947f, 0.314257459f, 0.670179364f),
        glm::vec3(0.575826839f, 0.355350643f, 0.71304582f),
        glm::vec3(0.497736406f, 0.392601178f, 0.747614002f),
        glm::vec3(0.407784381f, 0.429442504f, 0.768234303f),
        glm::vec3(0.29942678f, 0.468016769f, 0.771232221f),
        glm::vec3(0.161515156f, 0.511441924f, 0.757959971f),
        glm::vec3(0.f, 0.561134848f, 0.738655511f),
        glm::vec3(0.f, 0.606702393f, 0.70728911f),
        glm::vec3(0.f, 0.648146935f, 0.665693542f),
        glm::vec3(0.0129865957f, 0.680804928f, 0.603421641f),
        glm::vec3(0.189447215f, 0.708723329f, 0.534681691f),
        glm::vec3(0.315812031f, 0.734579462f, 0.462348754f),
        glm::vec3(0.421580101f, 0.760995139f, 0.386226481f),
        glm::vec3(0.521205993f, 0.790186326f, 0.312525366f),
        glm::vec3(0.634918907f, 0.812483129f, 0.236750831f),
        glm::vec3(0.750249701f, 0.827893673f, 0.166742811f),
        glm::vec3(0.862790551f, 0.834388326f, 0.105388198f),
        glm::vec3(0.965246549f, 0.813827873f, 0.035499548f)
    };

    uint32_t toColor(const glm::vec4& color) {
        const glm::uvec4 c = glm::uvec4(glm::clamp(color, 0.f, 1.f) * 255.f + 0.5f);
        return c.r | (c.g << 8) | (c.b << 16) | (c.a << 24);
    }

    // Returns colors that are easy to tell apart for consecutive values
    uint32_t distinctColor(uint32_t value) {
        // The multiplication with 2^32 divided by the golden ratio distributes the values
        // evenly around the color wheel. The overflow is intentional
        const uint32_t hash = value * 0x9E3779B9u;
        const float t = static_cast<float>(hash >> 8) / 16777216.f;

        const float position = t * static_cast<float>(ColorWheel.size() - 1);
        const size_t index = static_cast<size_t>(position);
        const glm::vec3 color = glm::mix(
            ColorWheel[index],
            ColorWheel[std::min(index + 1, ColorWheel.size() - 1)],
            position - std::floor(position)
        );
        return toColor(glm::vec4(color, 1.f));
    }

    void setColor(std::span<uint32_t> colors, const md_urange_t& range, uint32_t color) {
        const size_t end = std::min<size_t>(range.end, colors.size());
        for (size_t i = range.beg; i < end; i++) {
            colors[i] = color;
        }
    }

    void colorElements(std::span<uint32_t> colors, const md_system_t& system) {
        for (size_t i = 0; i < colors.size(); i++) {
            const md_atomic_number_t element = md_atom_atomic_number(&system.atom, i);
            // The beads of coarse grained systems are not elements, but have a type
            colors[i] = element ?
                md_atomic_number_cpk_color(element) :
                md_particle_type_color(
                    &system.atom.type,
                    md_atom_particle_type_idx(&system.atom, i)
                );
        }
    }

    void colorResidueNames(std::span<uint32_t> colors, const md_system_t& system) {
        for (size_t i = 0; i < md_system_residue_count(&system); i++) {
            const md_str_t name = md_system_residue_name(&system, i);
            const uint32_t color = distinctColor(md_hash32(name.ptr, name.len, 0));
            setColor(colors, md_system_residue_atom_range(&system, i), color);
        }
    }

    void colorResidueIndices(std::span<uint32_t> colors, const md_system_t& system) {
        for (size_t i = 0; i < md_system_residue_count(&system); i++) {
            const uint32_t color = distinctColor(static_cast<uint32_t>(i));
            setColor(colors, md_system_residue_atom_range(&system, i), color);
        }
    }

    template <typename Func>
    void colorChains(std::span<uint32_t> colors, const md_system_t& system,
                     Func chainColor)
    {
        const size_t numChains = md_system_chain_count(&system);
        for (size_t i = 0; i < numChains; i++) {
            const uint32_t color = chainColor(i);
            const md_urange_t* run = md_system_chain_run_beg(&system, i);
            const md_urange_t* end = md_system_chain_run_end(&system, i);
            for (; run && run < end; run++) {
                setColor(colors, md_system_chain_run_atom_range(&system, *run), color);
            }
        }

        if (numChains == 0) {
            // Many formats, such as GRO, do not store any chains. The strands of the
            // polymers, which were found through the bonds, are what is closest to them
            for (size_t i = 0; i < md_system_part_count(&system); i++) {
                const int32_t strand = md_system_part_strand(&system, i);
                if (strand >= 0) {
                    setColor(
                        colors,
                        md_system_part_atom_range(&system, i),
                        distinctColor(static_cast<uint32_t>(strand))
                    );
                }
            }
        }
    }

    void colorChainIds(std::span<uint32_t> colors, const md_system_t& system) {
        colorChains(
            colors,
            system,
            [&system](size_t i) {
                // The same identifier has the same color in all systems
                const md_str_t id = md_system_chain_id(&system, i);
                uint32_t value = 0;
                for (size_t j = 0; j < id.len; j++) {
                    value += static_cast<uint8_t>(id.ptr[j]);
                }
                return distinctColor(id.len > 0 ? value : static_cast<uint32_t>(i));
            }
        );
    }

    void colorSecondaryStructure(std::span<uint32_t> colors, const md_system_t& system,
                                 const md_system_state_t& state)
    {
        const md_secondary_structure_t* structure =
            md_system_state_secondary_structure(&state, &system);
        if (!structure) {
            return;
        }

        std::array<md_atom_idx_t, 512> atoms;
        for (size_t i = 0; i < system.protein_backbone.segment.count; i++) {
            uint32_t color = CoilColor;
            switch (structure[i]) {
                case MD_SECONDARY_STRUCTURE_HELIX_310:
                case MD_SECONDARY_STRUCTURE_HELIX_ALPHA:
                case MD_SECONDARY_STRUCTURE_HELIX_PI:
                    color = HelixColor;
                    break;
                case MD_SECONDARY_STRUCTURE_BETA_SHEET:
                case MD_SECONDARY_STRUCTURE_BETA_BRIDGE:
                    color = SheetColor;
                    break;
                default:
                    break;
            }

            const size_t numAtoms = std::min(
                md_system_protein_segment_atoms(atoms.data(), atoms.size(), &system, i),
                atoms.size()
            );
            for (size_t j = 0; j < numAtoms; j++) {
                colors[atoms[j]] = color;
            }
        }
    }
} // namespace

namespace molecule {

void colorAtoms(std::span<uint32_t> colors, const md_system_t& system,
                const md_system_state_t& state, rep::Color color,
                const glm::vec4& uniformColor)
{
    assert_msg(colors.size() == system.atom.count, "One color per atom is required");

    // Not all atoms are part of a residue, a chain, or a protein
    std::fill(colors.begin(), colors.end(), White);
    switch (color) {
        case rep::Color::Cpk:
            colorElements(colors, system);
            break;
        case rep::Color::AtomIndex:
            for (size_t i = 0; i < colors.size(); i++) {
                colors[i] = distinctColor(static_cast<uint32_t>(i));
            }
            break;
        case rep::Color::ResId:
            colorResidueNames(colors, system);
            break;
        case rep::Color::ResIndex:
            colorResidueIndices(colors, system);
            break;
        case rep::Color::ChainId:
            colorChainIds(colors, system);
            break;
        case rep::Color::ChainIndex:
            colorChains(
                colors,
                system,
                [](size_t i) { return distinctColor(static_cast<uint32_t>(i)); }
            );
            break;
        case rep::Color::SecondaryStructure:
            colorSecondaryStructure(colors, system, state);
            break;
        case rep::Color::Uniform:
            std::fill(colors.begin(), colors.end(), toColor(uniformColor));
            break;
        default:
            throw MissingCaseException();
    }
}

} // namespace molecule
