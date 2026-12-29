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

#include <modules/molecule/src/representation.h>

#include <modules/molecule/src/animatedmolecule.h>
#include <modules/molecule/src/molecularsystem.h>
#include <openspace/logging/logmanager.h>
#include <openspace/misc/assert.h>
#include <openspace/misc/defer.h>
#include <openspace/misc/profiling.h>
#include <openspace/properties/misc/optionproperty.h>
#include <core/md_allocator.h>
#include <md_color.h>
#include <md_filter.h>
#include <md_system.h>
#include <algorithm>
#include <format>
#include <span>
#include <string_view>
#include <utility>

namespace {
    using namespace openspace;

    constexpr std::string_view _loggerCat = "MoleculeRepresentation";

    // The size of the shapes at a scale of 1, relative to what is common in mdlib. This
    // results in sticks with a radius of 0.25 ångström and helices that are 1.2 wide
    constexpr float StickScale = 1.25f;
    constexpr float SplineScale = 0.5f;

    // The largest distance in ångström between the backbone and the surface of a cartoon
    // or a ribbon at the scale that is common in mdlib
    constexpr float SplineExtent = 1.5f;

    // The radius in ångström of the largest sphere that mdlib shows for the head of a
    // lipid in a cartoon
    constexpr float LipidHeadExtent = 7.f;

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

    // Writes one color per atom with 8 bits per channel, the red one in the lowest bits
    void colorAtoms(std::span<uint32_t> colors, const md_system_t& system,
                    const md_system_state_t& state, molecule::rep::Color color,
                    const glm::vec4& uniformColor)
    {
        assert_msg(colors.size() == system.atom.count, "One color per atom is required");

        auto colorBy = [&colors, &system](md_color_by_t value) {
            md_system_atom_colors(colors.data(), colors.size(), &system, value);
        };
        // Many formats, such as GRO, do not store any chains. The strands of the
        // polymers, which were found through the bonds, are what is closest to them
        const bool hasChains = md_system_chain_count(&system) > 0;

        switch (color) {
            case molecule::rep::Color::ParticleType:
                colorBy(MD_COLOR_BY_PARTICLE_TYPE);
                break;
            case molecule::rep::Color::ParticleIndex:
                colorBy(MD_COLOR_BY_PARTICLE_INDEX);
                break;
            case molecule::rep::Color::ResType:
                colorBy(MD_COLOR_BY_RESIDUE_TYPE);
                break;
            case molecule::rep::Color::ResName:
                colorBy(MD_COLOR_BY_RESIDUE_NAME);
                break;
            case molecule::rep::Color::ResSeqId:
                colorBy(MD_COLOR_BY_RESIDUE_SEQ_ID);
                break;
            case molecule::rep::Color::ResIndex:
                colorBy(MD_COLOR_BY_RESIDUE_INDEX);
                break;
            case molecule::rep::Color::ChainId:
                colorBy(hasChains ? MD_COLOR_BY_CHAIN_ID : MD_COLOR_BY_STRAND_INDEX);
                break;
            case molecule::rep::Color::ChainIndex:
                colorBy(hasChains ? MD_COLOR_BY_CHAIN_INDEX : MD_COLOR_BY_STRAND_INDEX);
                break;
            case molecule::rep::Color::PartIndex:
                colorBy(MD_COLOR_BY_PART_INDEX);
                break;
            case molecule::rep::Color::SecondaryStructure:
                md_system_atom_colors_secondary_structure(
                    colors.data(),
                    colors.size(),
                    &system,
                    md_system_state_secondary_structure(&state, &system),
                    &SecondaryStructureColors
                );
                break;
            case molecule::rep::Color::Uniform:
                std::fill(colors.begin(), colors.end(), toColor(uniformColor));
                break;
            default:
                throw MissingCaseException();
        }
    }
} // namespace

namespace molecule {

void addTypeOptions(OptionProperty& property) {
    property.addOptions({
        { std::to_underlying(rep::Type::SpaceFill), "Space Fill" },
        { std::to_underlying(rep::Type::Licorice), "Licorice" },
        { std::to_underlying(rep::Type::BallAndStick), "Ball and Stick" },
        { std::to_underlying(rep::Type::Ribbons), "Ribbons" },
        { std::to_underlying(rep::Type::Cartoon), "Cartoon" }
    });
}

void addColorOptions(OptionProperty& property) {
    property.addOptions({
        { std::to_underlying(rep::Color::ParticleType), "Particle Type" },
        { std::to_underlying(rep::Color::ParticleIndex), "Particle Index" },
        { std::to_underlying(rep::Color::ResType), "Residue Type" },
        { std::to_underlying(rep::Color::ResName), "Residue Name" },
        { std::to_underlying(rep::Color::ResSeqId), "Residue Sequence ID" },
        { std::to_underlying(rep::Color::ResIndex), "Residue Index" },
        { std::to_underlying(rep::Color::ChainId), "Chain ID" },
        { std::to_underlying(rep::Color::ChainIndex), "Chain Index" },
        { std::to_underlying(rep::Color::PartIndex), "Part Index" },
        { std::to_underlying(rep::Color::SecondaryStructure), "Secondary Structure" }
    });
}

void Representation::setType(rep::Type type, float scale) {
    _type = type;
    _scale = scale;
}

void Representation::setColor(rep::Color color, const glm::vec4& uniformColor) {
    _color = color;
    _uniformColor = uniformColor;
    _colorIsDirty = true;
}

void Representation::setFilter(std::string filter) {
    _filter = std::move(filter);
    _filterIsDirty = true;
}

void Representation::update(const AnimatedMolecule& molecule, HasMoved hasMoved) {
    ZoneScoped;

    const md_system_t& system = molecule.system().system();
    if (_filterIsDirty || (hasMoved && _isFilterDynamic)) {
        const md_filter_context_t context = {
            .sys = &system,
            .state = &molecule.state(),
            .ir = nullptr,
            .atoms = nullptr
        };
        const md_filter_result_t result = md_filter(
            &_visibleAtoms,
            md_str_t { _filter.data(), _filter.size() },
            &context,
            md_get_heap_allocator()
        );
        // Dynamic filters are evaluated repeatedly, so only the first time is logged
        if (_filterIsDirty) {
            if (!result.success) {
                LWARNING(std::format("Invalid filter '{}': {}", _filter, result.error));
            }
            else if (md_bitset_count(_visibleAtoms) == 0) {
                LWARNING(std::format("The filter '{}' selects no atoms", _filter));
            }
        }

        _isFilterDynamic = result.is_dynamic;
        _filterIsDirty = false;
        _colorIsDirty = true;
    }

    const bool isColorDynamic = _color == rep::Color::SecondaryStructure;
    if (_colorIsDirty || (hasMoved && isColorDynamic)) {
        const md_temp_scope_t memory = md_temp_begin();
        defer { md_temp_end(memory); };

        const std::span<uint32_t> colors = std::span(
            md_temp_alloc_array(memory, uint32_t, system.atom.count),
            system.atom.count
        );
        colorAtoms(colors, system, molecule.state(), _color, _uniformColor);
        for (size_t i = 0; i < colors.size(); i++) {
            // Atoms with an alpha value of 0 are not drawn. The others are always opaque
            // here, as the opacity applies to the image of the whole representation
            const bool isVisible = md_bitset_test(
                _visibleAtoms,
                static_cast<uint32_t>(i)
            );
            colors[i] = isVisible ? colors[i] | 0xFF000000 : 0;
        }
        md_gl_buffer_set(&_colorBuffer, MD_GL_RGBA8, colors.size(), colors.data());
        _colorIsDirty = false;
    }
}

void Representation::deinitialize() {
    md_gl_buffer_free(&_colorBuffer);
    _colorBuffer = {};
    md_bitset_free(&_visibleAtoms, md_get_heap_allocator());
    _filterIsDirty = true;
    _colorIsDirty = true;
}

std::optional<md_gl_rep_t> Representation::glRep(const AnimatedMolecule& molecule,
                                                 const md_gl_copies_t& copies) const
{
    if (_colorBuffer.count == 0) {
        // The representation was enabled after the last update
        return std::nullopt;
    }

    md_gl_rep_t representation = {};
    representation.color = _colorBuffer;
    representation.coloring = { .mode = MD_GL_COLOR_NEAREST };
    representation.bond_orders = false;
    representation.copies = copies;

    // Bonds that are longer than half of the periodic cell cross its boundary
    const md_unitcell_t& cell = molecule.state().unitcell;
    if (cell.flags != 0) {
        constexpr double MinBondLength = 3.0;
        const double size = std::min({ cell.x, cell.y, cell.z });
        representation.max_bond_length =
            static_cast<float>(std::max(size * 0.5, MinBondLength));
    }

    switch (_type) {
        case rep::Type::SpaceFill:
            representation.type = MD_GL_REP_SPACE_FILL;
            representation.ball = _scale;
            break;
        case rep::Type::Licorice:
            representation.type = MD_GL_REP_LICORICE;
            representation.stick = _scale * StickScale;
            break;
        case rep::Type::BallAndStick:
            representation.type = MD_GL_REP_BALL_AND_STICK;
            representation.ball = _scale;
            representation.stick = _scale;
            break;
        case rep::Type::Ribbons:
            representation.type = MD_GL_REP_RIBBONS;
            representation.width = _scale * SplineScale;
            representation.thickness = _scale * SplineScale;
            break;
        case rep::Type::Cartoon:
            representation.type = MD_GL_REP_CARTOON;
            representation.coil = _scale * SplineScale;
            representation.sheet = _scale * SplineScale;
            representation.helix = _scale * SplineScale;
            representation.lipid = _scale;
            representation.nucleic = _scale;
            representation.band = 1.f;
            representation.rim = 1.f;
            break;
        default:
            throw openspace::MissingCaseException();
    }

    return representation;
}

float Representation::opacity() const {
    return _color == rep::Color::Uniform ? _uniformColor.a : 1.f;
}

double Representation::extent(const AnimatedMolecule& molecule) const {
    // The radius of the sticks is less than the radius of the atoms
    const double atomExtent = std::max(_scale, 1.f) * molecule.maxAtomRadius();
    const double splineExtent = _scale * SplineScale * SplineExtent;
    const double lipidExtent =
        _type == rep::Type::Cartoon ? _scale * LipidHeadExtent : 0.0;
    return std::max({ atomExtent, splineExtent, lipidExtent });
}

} // namespace molecule
