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

#ifndef __OPENSPACE_MODULE_MOLECULE___REPRESENTATION___H__
#define __OPENSPACE_MODULE_MOLECULE___REPRESENTATION___H__

#include <modules/molecule/src/def.h>
#include <openspace/glm.h>
#include <openspace/misc/boolean.h>
#include <core/md_bitset.h>
#include <md_gl_mol.h>
#include <optional>
#include <string>

namespace openspace { class OptionProperty; }

namespace molecule {

class AnimatedMolecule;

BooleanType(HasMoved);

/**
 * Adds all types of representations as options to the \p property.
 */
void addTypeOptions(openspace::OptionProperty& property);

/**
 * Adds all ways in which a representation can be colored as options to the \p property,
 * except for rep::Color::Uniform, which requires an additional color.
 */
void addColorOptions(openspace::OptionProperty& property);

/**
 * How the atoms of a molecule are shown. The setters can be called at any time, their
 * changes are applied by the next call to #update.
 */
class Representation {
public:
    void setType(rep::Type type, float scale);
    void setColor(rep::Color color, const glm::vec4& uniformColor = glm::vec4(1.f));

    /**
     * Sets the expression that selects which atoms are shown. An empty expression selects
     * all of them.
     */
    void setFilter(std::string filter);

    /**
     * Evaluates the filter and updates the colors of the atoms, if that is necessary.
     * Requires an active OpenGL context.
     *
     * \param molecule The molecule that is shown
     * \param hasMoved Whether the atoms of the molecule have moved since the last call
     */
    void update(const AnimatedMolecule& molecule, HasMoved hasMoved);

    /**
     * Releases all resources. Requires an active OpenGL context.
     */
    void deinitialize();

    /**
     * Returns how mdlib has to draw this representation, or `std::nullopt` if #update has
     * not been called yet.
     *
     * \param molecule The molecule that is shown. This has to be the same that was used
     *        in the last call to #update
     * \param copies The transformations with which the molecule is drawn. They have to
     *        stay valid until it was drawn
     */
    std::optional<md_gl_rep_t> glRep(const AnimatedMolecule& molecule,
        const md_gl_copies_t& copies) const;

    /**
     * Returns the opacity with which the image of the whole representation has to be
     * blended. It is less than 1 if the uniform color has an alpha value less than 1.
     */
    float opacity() const;

    /**
     * Returns how far the representation reaches beyond the centers of the atoms in
     * ångström.
     */
    double extent(const AnimatedMolecule& molecule) const;

private:
    rep::Type _type = rep::Type::SpaceFill;
    float _scale = 1.f;
    rep::Color _color = rep::Color::ParticleType;
    glm::vec4 _uniformColor = glm::vec4(1.f);
    std::string _filter;

    /// The atoms that are selected by the filter
    md_bitset_t _visibleAtoms = {};
    /// Whether the filter selects different atoms when they move
    bool _isFilterDynamic = false;
    bool _filterIsDirty = true;
    bool _colorIsDirty = true;

    md_gl_buffer_t _colorBuffer = {};
};

} // namespace molecule

#endif // __OPENSPACE_MODULE_MOLECULE___REPRESENTATION___H__
