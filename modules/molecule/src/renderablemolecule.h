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

#ifndef __OPENSPACE_MODULE_MOLECULE___RENDERABLEMOLECULE___H__
#define __OPENSPACE_MODULE_MOLECULE___RENDERABLEMOLECULE___H__

#include <openspace/rendering/renderable.h>

#include <modules/molecule/src/animatedmolecule.h>
#include <modules/molecule/src/def.h>
#include <modules/molecule/src/moleculerenderer.h>
#include <modules/molecule/src/representation.h>
#include <openspace/properties/misc/optionproperty.h>
#include <openspace/properties/misc/stringproperty.h>
#include <openspace/properties/propertyowner.h>
#include <openspace/properties/scalar/boolproperty.h>
#include <openspace/properties/scalar/doubleproperty.h>
#include <openspace/properties/scalar/floatproperty.h>
#include <openspace/properties/vector/vec4property.h>
#include <memory>
#include <string>
#include <vector>

namespace openspace {

class RenderableMolecule : public Renderable {
public:
    explicit RenderableMolecule(const Dictionary& dictionary);
    ~RenderableMolecule() override = default;

    void initializeGL() override;
    void deinitializeGL() override;

    void render(const RenderData& data, RendererTasks& tasks) override;
    void renderSecondary(const RenderData& data, RendererTasks& tasks) override;
    void update(const UpdateData& data) override;

    static openspace::Documentation Documentation();

private:
    /**
     * Moves the atoms to the current time of the animation.
     *
     * \return Whether the atoms have moved
     */
    bool updateTrajectoryFrame(const UpdateData& data);

    void renderMolecule(const RenderData& data,
        const molecule::MoleculeRenderer::View& view);

    /**
     * Returns whether this molecule is rendered in the `Opaque` render bin and lit
     * together with all others for which this is the case.
     */
    bool isLitTogether() const;

    /**
     * Returns whether this is the last molecule in the scene that is lit together with
     * others.
     */
    bool isLastLitTogether() const;

    struct Representation : public PropertyOwner {
        Representation(size_t number, bool enabled_, molecule::rep::Type type_,
            molecule::rep::Color color_, std::string filter_, float scale_,
            glm::vec4 uniformColor_);

        BoolProperty enabled;
        OptionProperty type;
        OptionProperty color;
        StringProperty filter;
        FloatProperty scale;
        Vec4Property uniformColor;

        molecule::Representation data;
    };

    bool _isInitialized = false;
    /// Whether the molecule was visible in any viewport since the last update
    bool _renderableInView = true;
    molecule::ModelMatrix _model;
    /// The time at which the animation started
    double _localEpoch = 0.0;
    /// The frame of the trajectory that is currently shown
    double _frame = -1.0;
    /// Whether the atoms were moved by the last update
    bool _isMoving = false;

    molecule::AnimatedMolecule _molecule;

    std::vector<std::unique_ptr<Representation>> _repData;
    PropertyOwner _repProps;

    StringProperty _moleculeFile;
    StringProperty _trajectoryFile;
    StringProperty _lightSourceNode;
    BoolProperty _performShading;
    FloatProperty _ambientIntensity;
    FloatProperty _diffuseIntensity;
    BoolProperty _applyPbc;
    DoubleProperty _animationBaseScale;
    DoubleProperty _animationSpeed;
    OptionProperty _animationRepeatMode;
};

} // namespace openspace

#endif // __OPENSPACE_MODULE_MOLECULE___RENDERABLEMOLECULE___H__
