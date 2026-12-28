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

#ifndef __OPENSPACE_MODULE_MOLECULE___MOLECULEMODULE___H__
#define __OPENSPACE_MODULE_MOLECULE___MOLECULEMODULE___H__

#include <openspace/util/openspacemodule.h>

#include <modules/molecule/src/def.h>
#include <openspace/properties/scalar/boolproperty.h>
#include <openspace/properties/scalar/floatproperty.h>
#include <openspace/util/threadpool.h>
#include <memory>

namespace molecule { class MoleculeRenderer; }

namespace openspace {

class MoleculeModule : public OpenSpaceModule {
public:
    constexpr static const char* Name = "Molecule";

    MoleculeModule();
    ~MoleculeModule() override;

    void internalDeinitializeGL() override;

    /**
     * Returns the renderer that is shared by all molecules. It is created the first time
     * this function is called, which requires an active OpenGL context.
     */
    molecule::MoleculeRenderer& renderer();

    molecule::RenderSettings renderSettings() const;

    ThreadPool& threadPool();

    LuaLibrary luaLibrary() const override;
    std::vector<openspace::Documentation> documentations() const override;

private:
    void internalInitialize(const Dictionary&) override;
    void internalDeinitialize() override;

    struct AmbientOcclusion : public PropertyOwner {
        AmbientOcclusion();

        BoolProperty enabled;
        FloatProperty intensity;
    };
    AmbientOcclusion _ambientOcclusion;

    struct Shadows : public PropertyOwner {
        Shadows();

        BoolProperty enabled;
        FloatProperty softness;
    };
    Shadows _shadows;

    FloatProperty _exposure;

    // Only forward declared as the core, which includes this header, does not have access
    // to the mdlib headers
    std::unique_ptr<molecule::MoleculeRenderer> _renderer;

    ThreadPool _threadPool;
};

} // namespace openspace

#endif // __OPENSPACE_MODULE_MOLECULE___MOLECULEMODULE___H__
