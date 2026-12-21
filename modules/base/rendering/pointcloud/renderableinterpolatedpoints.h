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

#ifndef __OPENSPACE_MODULE_BASE___RENDERABLEINTERPOLATEDPOINTS___H__
#define __OPENSPACE_MODULE_BASE___RENDERABLEINTERPOLATEDPOINTS___H__

#include <modules/base/rendering/pointcloud/renderablepointcloud.h>

#include <openspace/properties/misc/triggerproperty.h>
#include <openspace/properties/scalar/boolproperty.h>
#include <openspace/properties/scalar/floatproperty.h>
#include <openspace/properties/scalar/uintproperty.h>
#include <utility>

namespace openspace {

/**
 * A specialization of the RenderablePointCloud that supports interpolation between
 * different positions for the points.
 */
class RenderableInterpolatedPoints : public RenderablePointCloud {
public:
    explicit RenderableInterpolatedPoints(const Dictionary& dictionary);
    ~RenderableInterpolatedPoints() override = default;

    static openspace::Documentation Documentation();

protected:
    /**
     * Load the dataset and compute the number of interpolation steps from it. Also marks
     * the buffer as needing to be reinitialized, as its size and layout might change when
     * a new dataset is loaded.
     */
    void loadDataset() override;

    void initializeShadersAndGlExtras() override;
    void deinitializeShaders() override;
    void setExtraUniforms(const RenderData& data) override;
    void preUpdate() override;

    int nAttributesPerPoint() const override;

    bool useSplineInterpolation() const;

    /**
     * Create the rendering data for the positions for the point with the given index
     * and append that to the result. Compared to the base class, this class may require
     * 2-4 positions, depending on if spline interpolation is used or not.
     *
     * The values are computed based on the current interpolation value.
     *
     * Also, compute the maxRadius to use for setting the bounding sphere.
     */
    void addPositionDataForPoint(unsigned int index, std::vector<float>& result,
        double& maxRadius) const override;

    /**
     * Create the rendering data for the color and size data for the point with the given
     * index and append that to the result. Compared to the base class, this class require
     * 2 values per data value, to use for interpolation.
     *
     * The values are computed based on the current interpolation value.
     */
    void addColorAndSizeDataForPoint(unsigned int index,
        std::vector<float>& result) const override;

    void addOrientationDataForPoint(unsigned int index,
        std::vector<float>& result) const override;

    void initializeBufferData();
    void updateBufferData() override;

    UniformCache(
        useSpline, interpolationValue
    ) _uniformCacheInterp;

private:
    bool isAtKnot() const;
    float computeCurrentLowerValue() const;
    float computeCurrentUpperValue() const;
    std::pair<size_t, size_t> interpolationIndices(unsigned int index) const;

    struct Interpolation : public PropertyOwner {
        Interpolation();
        FloatProperty value;
        UIntProperty nSteps;

        TriggerProperty goToNextStep;
        TriggerProperty goToPrevStep;
        TriggerProperty interpolateToNextStep;
        TriggerProperty interpolateToPrevStep;
        TriggerProperty interpolateToEnd;
        TriggerProperty interpolateToStart;
        FloatProperty speed;

        BoolProperty useSpline;
    };
    Interpolation _interpolation;

    float _prevInterpolationValue = 0.f;
    bool _shouldReinitializeBufferdata = false;

    unsigned int _nObjectsInDataset = 0;
};

} // namespace openspace

#endif // __OPENSPACE_MODULE_BASE___RENDERABLEINTERPOLATEDPOINTS___H__
