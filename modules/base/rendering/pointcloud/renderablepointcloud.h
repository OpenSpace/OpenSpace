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

#ifndef __OPENSPACE_MODULE_BASE___RENDERABLEPOINTCLOUD___H__
#define __OPENSPACE_MODULE_BASE___RENDERABLEPOINTCLOUD___H__

#include <openspace/rendering/renderable.h>

#include <modules/base/rendering/pointcloud/sizemappingcomponent.h>
#include <openspace/data/dataloader.h>
#include <openspace/data/datamapping.h>
#include <openspace/glm.h>
#include <openspace/opengl/gl.h>
#include <openspace/opengl/texture.h>
#include <openspace/opengl/uniformcache.h>
#include <openspace/properties/misc/optionproperty.h>
#include <openspace/properties/misc/stringproperty.h>
#include <openspace/properties/scalar/boolproperty.h>
#include <openspace/properties/scalar/floatproperty.h>
#include <openspace/properties/scalar/uintproperty.h>
#include <openspace/properties/vector/vec2property.h>
#include <openspace/properties/vector/vec3property.h>
#include <openspace/rendering/colormappingcomponent.h>
#include <openspace/rendering/labelscomponent.h>
#include <openspace/util/distanceconversion.h>
#include <array>
#include <filesystem>
#include <memory>
#include <string>
#include <unordered_map>

namespace openspace {

struct TextureFormat {
    glm::uvec2 resolution;
    opengl::Texture::Format format;
    GLenum internalFormat;

    friend bool operator==(const TextureFormat& l, const TextureFormat& r);
};
struct TextureFormatHash {
    size_t operator()(const TextureFormat& k) const;
};

/**
 * This class describes a point cloud renderable that can be used to draw billboarded
 * points based on a data file with 3D positions. Alternatively the points can also be
 * colored and sized based on a separate column in the data file.
 */
class RenderablePointCloud : public Renderable {
public:
    explicit RenderablePointCloud(const Dictionary& dictionary);
    ~RenderablePointCloud() override = default;

    void initialize() override;
    void initializeGL() override;
    void deinitializeGL() override;

    void render(const RenderData& data, RendererTasks& rendererTask) override;
    void update(const UpdateData& data) override;

    static openspace::Documentation Documentation();

protected:
    enum class TextureInputMode {
        Single = 0,
        Multi,
        Other // For subclasses that need to handle their own texture
    };

    virtual void initializeShadersAndGlExtras();
    virtual void deinitializeShaders();
    virtual void setExtraUniforms(const RenderData& data);
    virtual void preUpdate();

    glm::dvec3 transformedPosition(const dataloader::Dataset::Entry& e) const;
    glm::quat orientationQuaternion(const dataloader::Dataset::Entry& e) const;

    virtual int nAttributesPerPoint() const;

    /**
     * Helper function to buffer the vertex attribute with the given name and number of
     * values. Assumes that the value is a float value.
     *
     * \return The updated offset after this attribute is added
     */
    int bufferVertexAttribute(const std::string& name, GLint nValues,
        int offset, int bindingIndex) const;

    virtual void updateBufferData();
    void updateSpriteTexture();

    /**
     * Find the index of the currently chosen color parameter in the dataset.
     */
    int currentColorParameterIndex() const;

    /**
     * Find the index of the currently chosen size parameter in the dataset.
     */
    int currentSizeParameterIndex() const;

    bool hasColorData() const;
    bool hasSizeData() const;
    bool hasVelocityData() const;
    bool hasMultiTextureData() const;
    bool useOrientationData() const;

    /**
     * True if per-point RGB colors are configured (via Coloring.RGB) and all three color
     * columns were found in the loaded dataset.
     */
    bool hasPointColorData() const;

    /**
     * Load (or reload) the dataset from _dataFile and update all derived state (number of
     * data points, orientation data, scale exponent, color column indices, color map and
     * labels). Marks the buffer data as dirty.
     */
    virtual void loadDataset();

    /**
     * Resolve the data column indices for the configured per-point RGB color columns.
     */
    void resolvePointColorIndices();

    /**
    * Resolve the data column indices for the configured velocity columns.
    */
    void resolveVelocityIndices();

    /**
     * Callback for changes to the File property. Reloading the dataset is deferred until
     * after initialize() has run.
     */
    void onFilePropertyChanged();

    virtual void addPositionDataForPoint(unsigned int index, std::vector<float>& result,
        double& maxRadius) const;
    virtual void addColorAndSizeDataForPoint(unsigned int index,
        std::vector<float>& result) const;
    virtual void addOrientationDataForPoint(unsigned int index,
        std::vector<float>& result) const;
    virtual void addVelocityDataForPoint(unsigned int index,
        std::vector<float>& velocities) const;

    std::vector<float> createDataSlice();
    virtual void configureAdditionalVBOs(const std::vector<unsigned int>& drawOrder);

    /**
     * A function that subclasses could override to initialize their own textures to
     * use for rendering, when the `_textureMode` is set to Other.
     */
    virtual void initializeCustomTexture();
    void initializeSingleTexture();
    void initializeMultiTextures();
    void clearTextureDataStructures();

    void loadTexture(const std::filesystem::path& path, int index);

    void initAndAllocateTextureArray(unsigned int textureId,
        const TextureFormat& format, size_t nLayers);

    void fillAndUploadTextureLayer(unsigned int textureId, unsigned int arrayindex,
        unsigned int layer, size_t textureIndex, const TextureFormat& format,
        const std::vector<std::byte>& pixelData);

    void generateArrayTextures();

    float computeDistanceFadeValue(const RenderData& data) const;

    void renderPoints(const RenderData& data, const glm::dmat4& modelMatrix,
        const glm::dvec3& orthoRight, const glm::dvec3& orthoUp, float fadeInVariable);

    bool _dataIsDirty = true;
    bool _spriteTextureIsDirty = false;
    bool _cmapIsDirty = true;

    bool _hasSpriteTexture = false;
    bool _hasDataFile = false;
    bool _hasColorMapFile = false;
    bool _hasDatavarSize = false;
    bool _hasLabels = false;

    struct SizeSettings : PropertyOwner {
        explicit SizeSettings(const Dictionary& dictionary);

        std::unique_ptr<SizeMappingComponent> sizeMapping;

        FloatProperty scaleExponent;
        FloatProperty scaleFactor;

        BoolProperty useMaxSizeControl;
        FloatProperty maxAngularSize;
    };
    SizeSettings _sizeSettings;

    struct ColorSettings : PropertyOwner {
        explicit ColorSettings(const Dictionary& dictionary);
        Vec3Property pointColor;
        BoolProperty hasPointColorData;
        std::unique_ptr<ColorMappingComponent> colorMapping;
        BoolProperty enableOutline;
        Vec3Property outlineColor;
        FloatProperty outlineWidth;
        OptionProperty outlineStyle;
        BoolProperty applyCmapToOutline;
    };
    ColorSettings _colorSettings;

    struct Fading : PropertyOwner {
        explicit Fading(const Dictionary& dictionary);
        Vec2Property fadeInDistances;
        BoolProperty enabled;
        BoolProperty invert;
    };
    Fading _fading;

    BoolProperty _useAdditiveBlending;
    BoolProperty _useRotation;

    BoolProperty _drawElements;
    OptionProperty _renderOption;

    UIntProperty _nDataPoints;
    BoolProperty _hasOrientationData;

    struct TextureOwner : PropertyOwner {
        TextureOwner();

        BoolProperty enabled;
        BoolProperty allowCompression;
        BoolProperty useAlphaChannel;
        StringProperty spriteTexturePath;
        StringProperty inputMode;
    };
    TextureOwner _texture;
    TextureInputMode _textureMode = TextureInputMode::Single;
    std::filesystem::path _texturesDirectory;

    opengl::ProgramObject* _program = nullptr;

    UniformCache(
        cameraViewMatrix, projectionMatrix, modelMatrix, cameraPosition, cameraLookUp,
        renderOption, maxAngularSize, color, opacity, scaleExponent, scaleFactor, up,
        right, fadeInValue, hasSpriteTexture, spriteTexture, useTextureAlpha, useColorMap,
        colorMapTexture, cmapRangeMin, cmapRangeMax, nanColor, useNanColor,
        hideOutsideRange, enableMaxSizeControl, aboveRangeColor, useAboveRangeColor,
        belowRangeColor, useBelowRangeColor, hasDvarScaling, dvarScaleFactor,
        enableOutline, outlineColor, outlineWeight, outlineStyle, useCmapOutline,
        aspectRatioScale, useOrientationData, usePointColor
    ) _uniformCache;

    UniformCache(useProperMotion, diffTime) _properMotionUniforms;

    std::filesystem::path _dataFile;

    StringProperty _fileProperty;
    bool _datasetInitialized = false;
    bool _pointColorConfigured = false;
    std::array<std::string, 3> _pointColorColumns;
    std::array<int, 3> _pointColorIndices = { -1, -1, -1 };

    std::array<int, 3> _velocityIndices = { -1, -1, -1 };

    DistanceUnit _unit = DistanceUnit::Parsec;

    bool _useCaching = true;
    bool _shouldComputeScaleExponent = false;
    bool _createLabelsFromDataset = false;
    bool _skipFirstDataPoint = false;

    dataloader::Dataset _dataset;
    dataloader::DataMapping _dataMapping;

    std::unique_ptr<LabelsComponent> _labels;

    glm::dmat4 _transformationMatrix = glm::dmat4(1.0);

    GLuint _vao = 0;
    GLuint _vbo = 0;
    GLuint _velocityVbo = 0;

    /// List of (unique) loaded textures. The other maps refer to the index in this vector
    std::vector<std::unique_ptr<opengl::Texture>> _textures;
    std::unordered_map<std::string, size_t> _textureNameToIndex;

    /// Texture index in dataset to index in vector of textures
    std::unordered_map<int, size_t> _indexInDataToTextureIndex;

    /// Resolution/format to index in textures vector (used to generate one texture array
    /// per unique format)
    std::unordered_map<TextureFormat, std::vector<size_t>, TextureFormatHash>
        _textureMapByFormat;

    // One per resolution above
    struct TextureArrayInfo {
        GLuint renderId;
        GLint startOffset = -1;
        int nPoints = -1;
        glm::vec2 aspectRatioScale = glm::vec2(1.f);
    };
    std::vector<TextureArrayInfo> _textureArrays;

    struct TextureId {
        unsigned int arrayId;
        unsigned int layer;
    };
    std::unordered_map<size_t, TextureId> _textureIndexToArrayMap;

    struct VelocityVBOLayout {
        float vx;
        float vy;
        float vz;
    };
};

} // namespace openspace

#endif // __OPENSPACE_MODULE_BASE___RENDERABLEPOINTCLOUD___H__
