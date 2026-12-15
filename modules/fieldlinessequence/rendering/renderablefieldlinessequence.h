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

#ifndef __OPENSPACE_MODULE_FIELDLINESSEQUENCE___RENDERABLEFIELDLINESSEQUENCE___H__
#define __OPENSPACE_MODULE_FIELDLINESSEQUENCE___RENDERABLEFIELDLINESSEQUENCE___H__

#include <openspace/rendering/renderable.h>

#include <modules/fieldlinessequence/util/commons.h>
#include <modules/fieldlinessequence/util/fieldlinesstate.h>
#include <openspace/properties/misc/optionproperty.h>
#include <openspace/properties/misc/stringproperty.h>
#include <openspace/properties/misc/triggerproperty.h>
#include <openspace/properties/scalar/boolproperty.h>
#include <openspace/properties/scalar/floatproperty.h>
#include <openspace/properties/scalar/intproperty.h>
#include <openspace/properties/vector/vec2property.h>
#include <openspace/properties/vector/vec4property.h>
#include <openspace/rendering/transferfunction.h>
#include <openspace/util/dynamicfilesequencedownloader.h>
#include <deque>
#include <memory>
#include <optional>
#include <string>
#include <variant>
#include <vector>

namespace openspace {

class opengl::ProgramObject;

class RenderableFieldlinesSequence : public Renderable {
public:
    enum class LoadingType {
        StaticLoading,
        DynamicDownloading
    };

    enum class SourceFileType {
        Cdf,
        Json,
        Osfls
    };

    // Used to determine if lines should be colored uniformly or by some data variable
    enum class ColorMethod {
        Uniform,
        ByQuantity
    };

    explicit RenderableFieldlinesSequence(const Dictionary& dictionary);
    void initialize() override;
    void initializeGL() override;
    void deinitializeGL() override;

    void render(const RenderData& data, RendererTasks& rendererTask) override;
    void update(const UpdateData& data) override;
    void updateDynamicDownloading(double currentTime, double deltaTime);
    void firstUpdate();
    void computeSequenceEndTime();

    static openspace::Documentation Documentation();

    struct File {
        enum class FileStatus {
            Downloaded,
            Loaded
        };
        FileStatus status;
        std::filesystem::path path;
        // Assume timestamp is -1 until FileStatus is = Loaded
        double timestamp = -1.0;
        FieldlinesState state;
    };

private:
    using DataRange = std::optional<glm::vec2>;

    void setModelDependentConstants();

    int updateActiveIndex(double currentTime);

    void staticallyLoadFiles(const std::optional<std::filesystem::path>& seed,
        const std::optional<std::string>& traceVariable);
    void updateRangesFromData(const FieldlinesState& state);

    std::deque<File> _files;

    /**
     * The function loads the file in the sense that it creates the FieldlineState object
     *  in the File object. The function also deletes the oldest file if the loadedFiles
     *  queue is full.
     */
    void loadFile(File& file);
    void trackOldest(File& file);

    /// Not optional, but initialized with osfls because that is what we expect to be used
    SourceFileType _inputFileType = SourceFileType::Osfls;
    /// Static Loading on default if not specified
    LoadingType _loadingType = LoadingType::StaticLoading;
    /// path to directory with seed point files
    std::filesystem::path _seedPointDirectory;
    /// Which tracing variable to trace. Often 'b' is for magnetic field
    std::string _tracingVariable;
    /// Extra variables such as rho, p or t for density, pressure or temperature
    std::vector<std::string> _extraVars;
    float _manualTimeOffset = 0.0;
    /// Estimated / calculated end of sequence
    double _sequenceEndTime = 0.0;
    /// If there's just one state it should never disappear
    bool _renderForever = true;
    bool _inInterval = false;

    /// Data ID that corresponds to what dataset to use if using DynamicDownloading
    int _dataID;
    /// Number of files to queue up at a time
    size_t _nFilesToQueue = 10;
    /// To keep track of oldest file
    std::deque<File*> _loadedFiles;
    /// The max number of files loaded at once
    size_t _maxLoadedFiles = 100;
    std::string _infoURL;
    std::string _dataURL;
    /// DynamicFileSequenceDownloader downloads and updates renderable field lines with
    /// field lines downloaded from the web
    std::unique_ptr<DynamicFileSequenceDownloader> _dynamicFileDownloader;

    /// In setup it is used to scale JSON coordinates. During runtime it is used to scale
    /// domain limits
    float _scalingFactor = 1.f;
    Model _model = Model::Invalid;
    int _activeIndex = -1;
    bool _atLeastOneFileLoaded = false;

    bool _isLoadingStateFromDisk = false;

    std::unique_ptr<opengl::ProgramObject> _shaderProgram;

    /// OpenGL Vertex Array Object
    GLuint _vao = 0;
    /// OpenGL Vertex Buffer Object containing the extraQuantity values used for coloring
    /// the lines
    GLuint _vboColor = 0;
    /// OpenGL Vertex Buffer Object containing the extraQuantity values used for masking
    /// out segments of the lines
    GLuint _vboMasking = 0;
    /// OpenGL Vertex Buffer Object containing the vertex positions
    GLuint _vboPosition = 0;

    // Value ranges for the dataset columns, used for coloring and filtering
    std::vector<DataRange> _dataRanges;

    // Spatial bounds for the dataset
    struct DatasetBounds {
        bool hasBounds = false;
        glm::dvec3 min = glm::dvec3(0.0);
        glm::dvec3 max = glm::dvec3(0.0);
        double maxRadius = 0.0;
    } _datasetBounds;

    struct Color : public PropertyOwner {
        Color(const Dictionary& dictionary, const std::vector<DataRange>& dataRanges);

        /// Uniform/transfer function/topology?
        OptionProperty method;

        /// Index of the extra quantity to color lines by
        OptionProperty quantity;
        /// Used to save property for later initialization, because firstUpdate needs to
        /// run first, to populate _colorQuantity with options
        int quantityTemp = 0;

        /// Color table/transfer function selected min and max range
        Vec2Property selectedRange;

        /// Color table/transfer function for "By Quantity" coloring
        StringProperty colormapPath;

        /// Uniform Field Line Color
        Vec4Property uniformColor;

        bool shouldUpdateBuffer = false;

        /// Transfer function used to color lines when _pColorMethod is set to BY_QUANTITY
        std::unique_ptr<TransferFunction> transferFunction;

        void initializeColorMappings(const std::vector<std::string>& quantityNames);
        void updateRange();
        void updateSelection();

    private:
        struct QuantityColorMapping {
            std::variant<std::string, int> key;
            std::optional<std::filesystem::path> path;
            DataRange range;
        };
        std::vector<QuantityColorMapping> _configuredColorMappings;
        std::vector<std::filesystem::path> _colorTablePaths;
        std::vector<DataRange> _storedRanges;
        const std::vector<DataRange>& _dataRanges;
        DataRange _minMaxRange;
        bool _isUpdatingRangeInternally = false;
    } _color;

    struct BoundsFilter : public PropertyOwner {
        BoundsFilter(const Dictionary& dictionary, const DatasetBounds& datasetBounds);

        BoolProperty enabled;
        Vec2Property x;
        Vec2Property y;
        Vec2Property z;
        Vec2Property r;
        TriggerProperty reset;

        void updateRangesFromData();

    private:
        const DatasetBounds& _datasetBounds;
        bool _isUpdatingFromData = false;

        // Keep configured or user-edited bounds when the dataset bounds change
        bool _xEdited = false;
        bool _yEdited = false;
        bool _zEdited = false;
        bool _rEdited = false;
    };

    struct ValueFilter : public PropertyOwner {
        ValueFilter(const Dictionary& dictionary,
            const std::vector<DataRange>& dataRanges);

        BoolProperty enabled;
        OptionProperty quantity;
        Vec2Property range;

        std::optional<std::string> quantityTemp;
        bool isDirty = false;

        void initializeRanges(const std::vector<std::string>& quantityNames);
        void updateFilterRange();

    private:
        struct QuantityRangeOption {
            std::variant<std::string, int> key;
            DataRange range;
        };
        std::vector<QuantityRangeOption> _configuredRangeOptions;
        DataRange _initialRange;

        // Stored ranges to use when switching quantity, from configured options in asset
        std::vector<DataRange> _storedRanges;

        const std::vector<DataRange>& _dataRanges;

        // Keep track if range is being updated by user or by option switch
        bool _isUpdatingRangeInternally = false;
    };

    struct Filter : public PropertyOwner {
        Filter(const Dictionary& dictionary,
            const std::vector<DataRange>& dataRanges,
            const DatasetBounds& datasetBounds);

        ValueFilter value;
        BoundsFilter bounds;
    } _filter;

    struct AnimatedFlow : public PropertyOwner, public Fadeable {
        explicit AnimatedFlow(const Dictionary& dictionary);
        BoolProperty enabled;
        /// Simulated particles' color
        Vec4Property color;
        /// Size of simulated flow particles
        IntProperty particleSize;
        /// Spacing between simulated flow particles
        IntProperty particleSpacing;
        /// Toggle flow direction (forwards/backwards)
        BoolProperty reversed;
        /// Speed of simulated flow
        IntProperty speed;
    } _animatedFlow;

    BoolProperty _useAdditiveBlending;
    /// Line width for the line rendering part
    FloatProperty _lineWidth;
    /// Button which executes a time jump to start of sequence
    TriggerProperty _jumpToStart;
    BoolProperty _saveDownloadsOnShutdown;

    bool _isFirstLoad = true;
};

} // namespace openspace

#endif // __OPENSPACE_MODULE_FIELDLINESSEQUENCE___RENDERABLEFIELDLINESSEQUENCE___H__
