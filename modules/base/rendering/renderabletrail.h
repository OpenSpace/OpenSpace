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

#ifndef __OPENSPACE_MODULE_BASE___RENDERABLETRAIL___H__
#define __OPENSPACE_MODULE_BASE___RENDERABLETRAIL___H__

#include <openspace/rendering/renderable.h>

#include <openspace/misc/managedmemoryuniqueptr.h>
#include <openspace/opengl/gl.h>
#include <openspace/opengl/uniformcache.h>
#include <openspace/properties/misc/optionproperty.h>
#include <openspace/properties/misc/stringproperty.h>
#include <openspace/properties/scalar/boolproperty.h>
#include <openspace/properties/scalar/floatproperty.h>
#include <openspace/properties/scalar/intproperty.h>
#include <openspace/properties/vector/vec3property.h>

namespace openspace {

class Translation;

/**
 * This is the base class for a trail that is drawn behind an arbitrary object. The two
 * concreate implementations are RenderableTrailOrbit, for objects that have a (roughly)
 * repeating orbit, and RenderableTrailTrajectory, for objects that are less orbit-like.
 * The main difference between two subclasses is that RenderableTrailOrbit updates itself
 * continuously, whereas RenderableTrailTrajectory precomputes the entire trail in
 * advance.
 *
 * This class is responsible for the rendering of the vertex buffer objects which are
 * filled by the subclasses. The buffers contain a list of three dimensional vectors, one
 * for each point along the line.
 *
 * Trails can be rendered either as lines, as points, or a combination of both with
 * varying colors, line thicknesses, or fading settings. If trails are rendered as points,
 * the RenderInformation's `stride` parameter determines the number of points between
 * larger points. A potential use case for this is showing the passage of time along a
 * trail by using a point separation of one hour and a subsampling of 4, you would get a
 * point every 15 minutes with every hourly point being bigger.
 *
 * The positions for each point along the trail is provided through a Translation object,
 * the type of which is specified in the dictionary that is passed to the constructor. A
 * typical implementation of Translation used for the trail would be a SpiceTranslation.
 */
class RenderableTrail : public Renderable {
public:
    struct Appearance : PropertyOwner {
        Appearance();

        /// Specifies the base color of the line before fading
        Vec3Property lineColor;
        /// Settings that enables or disables the line fading
        BoolProperty useLineFade;
        /// Line width for the line rendering part
        FloatProperty lineWidth;
        /// Point size for the point rendering part
        IntProperty pointSize;
        /// The option determining which rendering method to use
        OptionProperty renderingModes;
        /// Specifies how much of the orbit should have a trail
        FloatProperty lineLength;
        /// Specifies how much of the trail should be faded
        FloatProperty lineFadeAmount;
    };

    /// The start and end time of the range that the trail is computed for. These are
    /// shared by the subclasses, which differ in whether the range is required or not
    static constexpr StringPropertyInfo StartTimeInfo = {
        .identifier = "StartTime",
        .name = "Start time",
        .description = "The start time for the range of this trail. The date must be in "
            "ISO 8601 format: YYYY MM DD HH:mm:ss.xxx.",
        .visibility = Visibility::AdvancedUser
    };

    static constexpr StringPropertyInfo EndTimeInfo = {
        .identifier = "EndTime",
        .name = "End time",
        .description = "The end time for the range of this trail. The date must be in "
            "ISO 8601 format: YYYY MM DD HH:mm:ss.xxx.",
        .visibility = Visibility::AdvancedUser
    };

    ~RenderableTrail() override = default;

    void initialize() override;
    void initializeGL() override;
    void deinitializeGL() override;

    /**
     * The render method will set up the shader information and then render the
     * information contained in the `_renderInformation` using the provided \p data.
     *
     * \param data The data that is necessary to render this Renderable
     * \param rendererTask A place to store render tasks from this Renderable
     */
    void render(const RenderData& data, RendererTasks& rendererTask) override;

protected:
    explicit RenderableTrail(const Dictionary& dictionary);

    /**
     * Get the trail position for a given time from the Translation object. The position
     * will be in the local coordinate system of the renderable.
     *
     * \param time The time for which to get the position
     * \return The position of the trail at the given time, in the local coordinate system
     */
    glm::dvec3 translationPosition(Time time) const;

    static openspace::Documentation Documentation();

    /// The number of consecutive vertices that share one anchor position
    static constexpr int ChunkSize = 32;

    /// The backend storage for the vertex buffer object containing all points for this
    /// trail. Each vertex is stored as an offset from the anchor of its chunk in
    /// `_anchors`, which keeps the offsets small enough for float precision
    std::vector<glm::vec3> _vertexArray;

    /// Double precision copy of the trail points. Used to compute the offsets stored in
    /// `_vertexArray`
    std::vector<glm::dvec3> _positions;

    /// One anchor per chunk of `ChunkSize` vertices, in the local coordinates of the
    /// trail
    std::vector<glm::dvec3> _anchors;

    /// The index array that is potentially used in the draw call. If this is empty, no
    /// element draw call is used
    std::vector<unsigned int> _indexArray;

    /// The Translation object that provides the position of the individual trail points
    mm_unique_ptr<Translation> _translation;

    /// The start time of the trail
    StringProperty _startTime;
    /// The end time of the trail
    StringProperty _endTime;

    /// The start and end time in j2000 seconds, or 0 if the time is not set. These are
    /// converted from the properties by `updateTimeRange`, which has to be called when
    /// the trail is resampled
    double _startJ2000 = 0.0;
    double _endJ2000 = 0.0;

    /// Dirty flag that determines whether the trail needs to be resampled. Set when the
    /// translation, the start time or the end time changes
    bool _needsFullSweep = true;

    /**
     * The RenderInformation contains information filled in by the concrete subclasses to
     * be used by this class.
     */
    struct RenderInformation {
        enum class VertexSorting {
            /// Newer vertices have a lower index than older ones
            NewestFirst = 0,
            /// Older vertices have a lower index than newer ones
            OldestFirst,
            /// No ordering in the vertices; no fading applied
            NoSorting
        };
        /// The first element in the vertex buffer to be rendered
        GLint first = 0;
        /// The number of values to be rendered
        GLsizei count = 0;
        /// The stride between 'major' points in the array
        int stride = 1;
        /// Sorting of the vertices; required for correct fading
        VertexSorting sorting = VertexSorting::NoSorting;

        /// Shader storage buffer with the `_anchors`, three doubles per chunk. The
        /// position of a vertex is the anchor of its chunk plus the stored offset
        GLuint _anchorBuffer = 0;

        /// The vertex array object for this RenderInformation
        GLuint _vao = 0;
        /// The main vertex buffer object
        GLuint _vbo = 0;
        /// The optional index buffer object
        GLuint _ibo = 0;
    };

    /**
     * Creates the vertex array object, the vertex buffer and the anchor buffer of
     * `_renderInformation`. The optional index buffer is not created.
     */
    void createBuffers();

    /**
     * Deletes all buffers and the vertex array object of `_renderInformation`.
     */
    void deleteBuffers();

    /**
     * Makes \p anchor the anchor of \p chunk and recomputes the offsets of its vertices
     * from `_positions`.
     *
     * \param chunk The index of the chunk
     * \param anchor The new anchor position in the local coordinates of the trail
     */
    void rebaseChunk(int chunk, const glm::dvec3& anchor);

    /**
     * Resizes `_vertexArray` and `_anchors` to fit `_positions` and anchors every chunk
     * at its mid-point.
     */
    void rebaseAllChunks();

    /**
     * Converts `_startTime` and `_endTime` to j2000 seconds, each one if it is set. This
     * is done when the trail is resampled, as the conversion is not needed more often.
     */
    void updateTimeRange();

    /**
     * Sets the bounding sphere to the extent of `_positions`.
     */
    void updateBoundingSphere();

    /**
     * Uploads all vertices and anchors to the GPU.
     *
     * \param usage The OpenGL usage hint of the buffers
     */
    void uploadAll(GLenum usage);

    /**
     * Uploads the vertices and the anchor of \p chunk to the GPU.
     *
     * \param chunk The index of the chunk
     */
    void uploadChunk(int chunk);

    /// Information about the vertices to render
    RenderInformation _renderInformation;

    /// The vertex whose position is replaced by `_headPosition` when rendering, or -1 if
    /// no vertex is replaced. This is the vertex that connects the trail to the object,
    /// which needs a precision that the float offsets in `_vertexArray` can't give
    int _headVertex = -1;
    /// The position of `_headVertex` in the local coordinates of the trail
    glm::dvec3 _headPosition = glm::dvec3(0.0);

private:
    Appearance _appearance;

    /// Program object used to render the data stored in RenderInformation
    opengl::ProgramObject* _programObject = nullptr;
    UniformCache(opacity, modelViewTransform, projectionTransform, color, useLineFade,
        lineLength, lineFadeAmount, vertexSortingMethod, idOffset, nVertices, stride,
        pointSize, renderPhase, viewport, lineWidth, chunkSize, headVertex,
        headPosition
    ) _uniformCache;
};

} // namespace openspace

#endif // __OPENSPACE_MODULE_BASE___RENDERABLETRAIL___H__
