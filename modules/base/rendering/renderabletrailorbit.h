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

#ifndef __OPENSPACE_MODULE_BASE___RENDERABLETRAILORBIT___H__
#define __OPENSPACE_MODULE_BASE___RENDERABLETRAILORBIT___H__

#include <modules/base/rendering/renderabletrail.h>

#include <openspace/properties/scalar/doubleproperty.h>
#include <openspace/properties/scalar/intproperty.h>

namespace openspace {

/**
 * This concrete implementation of a RenderableTrail renders an updated trail behind an
 * object that is likely to have an orbit-like path. However, this is not required and
 * this class can render any kind of trail as long as it's individual positions can be
 * dynamically queried at runtime. This class always renders a number of points equal to
 * the _resolution number. If the time progresses, old points are discarded and new points
 * are rendered. Each of these fixed points are fixed time steps apart, where as the most
 * current point is floating and updated every frame. The _period determines the length of
 * the trail (the distance between the newest and oldest point being _period days).
 */
class RenderableTrailOrbit : public RenderableTrail {
public:
    explicit RenderableTrailOrbit(const Dictionary& dictionary);

    void initializeGL() override;
    void deinitializeGL() override;

    void update(const UpdateData& data) override;

    static openspace::Documentation Documentation();

private:
	enum PhaseType {
		Pre = 0,
        Beginning,
	    Normal,
        Ending,
	    Post
	};

    /**
     * Performs a full sweep of the orbit and fills the entire vertex buffer object.
     *
     * \param time The current time up to which the full sweep should be performed
     */
    void fullSweep(double time);

    /**
     * Stores \p position in \p slot. If the chunk of \p slot is not the one that was
     * written to most recently, its anchor is stale and likely far from \p position. The
     * chunk is then re-anchored at \p position, which keeps the points written next to
     * it precise. This is used both for permanent points and for the floating head.
     *
     * \param slot The index in the vertex buffer
     * \param position The position in the local coordinates of the trail
     */
    void writeVertex(int slot, const glm::dvec3& position);

    /**
     * Makes \p anchor the anchor of \p chunk and recomputes the offsets of its vertices.
     *
     * \param chunk The index of the chunk
     * \param anchor The new anchor position in the local coordinates of the trail
     */
    void rebaseChunk(int chunk, const glm::dvec3& anchor);

    /**
     * This structure is returned from the #updateTrails method and gives information
     * about which parts of the vertex array to update.
     */
    struct UpdateReport {
        /// The entire array was touched in the update
        static constexpr int All = 0;

        /// If `true` the floating point needs to be updated
        bool floatingPointNeedsUpdate;

        /// If `true` at least one of their permanent point were touched
        bool permanentPointsNeedUpdate;

        /// Returns the number of fixed points that were touched in the update method. If
        /// this value is negative, the newest values were replaced, if positive the
        /// oldest
        int nUpdated;
    };

    /**
     * Updates the trail based on the new incoming UpdateData information. This function
     * might update an arbitrary number of values in the vertex buffer and returns an
     * UpdateReport that will tell the #update method how many values were modified.
     *
     * \param data The UpdateData struct that comes from the #update method
     * \return The UpdateReport containing information which array parts were touched
     */
    UpdateReport updateTrails(const UpdateData& data);

    /**
    * Determines which type of render phase the trail is in. Result depends is
    * calculated based on ingame time, start time and end time.
    *
    * \param time The current ingame time in j2000 epoch
    * \return Pre, Beginning, Normal, End or Post
    */
    PhaseType trailPhase(double time);

    /// Determines if trail length should be forced to be one orbital period in length
    BoolProperty _forceFullOrbitTrail;
    /// Only shows full trail orbit trail between StartTime and EndTime
    BoolProperty _limitToTimeRange;
    /// The start time of the trail
    StringProperty _startTime;
    /// The end time of the trail
    StringProperty _endTime;
    /// The orbital period of the RenderableTrail in days
    DoubleProperty _period;
    /// The number of points that should be sampled between _period and now
    IntProperty _resolution;

    /// A dirty flag that determines whether a full sweep (recomputing of all values) is
    /// necessary
    bool _needsFullSweep = true;
    /// A dirty flag to determine whether the index buffer needs to be regenerated and
    /// then reuploaded
    bool _indexBufferDirty = true;
	/// Previous phase such that we can track transitions to other phases
	PhaseType _previousPhase = PhaseType::Normal;

    /// The time stamp of the oldest point in the array
    double _firstPointTime = 0.0;
    /// The time stamp of the newest fixed point in the array
    double _lastPointTime = 0.0;
    /// The time stamp of when the last valid trail was generated
    double _previousTime = 0.0;

    /// The number of consecutive vertices that share one anchor position
    static constexpr int ChunkSize = 32;
    /// Double precision copy of the trail points, used to recompute chunk offsets
    std::vector<glm::dvec3> _positions;
    /// One anchor per chunk. `_vertexArray` stores each vertex relative to its anchor
    std::vector<glm::dvec3> _anchors;
    /// Chunks whose vertices and anchor need to be uploaded in the next update
    std::vector<int> _dirtyChunks;
    /// The chunk that was written to most recently, by a permanent point or by the
    /// floating head. Its anchor is close to the newest points, so a write into any other
    /// chunk re-anchors that chunk
    int _recentChunk = -1;
};

} // namespace openspace

#endif // __OPENSPACE_MODULE_BASE___RENDERABLETRAILORBIT___H__
