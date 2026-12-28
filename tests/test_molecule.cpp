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

#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>

#ifdef OPENSPACE_MODULE_MOLECULE_ENABLED

#include <modules/molecule/src/animation.h>
#include <modules/molecule/src/coloring.h>
#include <modules/molecule/src/framecache.h>
#include <modules/molecule/src/lighting.h>
#include <modules/molecule/src/molecularsystem.h>
#include <modules/molecule/src/moleculerenderer.h>
#include <modules/molecule/src/representation.h>
#include <openspace/camera/camera.h>
#include <openspace/filesystem/filesystem.h>
#include <openspace/misc/defer.h>
#include <openspace/misc/exception.h>
#include <openspace/util/threadpool.h>
#include <core/md_allocator.h>
#include <core/md_bitset.h>
#include <md_filter.h>
#include <algorithm>
#include <array>
#include <filesystem>
#include <format>
#include <fstream>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <thread>

using namespace openspace;
using namespace molecule;

namespace {
    // Two glycines in chain A and a water molecule in chain B
    constexpr std::string_view Structure =
R"(ATOM      1  N   GLY A   1       0.000   0.000   0.000  1.00  0.00           N
ATOM      2  CA  GLY A   1       1.458   0.000   0.000  1.00  0.00           C
ATOM      3  C   GLY A   1       2.009   1.420   0.000  1.00  0.00           C
ATOM      4  O   GLY A   1       1.251   2.390   0.000  1.00  0.00           O
ATOM      5  N   GLY A   2       3.332   1.536   0.000  1.00  0.00           N
ATOM      6  CA  GLY A   2       3.988   2.839   0.000  1.00  0.00           C
ATOM      7  C   GLY A   2       5.504   2.693   0.000  1.00  0.00           C
ATOM      8  O   GLY A   2       6.030   1.580   0.000  1.00  0.00           O
TER
HETATM    9  O   HOH B   3      20.000  20.000  20.000  1.00  0.00           O
HETATM   10  H1  HOH B   3      20.957  20.000  20.000  1.00  0.00           H
HETATM   11  H2  HOH B   3      19.760  20.927  20.000  1.00  0.00           H
END
)";
    constexpr int NumAtoms = 11;
    constexpr int NumFrames = 40;

    // Each test uses its own folder, as mdlib stores an index next to the trajectories
    std::filesystem::path testFolder(std::string_view name) {
        std::filesystem::path folder = absPath("${TEMPORARY}/molecule") / name;
        std::filesystem::remove_all(folder);
        std::filesystem::create_directories(folder);
        return folder;
    }

    std::filesystem::path writeStructure(const std::filesystem::path& folder) {
        std::filesystem::path path = folder / "structure.pdb";
        std::ofstream(path) << Structure;
        return path;
    }

    // The x coordinate of all atoms is the index of the frame
    std::filesystem::path writeTrajectory(const std::filesystem::path& folder,
                                          int numAtoms)
    {
        std::filesystem::path path = folder / "trajectory.xyz";
        std::ofstream file = std::ofstream(path);
        for (int i = 0; i < NumFrames; i++) {
            file << std::format("{}\nFrame {}\n", numAtoms, i);
            for (int j = 0; j < numAtoms; j++) {
                file << std::format("C {:.3f} {:.3f} 0.000\n", 1.f * i, 1.5f * j);
            }
        }
        return path;
    }

    // The transformations of the viewports, as they are used for stereo and for domes
    std::vector<glm::mat4> viewportTransformations() {
        constexpr glm::vec3 X = glm::vec3(1.f, 0.f, 0.f);
        constexpr glm::vec3 Y = glm::vec3(0.f, 1.f, 0.f);
        const glm::mat4 left = glm::translate(glm::mat4(1.f), 0.0325f * X);
        const glm::mat4 right = glm::translate(glm::mat4(1.f), -0.0325f * X);
        std::vector<glm::mat4> result;
        for (const glm::mat4& eye : { left, right }) {
            result.push_back(eye);
            result.push_back(glm::rotate(glm::mat4(1.f), glm::radians(45.f), Y) * eye);
            result.push_back(glm::rotate(glm::mat4(1.f), glm::radians(-45.f), Y) * eye);
            result.push_back(glm::rotate(glm::mat4(1.f), glm::radians(90.f), X) * eye);
            result.push_back(glm::rotate(glm::mat4(1.f), glm::radians(-90.f), X) * eye);
            result.push_back(glm::rotate(glm::mat4(1.f), glm::radians(180.f), Y) * eye);
        }
        return result;
    }

    void checkEqual(const glm::dvec3& a, const glm::dvec3& b) {
        CHECK(glm::distance(a, b) < 1e-5);
    }

    size_t numSelectedAtoms(const MolecularSystem& system, std::string_view filter) {
        const md_filter_context_t context = {
            .sys = &system.system(),
            .state = &system.initialState(),
            .ir = nullptr,
            .atoms = nullptr
        };
        md_bitset_t selection = {};
        const md_filter_result_t result = md_filter(
            &selection,
            md_str_t { filter.data(), filter.size() },
            &context,
            md_get_heap_allocator()
        );
        const size_t count = md_bitset_count(selection);
        md_bitset_free(&selection, md_get_heap_allocator());
        CHECK(result.success);
        return count;
    }
} // namespace

TEST_CASE("Molecule: Time to frame without animation", "[molecule]") {
    for (const AnimationRepeatMode mode : {
            AnimationRepeatMode::PingPong,
            AnimationRepeatMode::Wrap,
            AnimationRepeatMode::Clamp
        })
    {
        CHECK(timeToFrame(12.5, 0, mode) == 0.0);
        CHECK(timeToFrame(12.5, 1, mode) == 0.0);
        CHECK(timeToFrame(-12.5, 1, mode) == 0.0);
    }
}

TEST_CASE("Molecule: Time to frame ping pong", "[molecule]") {
    constexpr AnimationRepeatMode Mode = AnimationRepeatMode::PingPong;
    CHECK(timeToFrame(0.0, 5, Mode) == Catch::Approx(0.0));
    CHECK(timeToFrame(1.25, 5, Mode) == Catch::Approx(1.25));
    CHECK(timeToFrame(4.0, 5, Mode) == Catch::Approx(4.0));
    CHECK(timeToFrame(5.0, 5, Mode) == Catch::Approx(3.0));
    CHECK(timeToFrame(8.0, 5, Mode) == Catch::Approx(0.0));
    CHECK(timeToFrame(9.5, 5, Mode) == Catch::Approx(1.5));
    CHECK(timeToFrame(-1.5, 5, Mode) == Catch::Approx(1.5));
}

TEST_CASE("Molecule: Time to frame wrap", "[molecule]") {
    constexpr AnimationRepeatMode Mode = AnimationRepeatMode::Wrap;
    CHECK(timeToFrame(1.25, 5, Mode) == Catch::Approx(1.25));
    CHECK(timeToFrame(4.5, 5, Mode) == Catch::Approx(4.0));
    CHECK(timeToFrame(5.0, 5, Mode) == Catch::Approx(0.0));
    CHECK(timeToFrame(-1.5, 5, Mode) == Catch::Approx(3.5));
}

TEST_CASE("Molecule: Time to frame clamp", "[molecule]") {
    constexpr AnimationRepeatMode Mode = AnimationRepeatMode::Clamp;
    CHECK(timeToFrame(-1.5, 5, Mode) == Catch::Approx(0.0));
    CHECK(timeToFrame(1.25, 5, Mode) == Catch::Approx(1.25));
    CHECK(timeToFrame(100.0, 5, Mode) == Catch::Approx(4.0));
}

TEST_CASE("Molecule: Upcoming time", "[molecule]") {
    // At least one frame ahead in the direction of the animation
    CHECK(upcomingTime(2.5, 0.1) == Catch::Approx(3.5));
    CHECK(upcomingTime(2.5, -0.1) == Catch::Approx(1.5));
    CHECK(upcomingTime(10.0, 5.0) == Catch::Approx(15.0));
    CHECK(upcomingTime(10.0, -5.0) == Catch::Approx(5.0));
}

TEST_CASE("Molecule: Load structure", "[molecule]") {
    const std::filesystem::path file = writeStructure(testFolder("structure"));
    const std::shared_ptr<MolecularSystem> system =
        MolecularSystem::load(file, std::nullopt, ApplyPbc::No);

    CHECK(system->system().atom.count == NumAtoms);
    CHECK(system->initialState().num_atoms == NumAtoms);
    CHECK(system->initialState().xyz[1].x == Catch::Approx(1.458f));
    CHECK(system->numFrames() == 0);

    // The same file is only loaded once as long as it is in use
    CHECK(MolecularSystem::load(file, std::nullopt, ApplyPbc::No) == system);
}

TEST_CASE("Molecule: Crystal cell", "[molecule]") {
    const std::filesystem::path folder = testFolder("crystal");
    const std::filesystem::path file = folder / "crystal.pdb";
    std::ofstream(file) <<
        "CRYST1   62.650   82.430   53.530  90.00  90.00  90.00 P 1           1\n" <<
        Structure;

    const std::shared_ptr<MolecularSystem> crystal =
        MolecularSystem::load(file, std::nullopt, ApplyPbc::No);
    CHECK(crystal->initialState().unitcell.x == Catch::Approx(62.65));
    CHECK(crystal->hasCrystalCell());

    // With a trajectory, the cell is the one of the simulation
    const std::shared_ptr<MolecularSystem> simulation = MolecularSystem::load(
        file,
        writeTrajectory(folder, NumAtoms),
        ApplyPbc::No
    );
    CHECK(!simulation->hasCrystalCell());

    const std::shared_ptr<MolecularSystem> noCell =
        MolecularSystem::load(writeStructure(folder), std::nullopt, ApplyPbc::No);
    CHECK(!noCell->hasCrystalCell());
}

TEST_CASE("Molecule: Periodic boundary", "[molecule]") {
    const std::filesystem::path file = writeStructure(testFolder("boundary"));
    const std::shared_ptr<MolecularSystem> system =
        MolecularSystem::load(file, std::nullopt, ApplyPbc::No);

    // The oxygen atom of the water molecule, whose center is at 20.24 along the x axis
    constexpr int Oxygen = 8;
    md_system_state_t state = {};
    state.alloc = md_get_heap_allocator();
    REQUIRE(md_system_state_init(&state, NumAtoms));
    defer { md_system_state_free(&state); };
    std::copy_n(system->initialState().xyz, NumAtoms, state.xyz);

    // Without a cell nothing changes
    system->applyPeriodicBoundary(state);
    CHECK(state.xyz[Oxygen].x == Catch::Approx(20.f));

    // The molecule is split by the boundary, but its center is inside
    state.unitcell = md_unitcell_from_extent(20.5, 30.0, 30.0);
    system->applyPeriodicBoundary(state);
    CHECK(state.xyz[Oxygen].x == Catch::Approx(20.f));
    CHECK(state.xyz[Oxygen + 1].x == Catch::Approx(20.957f));
    CHECK(state.xyz[Oxygen + 2].x == Catch::Approx(19.76f));

    // The center is outside, so that the molecule is moved as a whole
    state.unitcell = md_unitcell_from_extent(20.1, 30.0, 30.0);
    system->applyPeriodicBoundary(state);
    CHECK(state.xyz[Oxygen].x == Catch::Approx(-0.1f));
    CHECK(state.xyz[Oxygen + 1].x == Catch::Approx(0.857f));
    CHECK(state.xyz[Oxygen + 2].x == Catch::Approx(-0.34f));
    CHECK(state.xyz[Oxygen].y == Catch::Approx(20.f));

    // The atoms of a molecule that is split are moved back together
    std::copy_n(system->initialState().xyz, NumAtoms, state.xyz);
    state.xyz[Oxygen + 1].x -= 22.f;
    state.unitcell = md_unitcell_from_extent(22.0, 30.0, 30.0);
    system->applyPeriodicBoundary(state);
    CHECK(state.xyz[Oxygen].x == Catch::Approx(20.f));
    CHECK(state.xyz[Oxygen + 1].x == Catch::Approx(20.957f));

    // The third axis is tilted, so that moving along it also changes the x coordinate
    std::copy_n(system->initialState().xyz, NumAtoms, state.xyz);
    state.unitcell = md_unitcell_from_basis_parameters(30.0, 30.0, 15.0, 0.0, 5.0, 0.0);
    system->applyPeriodicBoundary(state);
    CHECK(state.xyz[Oxygen].x == Catch::Approx(15.f));
    CHECK(state.xyz[Oxygen].y == Catch::Approx(20.f));
    CHECK(state.xyz[Oxygen].z == Catch::Approx(5.f));
}

TEST_CASE("Molecule: Load from non-ASCII path", "[molecule]") {
    const std::filesystem::path folder = testFolder("unicode") / u8"Norrk\u00F6ping";
    std::filesystem::create_directories(folder);
    const std::filesystem::path file = writeStructure(folder);
    const std::shared_ptr<MolecularSystem> system =
        MolecularSystem::load(file, std::nullopt, ApplyPbc::No);
    CHECK(system->system().atom.count == NumAtoms);
}

TEST_CASE("Molecule: Load trajectory", "[molecule]") {
    const std::filesystem::path folder = testFolder("trajectory");
    const std::shared_ptr<MolecularSystem> system = MolecularSystem::load(
        writeStructure(folder),
        writeTrajectory(folder, NumAtoms),
        ApplyPbc::No
    );
    REQUIRE(system->numFrames() == NumFrames);

    ThreadPool pool = ThreadPool(2);
    FrameCache cache = FrameCache(system, pool);
    cache.request(std::array<int64_t, 6>{ 1, 2, 3, 4, 5, 6 });

    // Twice, so that some of the frames have been replaced by others in the meantime
    for (int64_t i = 0; i < 2 * NumFrames; i++) {
        const int64_t index = i % NumFrames;
        const MolecularSystem::Frame* frame = cache.frame(index);
        REQUIRE(frame);
        REQUIRE(frame->positions.size() >= NumAtoms);
        CHECK(frame->positions[0].x == Catch::Approx(static_cast<float>(index)));
        CHECK(frame->positions[10].y == Catch::Approx(15.f));
    }
}

TEST_CASE("Molecule: Frame cache", "[molecule]") {
    const std::filesystem::path folder = testFolder("framecache");
    std::shared_ptr<MolecularSystem> system = MolecularSystem::load(
        writeStructure(folder),
        writeTrajectory(folder, NumAtoms),
        ApplyPbc::No
    );
    constexpr int64_t NumSlots = static_cast<int64_t>(FrameCache::NumSlots);
    REQUIRE(system->numFrames() > NumSlots);

    ThreadPool pool = ThreadPool(2);
    std::optional<FrameCache> cache = FrameCache(system, pool);

    // A frame stays where it is until the same number of others as slots are requested
    const MolecularSystem::Frame* first = cache->frame(0);
    REQUIRE(first);
    for (int64_t i = 1; i < NumSlots; i++) {
        CHECK(cache->frame(i) != first);
    }
    CHECK(first->positions[0].x == Catch::Approx(0.f));
    CHECK(cache->frame(0) == first);

    // Frame 1 is now the one that has not been used for the longest time
    const MolecularSystem::Frame* second = cache->frame(1);
    CHECK(cache->frame(0) == first);
    for (int64_t i = 2; i < NumSlots; i++) {
        cache->frame(i);
    }
    CHECK(cache->frame(NumSlots) == second);
    CHECK(second->positions[0].x == Catch::Approx(static_cast<float>(NumSlots)));
    CHECK(cache->frame(0) == first);

    // Everything can be released while frames are still being read
    cache->request(std::array<int64_t, 4>{ 1, 2, 3, 4 });
    const std::weak_ptr<MolecularSystem> weak = system;
    system = nullptr;
    cache.reset();
    while (!weak.expired()) {
        std::this_thread::yield();
    }
}

TEST_CASE("Molecule: Load errors", "[molecule]") {
    const std::filesystem::path folder = testFolder("errors");
    const std::filesystem::path structure = writeStructure(folder);

    CHECK_THROWS_AS(
        MolecularSystem::load(folder / "missing.pdb", std::nullopt, ApplyPbc::No),
        RuntimeError
    );
    CHECK_THROWS_AS(
        MolecularSystem::load(folder / "missing.abc", std::nullopt, ApplyPbc::No),
        RuntimeError
    );
    CHECK_THROWS_AS(
        MolecularSystem::load(structure, folder / "missing.xtc", ApplyPbc::No),
        RuntimeError
    );
    CHECK_THROWS_AS(
        MolecularSystem::load(
            structure,
            writeTrajectory(folder, NumAtoms - 1),
            ApplyPbc::No
        ),
        RuntimeError
    );
}

TEST_CASE("Molecule: Filters", "[molecule]") {
    const std::shared_ptr<MolecularSystem> system = MolecularSystem::load(
        writeStructure(testFolder("filters")),
        std::nullopt,
        ApplyPbc::No
    );
    CHECK(numSelectedAtoms(*system, "") == NumAtoms);
    CHECK(numSelectedAtoms(*system, "all") == NumAtoms);
    CHECK(numSelectedAtoms(*system, "resname('GLY')") == 8);
    CHECK(numSelectedAtoms(*system, "water") == 3);
    CHECK(numSelectedAtoms(*system, "not water") == 8);
    CHECK(numSelectedAtoms(*system, "element('O')") == 3);
}

TEST_CASE("Molecule: Colors", "[molecule]") {
    const std::shared_ptr<MolecularSystem> system = MolecularSystem::load(
        writeStructure(testFolder("colors")),
        std::nullopt,
        ApplyPbc::No
    );
    auto colors = [&system](rep::Color color) {
        std::vector<uint32_t> result = std::vector<uint32_t>(NumAtoms);
        colorAtoms(
            result,
            system->system(),
            system->initialState(),
            color,
            glm::vec4(1.f, 0.f, 0.5f, 1.f)
        );
        return result;
    };

    const std::vector<uint32_t> uniform = colors(rep::Color::Uniform);
    REQUIRE(uniform.size() == NumAtoms);
    CHECK(uniform[0] == 0xFF8000FF);
    CHECK(uniform[10] == 0xFF8000FF);

    const std::vector<uint32_t> element = colors(rep::Color::Cpk);
    CHECK(element[1] == element[2]);
    CHECK(element[3] == element[8]);
    CHECK(element[0] != element[1]);

    const std::vector<uint32_t> atomIndex = colors(rep::Color::AtomIndex);
    CHECK(atomIndex[0] != atomIndex[1]);

    const std::vector<uint32_t> residueName = colors(rep::Color::ResId);
    CHECK(residueName[0] == residueName[4]);
    CHECK(residueName[0] != residueName[8]);

    const std::vector<uint32_t> residueIndex = colors(rep::Color::ResIndex);
    CHECK(residueIndex[0] == residueIndex[3]);
    CHECK(residueIndex[0] != residueIndex[4]);

    for (const rep::Color color : { rep::Color::ChainId, rep::Color::ChainIndex }) {
        const std::vector<uint32_t> chain = colors(color);
        CHECK(chain[0] == chain[7]);
        CHECK(chain[0] != chain[8]);
    }
}

TEST_CASE("Molecule: Opacity of a representation", "[molecule]") {
    Representation representation;
    CHECK(representation.opacity() == 1.f);

    const glm::vec4 color = glm::vec4(1.f, 0.f, 0.f, 0.25f);
    representation.setColor(rep::Color::Uniform, color);
    CHECK(representation.opacity() == 0.25f);

    // The uniform color is not used by the other color modes
    representation.setColor(rep::Color::Cpk, color);
    CHECK(representation.opacity() == 1.f);
}

TEST_CASE("Molecule: Light is the same in all viewports", "[molecule]") {
    const glm::dvec3 position = glm::dvec3(1.0e11, 5.0, -2.0e10);

    Camera camera;
    camera.setPosition(position + glm::dvec3(10.0, 20.0, 100.0));
    camera.setRotation(glm::normalize(glm::dquat(0.8, 0.3, -0.4, 0.2)));
    camera.setScaling(0.1f);
    const glm::dmat3 worldToCamera = glm::dmat3(camera.viewRotationMatrix());

    for (const glm::mat4& view : viewportTransformations()) {
        camera.sgctInternal.setViewMatrix(view);
        const Light light = lightInWorldSpace(camera, position, "");
        CHECK(glm::length(light.direction) == Catch::Approx(1.0));
        checkEqual(worldToCamera * light.direction, glm::normalize(glm::dvec3(1.0)));
        checkEqual(worldToCamera * light.up, glm::dvec3(0.0, 1.0, 0.0));
    }
}

TEST_CASE("Molecule: Only compatible parts share the lighting", "[molecule]") {
    using Part = MoleculeRenderer::Part;

    // The radius is used to identify the parts
    const auto part = [](double radius, double distance, double scale,
                         const glm::dvec3& light)
    {
        Part result;
        result.placement.modelView =
            glm::translate(glm::dmat4(1.0), glm::dvec3(0.0, 0.0, -distance)) *
            glm::scale(glm::dmat4(1.0), glm::dvec3(scale));
        result.placement.radius = radius;
        result.placement.light.direction = glm::normalize(light);
        return result;
    };
    const glm::dvec3 light = glm::dvec3(1.0, 1.0, 1.0);

    std::vector<Part> parts = {
        part(1.0, 100.0, 1.0, light),
        part(2.0, 100.0, 2.0, light),
        part(3.0, 5000.0, 1.0, light),
        part(4.0, 100.0, 1.0, glm::dvec3(1.0, 1.0, 1.1)),
        part(5.0, 1.0e7, 1.0, light),
        part(6.0, 200.0, 1.0, light + glm::dvec3(1e-5, 0.0, 0.0))
    };
    REQUIRE(MoleculeRenderer::gatherGroup(parts) == 3);
    CHECK(parts[0].placement.radius == 1.0);
    CHECK(parts[1].placement.radius == 3.0);
    CHECK(parts[2].placement.radius == 6.0);

    // Every part is in exactly one of the groups
    std::span<Part> remaining = std::span(parts).subspan(3);
    for (int i = 0; i < 3; i++) {
        REQUIRE(MoleculeRenderer::gatherGroup(remaining) == 1);
        remaining = remaining.subspan(1);
    }
    CHECK(MoleculeRenderer::gatherGroup(remaining) == 0);
}

TEST_CASE("Molecule: Molecules next to the view are visible", "[molecule]") {
    // The view reaches as far to the side as the distance, and the margin 0.6 times that
    const MoleculeRenderer::View view = {
        .projection = glm::perspective(glm::half_pi<double>(), 1.0, 0.1, 100.0)
    };
    const auto isVisible = [&view](const glm::dvec3& position) {
        const MoleculeRenderer::Placement placement = {
            .modelView = glm::translate(glm::dmat4(1.0), position),
            .radius = 0.01
        };
        return MoleculeRenderer::isVisible(view, placement);
    };
    CHECK(isVisible(glm::dvec3(0.0, 0.0, -10.0)));
    CHECK(isVisible(glm::dvec3(15.9, 0.0, -10.0)));
    CHECK(isVisible(glm::dvec3(0.0, -15.9, -10.0)));
    CHECK_FALSE(isVisible(glm::dvec3(16.1, 0.0, -10.0)));
    CHECK_FALSE(isVisible(glm::dvec3(0.0, -16.1, -10.0)));
    CHECK_FALSE(isVisible(glm::dvec3(0.0, 0.0, 10.0)));
}

#endif // OPENSPACE_MODULE_MOLECULE_ENABLED
