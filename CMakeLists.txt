##########################################################################################
#                                                                                        #
# OpenSpace                                                                              #
#                                                                                        #
# Copyright (c) 2014-2026                                                                #
#                                                                                        #
# Permission is hereby granted, free of charge, to any person obtaining a copy of this   #
# software and associated documentation files (the "Software"), to deal in the Software  #
# without restriction, including without limitation the rights to use, copy, modify,     #
# merge, publish, distribute, sublicense, and/or sell copies of the Software, and to     #
# permit persons to whom the Software is furnished to do so, subject to the following    #
# conditions:                                                                            #
#                                                                                        #
# The above copyright notice and this permission notice shall be included in all copies  #
# or substantial portions of the Software.                                               #
#                                                                                        #
# THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED,    #
# INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A          #
# PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT     #
# HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF   #
# CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE   #
# OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.                                          #
##########################################################################################

cmake_minimum_required(VERSION 4.0)

# CMake 4.0 will no longer allow minimum required version below 3.5 and some of our
# dependencies have not been updated to reflect this. To make things work, we blanket
# require 3.10 here to remove those issues. Once CMake configures and generates
# successfully without this next line, it can be removed
set(CMAKE_POLICY_VERSION_MINIMUM 3.10)

# The options gating optional dependencies have to be declared before the first project()
# call: that is when vcpkg's toolchain file runs and reads VCPKG_MANIFEST_FEATURES
#
# vcpkg only reads VCPKG_MANIFEST_FEATURES on the configure that first creates the build
# directory. Changing any of the options below afterwards will not add or remove the
# corresponding dependency: delete build/<preset>/vcpkg_installed (or the whole build
# directory) and configure again
option(OPENSPACE_HAVE_TESTS "Activate the unit tests" ON)
option(OPENSPACE_ENABLE_TRACY "Enable profiling with Tracy" OFF)
option(OPENSPACE_USE_SYSTEM_QT "Use a Qt installation provided by the system instead of building Qt through vcpkg" OFF)
option(OPENSPACE_HIGH_DEBUG_MODE "Add additional debugging code" ON)
option(OPENSPACE_LOGGING_ENABLE_TRACE "Enables the LTRACE macro" ON)

if (OPENSPACE_HAVE_TESTS)
  list(APPEND VCPKG_MANIFEST_FEATURES "tests")
endif ()
if (OPENSPACE_ENABLE_TRACY)
  list(APPEND VCPKG_MANIFEST_FEATURES "profiling")
endif ()
if (NOT OPENSPACE_USE_SYSTEM_QT)
  list(APPEND VCPKG_MANIFEST_FEATURES "qt")
endif ()

# Everyone reads prebuilt dependencies from the binary cache, but only those who have a
# VCPKG_CACHE_TOKEN upload to it. This also has to happen before the first project() call
# since vcpkg's toolchain file runs `vcpkg install` with the environment of this process
set(OPENSPACE_VCPKG_CACHE "http,https://vcpkg.openspaceproject.com/cache/{sha}")
if (NOT "$ENV{VCPKG_CACHE_TOKEN}" STREQUAL "")
  set(ENV{VCPKG_BINARY_SOURCES} "default;${OPENSPACE_VCPKG_CACHE},readwrite,Authorization: Bearer $ENV{VCPKG_CACHE_TOKEN}")
else ()
  set(ENV{VCPKG_BINARY_SOURCES} "default;${OPENSPACE_VCPKG_CACHE},read")
endif ()

project(OpenSpace LANGUAGES C CXX)

set(OPENSPACE_RELEASE_BUILD OFF)
set(OPENSPACE_VERSION_MAJOR)
set(OPENSPACE_VERSION_MINOR)
set(OPENSPACE_VERSION_PATCH)

set(CMAKE_FIND_PACKAGE_TARGETS_GLOBAL ON)

# No target in this project uses C++20 modules, so skip the per-source module dependency
set(CMAKE_CXX_SCAN_FOR_MODULES OFF)

include(${PROJECT_SOURCE_DIR}/support/cmake/module_common.cmake)
include(${PROJECT_SOURCE_DIR}/support/cmake/message_macros.cmake)

begin_header("Configuring OpenSpace project")

##########################################################################################
# Cleanup project                                                                        #
##########################################################################################
set_property(GLOBAL PROPERTY USE_FOLDERS ON)
set_property(GLOBAL PROPERTY PREDEFINED_TARGETS_FOLDER CMake)

mark_as_advanced(CMAKE_BACKWARDS_COMPATIBILITY CMAKE_BUILD_TYPE CMAKE_DEBUG_POSTFIX
  CMAKE_INSTALL_PREFIX CMAKE_OSX_ARCHITECTURES CMAKE_OSX_DEPLOYMENT_TARGET
  CMAKE_OSX_SYSROOT CMAKE_RELEASE_POSTFIX
)

# Set build output directories
list (APPEND CMAKE_MODULE_PATH "${PROJECT_SOURCE_DIR}/support/cmake")
set(CMAKE_RUNTIME_OUTPUT_DIRECTORY ${PROJECT_SOURCE_DIR}/bin)

if (MSVC)
  # Force all builds to be multi-threaded and increase number of sections in obj files
  add_compile_options(/MP /bigobj)
endif ()

##########################################################################################
# Main                                                                                   #
##########################################################################################

# Get the current working branch. The source might not be a git checkout, for example
# when it was extracted from an archive, so a failure is not fatal
execute_process(
  COMMAND git rev-parse --abbrev-ref HEAD
  WORKING_DIRECTORY ${CMAKE_SOURCE_DIR}
  OUTPUT_VARIABLE OPENSPACE_GIT_BRANCH
  OUTPUT_STRIP_TRAILING_WHITESPACE
  RESULT_VARIABLE git_branch_result
  ERROR_QUIET
)

# Get the latest abbreviated commit hash of the working branch
execute_process(
  COMMAND git log -1 --format=%h
  WORKING_DIRECTORY ${CMAKE_SOURCE_DIR}
  OUTPUT_VARIABLE OPENSPACE_GIT_COMMIT
  OUTPUT_STRIP_TRAILING_WHITESPACE
  RESULT_VARIABLE git_commit_result
  ERROR_QUIET
)

if (git_branch_result EQUAL 0 AND git_commit_result EQUAL 0)
  # The values above are only read when CMake configures the project. The reflog of HEAD
  # changes with every commit, checkout, and reset, so depending on it reconfigures the
  # project whenever the values would be different
  execute_process(
    COMMAND git rev-parse --absolute-git-dir
    WORKING_DIRECTORY ${CMAKE_SOURCE_DIR}
    OUTPUT_VARIABLE git_dir
    OUTPUT_STRIP_TRAILING_WHITESPACE
    ERROR_QUIET
  )
  if (EXISTS "${git_dir}/logs/HEAD")
    set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS "${git_dir}/logs/HEAD")
  endif ()
else ()
  message(WARNING "Could not determine the git branch and commit of the source")
  set(OPENSPACE_GIT_BRANCH "unknown")
  set(OPENSPACE_GIT_COMMIT "unknown")
endif ()

if (MSVC)
  option(OPENSPACE_BREAK_ON_FLOATING_POINT_EXCEPTION "Raise exceptions when encountering Inf's or Nan's in floating point numbers" OFF)
endif ()

# Single-configuration generators would otherwise build without optimizations
if (NOT CMAKE_BUILD_TYPE AND NOT CMAKE_CONFIGURATION_TYPES)
  set(CMAKE_BUILD_TYPE "Release" CACHE STRING "Build type" FORCE)
endif ()

if (UNIX AND NOT CMAKE_CXX_COMPILER_ID MATCHES "Clang")
  add_compile_definitions(_GNU_SOURCE)
endif ()

# Qt is consumed by apps/OpenSpace/ext/launcher and apps/AssetBuilder, both of which call
# find_package themselves. When the system Qt is used we additionally resolve it here, at
# the top level: it turns a missing Qt into an actionable error instead of a cryptic failure
# deep inside apps/, and it puts QT6_INSTALL_PREFIX and friends into this scope, where
# support/cmake/packaging.cmake (included at the bottom of this file) needs them. Because
# CMAKE_FIND_PACKAGE_TARGETS_GLOBAL is on, the Qt6:: targets found here are visible
# everywhere and the find_package calls in the subdirectories become no-ops.
if (OPENSPACE_USE_SYSTEM_QT)
  begin_header("Dependency: Qt")
  find_package(Qt6 COMPONENTS Core Gui Widgets Network QUIET)
  if (NOT Qt6_FOUND)
    message(FATAL_ERROR
      "OPENSPACE_USE_SYSTEM_QT is enabled, but no Qt6 installation providing the Core, "
      "Gui, Widgets, and Network components was found. Point CMake at the Qt installation "
      "with -DCMAKE_PREFIX_PATH=<qt>/lib/cmake or -DQt6_DIR=<qt>/lib/cmake/Qt6, or disable "
      "the option to have vcpkg build Qt instead (which requires deleting the "
      "vcpkg_installed folder in the build directory first)."
    )
  endif ()
  message(STATUS "Using system Qt ${Qt6_VERSION} from ${Qt6_DIR}")
  end_header("Dependency: Qt")
endif ()

# Point this at a local SGCT checkout to build it as part of this project instead of using
# the vcpkg port, for example to debug or develop SGCT. Every find_package(sgct) is then
# redirected to that checkout. The vcpkg port is still installed to provide SGCT's own
# dependencies
set(OPENSPACE_SGCT_SOURCE_DIR "" CACHE PATH "Build SGCT from this source checkout instead of the vcpkg port")
if (OPENSPACE_SGCT_SOURCE_DIR)
  begin_header("Dependency: SGCT (local checkout)")
  message(STATUS "Using SGCT from ${OPENSPACE_SGCT_SOURCE_DIR}")
  set(SGCT_BUILD_CALIBRATOR OFF)
  set(SGCT_TRACY_SUPPORT ${OPENSPACE_ENABLE_TRACY})
  include(FetchContent)
  FetchContent_Declare(sgct SOURCE_DIR "${OPENSPACE_SGCT_SOURCE_DIR}" OVERRIDE_FIND_PACKAGE)
  FetchContent_MakeAvailable(sgct)
  end_header("Dependency: SGCT (local checkout)")
endif ()

add_subdirectory(ext)
add_subdirectory(src)
add_subdirectory(support/codegen)

# It is important that the __codegen.h do not actually exist so
# that this target is never considered as finished
add_custom_target(
  run_codegen
  ALL DEPENDS
    "${CMAKE_CURRENT_BINARY_DIR}/__codegen.h"
)
add_custom_command(
  OUTPUT "${CMAKE_CURRENT_BINARY_DIR}/__codegen.h"
  COMMAND codegen::codegen-tool ARGS "modules" "src"
  WORKING_DIRECTORY "${PROJECT_SOURCE_DIR}"
  VERBATIM
)
set_target_properties(run_codegen PROPERTIES FOLDER "support")


begin_header("Configuring Modules")
add_subdirectory("${CMAKE_CURRENT_SOURCE_DIR}/modules")
end_header("End: Configuring Modules")


# SGCT installs the calibrator as a plain executable rather than exporting it as a target,
# and the sgct port moves it on into the vcpkg tools folder. It is picked up here, at the
# top level, because both apps/OpenSpace (which copies it next to the OpenSpace binary)
# and support/cmake/packaging.cmake (which puts it into the packages) need these paths.
# Every use is guarded on the executable existing so that an sgct built without the
# "calibrator" feature still configures
set(OPENSPACE_SGCT_CALIBRATOR_DIR "${_VCPKG_INSTALLED_DIR}/${VCPKG_TARGET_TRIPLET}/tools/sgct")
set(OPENSPACE_SGCT_CALIBRATOR "${OPENSPACE_SGCT_CALIBRATOR_DIR}/calibrator${CMAKE_EXECUTABLE_SUFFIX}")
file(GLOB OPENSPACE_SGCT_CALIBRATOR_PATTERNS "${OPENSPACE_SGCT_CALIBRATOR_DIR}/test-pattern-*.png")


begin_header("Configuring Applications")
add_subdirectory(apps)
end_header("End: Configuring Applications")


if (MSVC AND TARGET OpenSpace)
  set_property(DIRECTORY ${CMAKE_CURRENT_SOURCE_DIR} PROPERTY VS_STARTUP_PROJECT OpenSpace)
endif ()


if (OPENSPACE_HAVE_TESTS)
  enable_testing()

  begin_header("Generating OpenSpace unit test")
  add_subdirectory(tests)
  end_header()
endif ()


# Web Browser and Web gui
# Why not put these in the module's path? Because they do not have access to the
# target as of July 2017, which is needed.
if (OPENSPACE_MODULE_WEBBROWSER AND CEF_ROOT)
  if (WIN32)
    set(RESOURCE_FILE openspace.rc)
  endif ()

  # Add the CEF binary distribution's cmake/ directory to the module path and
  # find CEF to initialize it properly.
  list(APPEND CMAKE_MODULE_PATH "${WEBBROWSER_MODULE_PATH}/cmake")
  include(webbrowser_helpers)

  # The CEF helper's vcpkg z-applocal post-build step reads the CEF DLLs from the output
  # directory. Those files are copied there by the openspace_copy_external_dependencies
  # target, which runs in parallel on a fresh build. Without this we end up with a race
  # condition and the build might fail
  if (TARGET openspace_copy_external_dependencies)
    add_dependencies(${CEF_HELPER_TARGET} openspace_copy_external_dependencies)
  endif ()
elseif (OPENSPACE_MODULE_WEBBROWSER)
  message(WARNING "Web configured to be included, but no CEF_ROOT was found, please try configuring CMake again")
endif ()

##########################################################################################
# Misc settings                                                                          #
##########################################################################################

# Manage the CPack packaging
include(${PROJECT_SOURCE_DIR}/support/cmake/packaging.cmake)

end_header("End: Configuring OpenSpace project")
