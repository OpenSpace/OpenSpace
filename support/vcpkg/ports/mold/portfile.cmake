# Overlay port. mdlib ("mold") has no registry port, and upstream (scanberg/mdlib) ships no
# install rules, so find_package(mold CONFIG REQUIRED) cannot succeed against it as-is.
# add-install-rules.patch adds them, producing a mold::mdlib target and matching the
# find_package(<pkg> CONFIG REQUIRED) + namespaced-target pattern used by every other
# dependency of this project.
vcpkg_from_github(
    OUT_SOURCE_PATH SOURCE_PATH
    REPO scanberg/mdlib
    REF 9f8c792174fab10f24a5b8cd6222f3b3841e121a
    SHA512 a7daa526d7354a14a4864e3ec1e7fb672f9f45d1c70a7e8dd753d0bd8d53c7f3169b2fb27650ebcc57bcababb51092cdaae0200b6d790b0d99feaf8e0aa6ec79
    HEAD_REF master
    PATCHES
        add-install-rules.patch
        # The lights of mdlib are fixed to the view. This makes it possible to use the same
        # light for both eyes in stereo and for all faces of a dome
        light-direction.patch
        # How far ambient occlusion and shadows reach depends on the size of the image. This
        # makes it independent of it, so that only a part of a view can be rendered, or more
        # than what is visible, which prevents seams between the faces of a dome
        occlusion-view-height.patch
)

# MD_LINK_STDLIB_STATIC defaults to ON, which forces mdlib's MSVC_RUNTIME_LIBRARY to the
# static CRT and adds -static-libgcc/-static-libstdc++ on GCC, regardless of what the
# triplet asked for. Drive it from the triplet's CRT linkage instead.
if (VCPKG_CRT_LINKAGE STREQUAL "static")
    set(LINK_STDLIB_STATIC ON)
else ()
    set(LINK_STDLIB_STATIC OFF)
endif ()

# mdlib picks the instruction set itself: NEON on arm64, and on x64 the AVX extensions that
# the build machine has. Of these only AVX-512 is turned off, as OpenSpace is distributed as
# a binary and many of the machines it runs on do not have it.
#
# mdlib writes the shaders it embeds into its source directory when it is configured, which
# the debug and the release configuration share, so these cannot be configured in parallel.
vcpkg_cmake_configure(
    SOURCE_PATH "${SOURCE_PATH}"
    DISABLE_PARALLEL_CONFIGURE
    OPTIONS
        -DMD_UNITTEST=OFF
        -DMD_BENCHMARK=OFF
        # The GPU backend is for compute in Vulkan, which OpenSpace does not use. The
        # rendering in OpenGL is always part of the library
        -DMD_ENABLE_GPU=OFF
        -DMD_ENABLE_HDF5=OFF
        -DMD_ENABLE_AVX512=OFF
        -DMD_LINK_STDLIB_STATIC=${LINK_STDLIB_STATIC}
)

vcpkg_cmake_install()
vcpkg_copy_pdbs()
file(
    INSTALL "${CMAKE_CURRENT_LIST_DIR}/moldConfig.cmake"
    DESTINATION "${CURRENT_PACKAGES_DIR}/share/${PORT}"
)
vcpkg_cmake_config_fixup(CONFIG_PATH share/mold)

file(REMOVE_RECURSE
    "${CURRENT_PACKAGES_DIR}/debug/include"
    "${CURRENT_PACKAGES_DIR}/debug/share"
)

vcpkg_install_copyright(FILE_LIST "${SOURCE_PATH}/LICENSE")
file(
    INSTALL "${CMAKE_CURRENT_LIST_DIR}/usage"
    DESTINATION "${CURRENT_PACKAGES_DIR}/share/${PORT}"
)
