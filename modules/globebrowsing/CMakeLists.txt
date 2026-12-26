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

include(${PROJECT_SOURCE_DIR}/support/cmake/module_definition.cmake)

set(HEADER_FILES
  globebrowsingmodule.h
  src/asynctiledataprovider.h
  src/basictypes.h
  src/dashboarditemglobelocation.h
  src/gdalwrapper.h
  src/geodeticpatch.h
  src/globelabelscomponent.h
  src/gpulayergroup.h
  src/layer.h
  src/layeradjustment.h
  src/layergroup.h
  src/layergroupid.h
  src/layermanager.h
  src/layerrendersettings.h
  src/lrucache.h
  src/lrucache.inl
  src/lruthreadpool.h
  src/lruthreadpool.inl
  src/memoryawaretilecache.h
  src/prioritizingconcurrentjobmanager.h
  src/prioritizingconcurrentjobmanager.inl
  src/rawtile.h
  src/rawtiledatareader.h
  src/renderableglobe.h
  src/ringscomponent.h
  src/shadowcomponent.h
  src/skirtedgrid.h
  src/tileindex.h
  src/tileloadjob.h
  src/tiletextureinitdata.h
  src/tilecacheproperties.h
  src/timequantizer.h
  src/geojson/geojsoncache.h
  src/geojson/geojsoncomponent.h
  src/geojson/geojsonculling.h
  src/geojson/geojsonmanager.h
  src/geojson/geojsonparser.h
  src/geojson/geojsonproperties.h
  src/geojson/globegeometryfeature.h
  src/geojson/globegeometryhelper.h
  src/tileprovider/defaulttileprovider.h
  src/tileprovider/imagesequencetileprovider.h
  src/tileprovider/singleimagetileprovider.h
  src/tileprovider/sizereferencetileprovider.h
  src/tileprovider/spoutimageprovider.h
  src/tileprovider/temporaltileprovider.h
  src/tileprovider/texttileprovider.h
  src/tileprovider/tileindextileprovider.h
  src/tileprovider/tileprovider.h
  src/tileprovider/tileproviderbydate.h
  src/tileprovider/tileproviderbyindex.h
  src/tileprovider/tileproviderbylevel.h
)

set(SOURCE_FILES
  globebrowsingmodule.cpp
  globebrowsingmodule_lua.inl
  src/asynctiledataprovider.cpp
  src/dashboarditemglobelocation.cpp
  src/gdalwrapper.cpp
  src/geodeticpatch.cpp
  src/globelabelscomponent.cpp
  src/gpulayergroup.cpp
  src/layer.cpp
  src/layeradjustment.cpp
  src/layergroup.cpp
  src/layergroupid.cpp
  src/layermanager.cpp
  src/layerrendersettings.cpp
  src/memoryawaretilecache.cpp
  src/rawtile.cpp
  src/rawtiledatareader.cpp
  src/renderableglobe.cpp
  src/ringscomponent.cpp
  src/shadowcomponent.cpp
  src/skirtedgrid.cpp
  src/tileindex.cpp
  src/tileloadjob.cpp
  src/tiletextureinitdata.cpp
  src/timequantizer.cpp
  src/geojson/geojsoncache.cpp
  src/geojson/geojsoncomponent.cpp
  src/geojson/geojsonculling.cpp
  src/geojson/geojsonmanager.cpp
  src/geojson/geojsonparser.cpp
  src/geojson/geojsonproperties.cpp
  src/geojson/globegeometryfeature.cpp
  src/geojson/globegeometryhelper.cpp
  src/tileprovider/defaulttileprovider.cpp
  src/tileprovider/imagesequencetileprovider.cpp
  src/tileprovider/singleimagetileprovider.cpp
  src/tileprovider/sizereferencetileprovider.cpp
  src/tileprovider/spoutimageprovider.cpp
  src/tileprovider/temporaltileprovider.cpp
  src/tileprovider/texttileprovider.cpp
  src/tileprovider/tileindextileprovider.cpp
  src/tileprovider/tileprovider.cpp
  src/tileprovider/tileproviderbydate.cpp
  src/tileprovider/tileproviderbyindex.cpp
  src/tileprovider/tileproviderbylevel.cpp
)
source_group("Source Files" FILES ${SOURCE_FILES})

set(SHADER_FILES
  shaders/advanced_rings_vs.glsl
  shaders/advanced_rings_fs.glsl
  shaders/blending.glsl
  shaders/ellipsoid.glsl
  shaders/geojson_drawdata.glsl
  shaders/geojson_lines_fs.glsl
  shaders/geojson_lines_gs.glsl
  shaders/geojson_lines_vs.glsl
  shaders/geojson_points_fs.glsl
  shaders/geojson_points_gs.glsl
  shaders/geojson_points_vs.glsl
  shaders/geojson_polygons_fs.glsl
  shaders/geojson_polygons_vs.glsl
  shaders/globalrenderer_vs.glsl
  shaders/interpolate_fs.glsl
  shaders/interpolate_vs.glsl
  shaders/localrenderer_vs.glsl
  shaders/renderer_fs.glsl
  shaders/rings_fs.glsl
  shaders/rings_geom_fs.glsl
  shaders/rings_geom_vs.glsl
  shaders/rings_vs.glsl
  shaders/texturetilemapping.glsl
  shaders/tile.glsl
  shaders/tileheight.glsl
  shaders/tilevertexskirt.glsl
)
source_group("Shader Files" FILES ${SHADER_FILES})

create_new_module(
  "GlobeBrowsing"
  globebrowsing_module
  ${HEADER_FILES} ${SOURCE_FILES} ${SHADER_FILES}
)
target_precompile_headers(${globebrowsing_module} PRIVATE
  <modules/globebrowsing/src/tileprovider/tileprovider.h>
  <modules/globebrowsing/globebrowsingmodule.h>
  <future>
  <map>
)

begin_dependency("GDAL")
find_package(GDAL CONFIG REQUIRED)

# GDAL loads its support files (tile matrix sets, driver configurations, schemas, ...) at
# runtime from the GDAL_DATA path, which the GdalWrapper points at
# ${MODULE_GLOBEBROWSING}/gdal_data. The files ship inside the vcpkg package next to
# GDAL's CMake package files, so copy only the data files into that location. This is a
# configure-time copy rather than a build step because the source is an immutable
# installed package
file(GLOB gdal_data_files LIST_DIRECTORIES false
  "${_VCPKG_INSTALLED_DIR}/${VCPKG_TARGET_TRIPLET}/share/gdal/*"
)
list(FILTER gdal_data_files EXCLUDE REGEX "(\\.cmake|/copyright|/usage|/vcpkg[^/]*)$")
file(COPY ${gdal_data_files} DESTINATION "${CMAKE_CURRENT_SOURCE_DIR}/gdal_data")
install(DIRECTORY ${CMAKE_CURRENT_SOURCE_DIR}/gdal_data DESTINATION modules/globebrowsing)

if (MSVC)
  # With a multi-config generator, vcpkg searches its debug directories first. Some of
  # GDAL's dependencies are found through find modules or pkg-config, which store a single
  # library path that is then used by every configuration. The fixes below result in
  # non-debug builds using their correct non-debug library paths
  set(vcpkg_dir "${VCPKG_INSTALLED_DIR}/${VCPKG_TARGET_TRIPLET}")

  # Libraries that were found through find_library
  function (use_per_config_library target debug_name release_name)
    if (NOT TARGET ${target})
      return ()
    endif ()
    get_target_property(aliased_target ${target} ALIASED_TARGET)
    if (aliased_target)
      set(target ${aliased_target})
    endif ()

    set(debug "${vcpkg_dir}/debug/lib/${debug_name}.lib")
    set(release "${vcpkg_dir}/lib/${release_name}.lib")
    get_target_property(type ${target} TYPE)
    if (type STREQUAL "INTERFACE_LIBRARY")
      # The library path is part of the link interface rather than the imported location,
      # either directly or inside of a generator expression
      get_target_property(libs ${target} INTERFACE_LINK_LIBRARIES)
      list(FILTER libs EXCLUDE REGEX "/(${debug_name}|${release_name})\\.lib>?$")
      list(PREPEND libs "$<IF:$<CONFIG:Debug>,${debug},${release}>")
      set_target_properties(${target} PROPERTIES INTERFACE_LINK_LIBRARIES "${libs}")
    else ()
      # RELEASE is listed first as it is the fallback for unmapped configurations
      set_target_properties(${target} PROPERTIES
        IMPORTED_LOCATION_DEBUG "${debug}"
        IMPORTED_LOCATION_RELEASE "${release}"
        IMPORTED_CONFIGURATIONS "RELEASE;DEBUG"
      )
    endif ()
  endfunction ()

  # When the dependencies of GDAL change to include other libraries, these will have to be
  # added here as well
  use_per_config_library(Iconv::Charset charset charset)
  use_per_config_library(Iconv::Iconv iconv iconv)
  use_per_config_library(LERC::LERC Lerc Lerc)
  use_per_config_library(PCRE2::PCRE2-8 pcre2-8d pcre2-8)
  use_per_config_library(SQLite3::SQLite3 sqlite3 sqlite3)

  # Libraries that were found through pkg-config. vcpkg installs separate .pc files for
  # debug and release, so we run pkg-config on each of them and pick the matching result
  find_package(PkgConfig REQUIRED)
  function (use_per_config_pkgconfig target module)
    if (NOT TARGET ${target})
      return()
    endif ()

    set(CMAKE_PREFIX_PATH "${vcpkg_dir}/debug")
    pkg_check_modules(PC_${module}_DEBUG REQUIRED QUIET IMPORTED_TARGET ${module})
    set(CMAKE_PREFIX_PATH "${vcpkg_dir}")
    pkg_check_modules(PC_${module}_RELEASE REQUIRED QUIET IMPORTED_TARGET ${module})
    set(debug "PkgConfig::PC_${module}_DEBUG")
    set(release "PkgConfig::PC_${module}_RELEASE")
    set_target_properties(${target} PROPERTIES
      INTERFACE_LINK_LIBRARIES "$<IF:$<CONFIG:Debug>,${debug},${release}>"
    )
  endfunction ()
  use_per_config_pkgconfig(OPENJPEG::OpenJPEG libopenjp2)
  use_per_config_pkgconfig(SPATIALITE::SPATIALITE spatialite)
endif ()
target_link_libraries(openspace-module-globebrowsing PRIVATE GDAL::GDAL)
end_dependency("GDAL")

begin_dependency("GEOS")
find_package(GEOS CONFIG REQUIRED)
target_link_libraries(openspace-module-globebrowsing PRIVATE GEOS::geos)
end_dependency("GEOS")

begin_dependency("Glaze")
find_package(glaze CONFIG REQUIRED)
target_link_libraries(openspace-module-globebrowsing PRIVATE glaze::glaze)
end_dependency("Glaze")
