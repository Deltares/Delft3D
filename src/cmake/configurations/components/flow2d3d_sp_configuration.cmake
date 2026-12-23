# Single-precision Delft3D-FLOW (library flow2d3d_sp, Delft3D 4).
#
# Delft3D-FLOW selects the precision of its floating point variables (fp) at compile time, in three files:
#   precision.f90  Fortran kind: fp=hp (double) or fp=sp (single)
#   tri-dyn.igd    equivalence of the work array r with the double or the single buffer
#   precision.h    FLOW_DOUBLE_PRECISION for the C/C++ code
# This configuration builds the flow2d3d configuration with all three switched to single precision, so every library
# that flow2d3d_sp links is compiled in single precision as well. The files in the source tree are not modified:
# patched copies are generated in the build directory and take precedence over the originals.

set(FLOW2D3D_LIBRARY_SUFFIX _sp)
set(single_precision_dir ${CMAKE_BINARY_DIR}/single_precision)

set(deltares_common_dir ${checkout_src_root}/utils_lgpl/deltares_common/packages)
set(precision_f90 ${deltares_common_dir}/deltares_common/src/precision.f90)
set(tri_dyn_igd   ${deltares_common_dir}/deltares_common/include/tri-dyn.igd)
set(precision_h   ${deltares_common_dir}/deltares_common_c/include/precision.h)

# Replaces the line that matches the regular expression. Fails when there is no match, so that a change in the source
# files cannot silently result in a double precision library named flow2d3d_sp.
function(switch_line content_var regex replacement)
    set(content "${${content_var}}")
    if(NOT content MATCHES "(^|\n)${regex}")
        message(FATAL_ERROR "Pattern '${regex}' not found, cannot switch to single precision")
    endif()
    string(REGEX REPLACE "(^|\n)${regex}" "\\1${replacement}" content "${content}")
    set(${content_var} "${content}" PARENT_SCOPE)
endfunction()

# Writes only when the content differs, so that re-configuring does not cause files to be recompiled
function(write_if_different path content)
    set(current "")
    if(EXISTS ${path})
        file(READ ${path} current)
    endif()
    if(NOT current STREQUAL content)
        file(WRITE ${path} "${content}")
    endif()
endfunction()

# Configure again when one of the original files changes
set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS ${precision_f90} ${tri_dyn_igd} ${precision_h})

# Fortran: fp is sp instead of hp
file(READ ${precision_f90} content)
switch_line(content "integer, parameter :: fp=hp" "!integer, parameter :: fp=hp")
switch_line(content "!integer, parameter :: fp=sp" "integer, parameter :: fp=sp")
write_if_different(${single_precision_dir}/src/precision.f90 "${content}")

# Fortran: the work array r is equivalenced to the single precision buffer
file(READ ${tri_dyn_igd} content)
switch_line(content "equivalence \\( r\\(0\\),  dbuf\\(0\\)\\)" "!equivalence ( r(0),  dbuf(0))")
switch_line(content "!equivalence \\( r\\(0\\),  rbuf\\(0\\)\\)" "equivalence ( r(0),  rbuf(0))")
write_if_different(${single_precision_dir}/include/tri-dyn.igd "${content}")

# C/C++
file(READ ${precision_h} content)
switch_line(content "#define FLOW_DOUBLE_PRECISION" "// #define FLOW_DOUBLE_PRECISION")
switch_line(content "// #undef FLOW_DOUBLE_PRECISION" "#undef FLOW_DOUBLE_PRECISION")
write_if_different(${single_precision_dir}/include/precision.h "${content}")

# The patched include files are found before the originals, in all directories added below
include_directories(BEFORE ${single_precision_dir}/include)

include(${CMAKE_CURRENT_LIST_DIR}/flow2d3d_configuration.cmake)

# precision.f90 is a source file of deltares_common: use the patched copy instead of the original
get_target_property(deltares_common_sources deltares_common SOURCES)
set(patched_sources ${deltares_common_sources})
list(TRANSFORM patched_sources REPLACE "^.*/deltares_common/src/precision\\.f90$"
                                       "${single_precision_dir}/src/precision.f90")
if(patched_sources STREQUAL deltares_common_sources)
    message(FATAL_ERROR "precision.f90 not found in the sources of deltares_common, cannot switch to single precision")
endif()
set_property(TARGET deltares_common PROPERTY SOURCES ${patched_sources})

# Project name must be at the end of the configuration: it might get a name when including other configurations and needs to overwrite that
project(flow2d3d-sp)
