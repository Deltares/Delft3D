# Note that the CMAKE_CURRENT_SOURCE_DIR has a path to THIS CMakeLists location
set(wave_root_path ${CMAKE_CURRENT_SOURCE_DIR}/../../) # Trace back to the D-Waves root

# Set directory which contains all source files
set(src_path src)

# Gather source files
get_fortran_source_files(${src_path} source_files)
get_fortran_source_files(${src_path}/precice_adapter precice_adapter_source_files)
list(APPEND source_files ${precice_adapter_source_files})

# Define library
set(library_name wave_manager)
add_library(${library_name} ${source_files})


# Set dependencies
set(oss_dependencies    wave_data
                        delftio
                        deltares_common
                        ec_module
                        wave_io
                        wave_kernel
                        precicef
                        precice_adapter_common)

if(WIN32)
    if(NOT TARGET impi)
        message(FATAL_ERROR "no valid intel MPI target found, please check your installation.")
    endif()
    list(APPEND oss_dependencies impi)
endif()

target_link_libraries(${library_name} ${oss_dependencies})

include_directories(${mpi_module_path})

# Define how the files should be structured within Visual Studio
source_group(TREE ${CMAKE_CURRENT_SOURCE_DIR} FILES ${source_files})
set_target_properties (${library_name} PROPERTIES FOLDER engines_gpl/wave)

add_subdirectory(test)
