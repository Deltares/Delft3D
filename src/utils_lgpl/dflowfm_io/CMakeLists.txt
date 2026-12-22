cmake_minimum_required(VERSION 3.26)
project(dflowfm_io_solution LANGUAGES CXX)

include(cmake/options.cmake)
include(cmake/compiler_config.cmake)
include(cmake/dependencies.cmake)

enable_testing()

set(DFLOWFM_IO_MDU_JSON "${CMAKE_CURRENT_SOURCE_DIR}/json/mdu.json")

add_subdirectory(dflowfm_ini_parser)
add_subdirectory(dflowfm_io)
add_subdirectory(dflowfm_io_api)
