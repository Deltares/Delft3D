find_package(Python3 REQUIRED COMPONENTS Interpreter)

set(generator "${CMAKE_CURRENT_SOURCE_DIR}/generate_dflowfm_io.py")
set(generated_source "${CMAKE_CURRENT_BINARY_DIR}/m_dflowfm_io_generated.f90")

add_custom_command(
    OUTPUT "${generated_source}"
    COMMAND Python3::Interpreter "${generator}"
    WORKING_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}"
    DEPENDS "${generator}" "${DFLOWFM_IO_MDU_JSON}"
    COMMENT "Generating Fortran MDU accessors from mdu.json"
    VERBATIM
)

add_library(dflowfm_io_fortran
    m_dflowfm_io_c.f90
    m_dflowfm_io_helpers.f90
    m_dflowfm_io_core.f90
    "${generated_source}"
    m_dflowfm_io.f90
)

target_link_libraries(dflowfm_io_fortran
    PUBLIC dflowfm_io_api
)

target_include_directories(dflowfm_io_fortran
    PUBLIC
        ${CMAKE_Fortran_MODULE_DIRECTORY}
)
