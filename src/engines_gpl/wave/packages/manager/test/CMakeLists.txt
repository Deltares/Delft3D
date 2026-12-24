add_fortran_gtest(test_wave_manager_gtest
    SOURCES
        src/test_precice_adapter.f90
        src/test_wave_output_fields.f90
    LIBRARIES wave_manager
    VISUAL_STUDIO_PATH engines_gpl/wave/test
)

if(WIN32)
    if(NOT TARGET impi)
        message(FATAL_ERROR "no valid intel MPI target found, please check your installation.")
    endif()
    target_link_libraries(test_wave_manager_gtest PRIVATE impi)
endif()
