add_executable(test_fbctools_bmi test_fbctools_bmi.cpp)
target_compile_features(test_fbctools_bmi PRIVATE cxx_std_17)
target_link_libraries(test_fbctools_bmi PRIVATE FBCTools_BMI Boost::filesystem GTest::gtest_main)
target_compile_definitions(test_fbctools_bmi PRIVATE
    FBC_TEST_SCHEMA_DIR="${PROJECT_SOURCE_DIR}/xsd"
    FBC_TEST_EXAMPLE_DIR="${checkout_root}/examples/dflowfm/10_dflowfm_sequential_drtc_dwaves/rtc"
)
set_target_properties(test_fbctools_bmi PROPERTIES FOLDER engines_gpl/fbc/test)

if(WIN32)
    add_custom_command(TARGET test_fbctools_bmi POST_BUILD
        COMMAND ${CMAKE_COMMAND} -E copy_if_different -t $<TARGET_FILE_DIR:test_fbctools_bmi>
            "$<REMOVE_DUPLICATES:$<TARGET_RUNTIME_DLLS:test_fbctools_bmi>;$<TARGET_RUNTIME_DLLS:FBCTools_BMI>>"
        COMMAND_EXPAND_LISTS
    )
endif()

include(GoogleTest)
gtest_discover_tests(test_fbctools_bmi)

if(TARGET dimr AND TARGET dimr_lib)
    add_test(NAME dimr_fbc_initialization_error
        COMMAND ${CMAKE_COMMAND}
            "-DDIMR=$<TARGET_FILE:dimr>"
            "-DCASE_DIR=${CMAKE_CURRENT_BINARY_DIR}/dimr_fbc_initialization_error/$<CONFIG>"
            -P "${CMAKE_CURRENT_SOURCE_DIR}/check_dimr_fbc_log.cmake"
    )
    if(WIN32)
        set(runtime_dirs
            "$<TARGET_RUNTIME_DLL_DIRS:dimr>"
            "$<TARGET_RUNTIME_DLL_DIRS:FBCTools_BMI>"
            "$<TARGET_FILE_DIR:FBCTools_BMI>"
        )
        set_tests_properties(dimr_fbc_initialization_error PROPERTIES ENVIRONMENT_MODIFICATION
            "$<LIST:TRANSFORM,${runtime_dirs},PREPEND,PATH=path_list_prepend:>"
        )
    else()
        set_tests_properties(dimr_fbc_initialization_error PROPERTIES ENVIRONMENT_MODIFICATION
            "LD_LIBRARY_PATH=path_list_prepend:$<TARGET_FILE_DIR:dimr_lib>;LD_LIBRARY_PATH=path_list_prepend:$<TARGET_FILE_DIR:FBCTools_BMI>"
        )
    endif()
endif()
