add_executable(test_fbctools_bmi test_fbctools_bmi.cpp)
target_compile_features(test_fbctools_bmi PRIVATE cxx_std_17)
target_link_libraries(test_fbctools_bmi PRIVATE FBCTools_BMI Boost::filesystem GTest::gtest_main)
target_compile_definitions(test_fbctools_bmi PRIVATE
    FBC_TEST_EXAMPLE_DIR="${checkout_root}/examples/dflowfm/10_dflowfm_sequential_drtc_dwaves/rtc")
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
