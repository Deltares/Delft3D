add_executable(dflowfm_io_api_tests
    ErrorHandlingTest.cpp
    StringStorageTest.cpp
)

target_link_libraries(dflowfm_io_api_tests PRIVATE
    dflowfm_io_api
    GTest::gtest_main
)

if(WIN32)
    add_custom_command(TARGET dflowfm_io_api_tests POST_BUILD
        COMMAND ${CMAKE_COMMAND} -E copy
            -t $<TARGET_FILE_DIR:dflowfm_io_api_tests>
            $<TARGET_RUNTIME_DLLS:dflowfm_io_api_tests>
        COMMAND_EXPAND_LISTS
        VERBATIM
    )
endif()

target_include_directories(dflowfm_io_api_tests PRIVATE
    ${DFLOWFM_IO_API_PRIVATE_HEADER_DIR}
)

include(GoogleTest)
gtest_discover_tests(dflowfm_io_api_tests
    DISCOVERY_MODE PRE_TEST
)

if(Python3_FOUND)
    cmake_path(SET PYTHON_SRC_DIR NORMALIZE "${CMAKE_CURRENT_SOURCE_DIR}/../wrappers/python/src")
    cmake_path(SET PYTHON_TEST_DIR NORMALIZE "${CMAKE_CURRENT_SOURCE_DIR}/../wrappers/python/tests")
    add_test(
        NAME dflowfm_io_python_tests
        COMMAND ${Python3_EXECUTABLE} -m unittest discover -s ${PYTHON_TEST_DIR} -p "test_*.py" -v
    )
    set_tests_properties(dflowfm_io_python_tests PROPERTIES
        ENVIRONMENT_MODIFICATION "PYTHONPATH=path_list_prepend:${PYTHON_SRC_DIR}"
    )
endif()
