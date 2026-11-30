add_executable(dflowfm_io_api_tests
    ErrorHandlingTest.cpp
    StringStorageTest.cpp
)

target_link_libraries(dflowfm_io_api_tests PRIVATE GTest::gtest_main)

target_include_directories(dflowfm_io_api_tests PRIVATE
    ${DFLOWFM_IO_API_PRIVATE_HEADER_DIR}
    $<TARGET_PROPERTY:dflowfm_io_api,INTERFACE_INCLUDE_DIRECTORIES>
)

include(GoogleTest)
gtest_discover_tests(dflowfm_io_api_tests
    DISCOVERY_MODE PRE_TEST
)
