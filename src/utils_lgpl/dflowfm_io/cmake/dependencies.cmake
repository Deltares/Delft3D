# GoogleTest: when built as part of Delft3D, the parent build provides it via Conan.
# A standalone build has no Conan setup, so it fetches GoogleTest from GitHub instead.
if(NOT TARGET GTest::gtest_main)
    if(NOT PROJECT_IS_TOP_LEVEL)
        message(FATAL_ERROR "GTest::gtest_main is not available. The parent build must provide GoogleTest.")
    endif()

    include(FetchContent)
    FetchContent_Declare(
        googletest
        GIT_REPOSITORY https://github.com/google/googletest.git
        GIT_TAG v1.18.0
    )
    set(INSTALL_GTEST OFF CACHE BOOL "" FORCE)
    FetchContent_MakeAvailable(googletest)
endif()
