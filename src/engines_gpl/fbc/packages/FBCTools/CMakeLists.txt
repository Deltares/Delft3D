# CMake settings
cmake_minimum_required(VERSION 3.10.0)

set(CMAKE_MODULE_PATH ${CMAKE_CURRENT_SOURCE_DIR}/cmake/macros)

# Project name
project(FBCTools)

if(${CMAKE_SYSTEM_NAME} MATCHES "Linux")
  # when makeing a relocatable / standalone install make sure the libraries can be found in the install dir (or $ORIGIN)
  set(CMAKE_INSTALL_RPATH "$ORIGIN:$ORIGIN/../lib")
  set(CMAKE_INSTALL_RPATH_USE_LINK_PATH TRUE)
endif()

# Enable position independent code for libraries
set(CMAKE_POSITION_INDEPENDENT_CODE TRUE)

# Enable OpenMP
find_package(OpenMP)
if(OpenMP_FOUND)
    add_compile_options("${OpenMP_CXX_FLAGS}")
endif()

# Boost C++, Xerces-C++ and the CodeSynthesis XSD support library are provided by
# Conan packages, see src/cmake/CMakeLists.txt. The top level find_package calls
# already define the targets when FBCTools is built as part of a Delft3D configuration.
if(NOT TARGET Boost::filesystem)
    find_package(Boost CONFIG REQUIRED COMPONENTS filesystem date_time)
endif()
if(NOT TARGET XercesC::XercesC)
    find_package(XercesC CONFIG REQUIRED)
endif()
if(NOT TARGET codesynthesis-xsd::codesynthesis-xsd)
    find_package(codesynthesis-xsd CONFIG REQUIRED)
endif()

# Set warning levels
if(MSVC)
    set(CMAKE_CXX_FLAGS_DEBUG "${CMAKE_CXX_FLAGS_DEBUG} /W3")
    set(CMAKE_C_FLAGS_DEBUG   "${CMAKE_C_FLAGS_DEBUG} /W3")
else()
    set(CMAKE_CXX_FLAGS_DEBUG "${CMAKE_CXX_FLAGS_DEBUG} -Wall")
    set(CMAKE_C_FLAGS_DEBUG   "${CMAKE_C_FLAGS_DEBUG} -Wall")
endif()

if(MSVC)
    set(CMAKE_CXX_FLAGS_RELEASE "${CMAKE_CXX_FLAGS_RELEASE} /W0")
    set(CMAKE_C_FLAGS_RELEASE   "${CMAKE_C_FLAGS_RELEASE} /W0")
endif()

set (version_include_dir ${PROJECT_SOURCE_DIR}/../../version/)

# Add project include directories

include_directories("${CMAKE_SOURCE_DIR}/../version_includes")
include_directories("${version_include_dir}")
include_directories("${PROJECT_SOURCE_DIR}/src")
include_directories("${PROJECT_SOURCE_DIR}/src/dataBinding")
include_directories("${PROJECT_SOURCE_DIR}/src/optimizationProblem")
include_directories("${PROJECT_SOURCE_DIR}/src/postprocess")
include_directories("${PROJECT_SOURCE_DIR}/src/schematization")
include_directories("${PROJECT_SOURCE_DIR}/src/timeseries")
include_directories("${PROJECT_SOURCE_DIR}/src/utilities")

# Add source folder (FBCTools_static target)
add_subdirectory(src)


if(${CMAKE_SYSTEM_NAME} MATCHES "Windows")
# Define FBCTools executable
    add_executable(FBCTools src/rtcTools.cpp ${version_include_dir}/fbc_version.rc)

# Define BMI library
    add_library(FBCTools_BMI SHARED src/rtcToolsBMI.cpp src/bmi.h ${version_include_dir}/fbc_version.rc)

elseif(${CMAKE_SYSTEM_NAME} MATCHES "Linux")
# Define FBCTools executable
    add_executable(FBCTools src/rtcTools.cpp)

# Define BMI library
    add_library(FBCTools_BMI SHARED src/rtcToolsBMI.cpp src/bmi.h)
endif()

# Link dependencies
if(${CMAKE_SYSTEM_NAME} MATCHES "Windows")
    set(LINK_LIBRARIES FBCTools_static
                       codesynthesis-xsd::codesynthesis-xsd
                       XercesC::XercesC
                       Boost::filesystem
                       Boost::date_time)
elseif(${CMAKE_SYSTEM_NAME} MATCHES "Linux")
    set(LINK_LIBRARIES FBCTools_static
                       codesynthesis-xsd::codesynthesis-xsd
                       XercesC::XercesC
                       dl
                       Boost::date_time
                       Boost::filesystem)
endif()

if(OpenMP_CXX_FOUND)
    set(LINK_LIBRARIES ${LINK_LIBRARIES} OpenMP::OpenMP_CXX)
endif()

target_link_libraries(FBCTools PRIVATE ${LINK_LIBRARIES})
target_link_libraries(FBCTools_BMI PRIVATE ${LINK_LIBRARIES})
#target_link_libraries(FBCTools_BMI PRIVATE ${Boost_LIBRARIES})
# Define how the files should be structured within Visual Studio
source_group(TREE ${CMAKE_CURRENT_SOURCE_DIR} FILES ${source_files})
set_target_properties (FBCTools PROPERTIES FOLDER engines_gpl/fbc)
set_target_properties (FBCTools_BMI PROPERTIES FOLDER engines_gpl/fbc)

#------------------------------
# configure installer for linux
set(FBC_SUPPORT_FILES
  ${PROJECT_SOURCE_DIR}/xsd/pi_diag.xsd
  ${PROJECT_SOURCE_DIR}/xsd/pi_modelparameters.xsd
  ${PROJECT_SOURCE_DIR}/xsd/pi_run.xsd
  ${PROJECT_SOURCE_DIR}/xsd/pi_sharedtypes.xsd
  ${PROJECT_SOURCE_DIR}/xsd/pi_state.xsd
  ${PROJECT_SOURCE_DIR}/xsd/pi_timeseries.xsd
  ${PROJECT_SOURCE_DIR}/xsd/rtcDataConfig.xsd
  ${PROJECT_SOURCE_DIR}/xsd/rtcObjectiveConfig.xsd
  ${PROJECT_SOURCE_DIR}/xsd/rtcRuntimeConfig.xsd
  ${PROJECT_SOURCE_DIR}/xsd/rtcSharedTypes.xsd
  ${PROJECT_SOURCE_DIR}/xsd/rtcStateConfig.xsd
  ${PROJECT_SOURCE_DIR}/xsd/rtcToolsConfig.xsd
  ${PROJECT_SOURCE_DIR}/xsd/treeVector.xsd
)
  install(FILES ${FBC_SUPPORT_FILES} DESTINATION share/drtc)
  install(TARGETS FBCTools RUNTIME DESTINATION bin)
  install(TARGETS FBCTools_BMI RUNTIME DESTINATION bin
                               LIBRARY DESTINATION lib
  )
  if(WIN32)
     # Runtime dependencies (Boost, Xerces-C++) come from the Conan packages.
     install(FILES $<TARGET_RUNTIME_DLLS:FBCTools> DESTINATION bin)
     install(FILES $<TARGET_RUNTIME_DLLS:FBCTools_BMI> DESTINATION bin)
  endif()

if(TARGET GTest::gtest_main)
    add_subdirectory(test)
endif()
