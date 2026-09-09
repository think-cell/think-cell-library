cmake_minimum_required(VERSION 3.21)

project(
  tc_library_test
  VERSION 1.0
  LANGUAGES C CXX
)

set(CMAKE_CXX_STANDARD 23)

# cmake -S . -B build -DBoost_INCLUDE_DIR=C:\Libraries\boost_1_87_0/ -DBoost_LIBRARY_DIR=C:\Libraries\boost_1_87_0/
find_package(Boost 1.87 REQUIRED)

# Generate one cpp file per header
file(
  GLOB_RECURSE liststrLibrary
  LIST_DIRECTORIES false 
  CONFIGURE_DEPENDS
  RELATIVE ${CMAKE_SOURCE_DIR}/tc
  ${CMAKE_SOURCE_DIR}/tc/*.h
)

set(liststrLibraryCpp "")

foreach(strLibrary ${liststrLibrary})
  set(strLibraryCpp ${CMAKE_BINARY_DIR}/test/${strLibrary}.cpp)
  list(APPEND liststrLibraryCpp ${strLibraryCpp})

  file(WRITE ${strLibraryCpp} 
    "#include " \"${strLibrary}\"
  )
endforeach()

file(WRITE ${CMAKE_BINARY_DIR}/test/main.cpp
  "int main() { return 0; }"
)


# Test if each header compiles individually
add_executable(compile_test ${liststrLibraryCpp} ${CMAKE_BINARY_DIR}/test/main.cpp)
target_include_directories(compile_test PRIVATE ${CMAKE_SOURCE_DIR}/tc)
target_link_libraries(compile_test Boost::boost Boost::disable_autolinking)

# Run unit tests
enable_testing()
include(CTest)
list(APPEND CMAKE_CTEST_ARGUMENTS "--verbose")

file(
  GLOB_RECURSE liststrUnitTestFiles
  LIST_DIRECTORIES false 
  CONFIGURE_DEPENDS
  ${CMAKE_SOURCE_DIR}/tc/*.t.cpp
)

add_executable(unit_test ${liststrUnitTestFiles} ${CMAKE_BINARY_DIR}/test/main.cpp)
target_include_directories(unit_test PRIVATE ${CMAKE_SOURCE_DIR}/tc)
target_link_libraries(unit_test Boost::boost Boost::disable_autolinking)
add_test(NAME unit_test COMMAND unit_test)

if (CMAKE_CXX_COMPILER_ID STREQUAL "GNU")
  target_compile_options(compile_test PRIVATE "-Wno-non-template-friend" "-Wno-abi")
  target_compile_options(unit_test PRIVATE "-Wno-non-template-friend" "-Wno-abi")
elseif (CMAKE_CXX_COMPILER_ID MATCHES ".*Clang")
  target_compile_options(compile_test PRIVATE "-Wno-c++26-extensions")
  target_compile_options(unit_test PRIVATE "-fconstexpr-steps=8388608" "-Wno-c++26-extensions")
elseif (CMAKE_CXX_COMPILER_ID STREQUAL "MSVC")
  set(MSVC_COMPILE_OPTIONS
      /utf-8
      /Zc:preprocessor
      /constexpr:steps16777216
  )

  target_compile_options(compile_test PRIVATE ${MSVC_COMPILE_OPTIONS})
  target_compile_options(unit_test PRIVATE ${MSVC_COMPILE_OPTIONS})
endif()

