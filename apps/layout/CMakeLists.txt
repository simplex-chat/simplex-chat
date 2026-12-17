cmake_minimum_required(VERSION 3.18)
project(sxlayout C CXX)

option(SXL_TESTS "test programs" ON)

set(CMAKE_C_STANDARD 11)
set(CMAKE_C_STANDARD_REQUIRED ON)
set(CMAKE_CXX_STANDARD 11)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_C_VISIBILITY_PRESET hidden)
set(CMAKE_CXX_VISIBILITY_PRESET hidden)
set(CMAKE_VISIBILITY_INLINES_HIDDEN ON)
set(CMAKE_POSITION_INDEPENDENT_CODE ON)

add_compile_options(-O2 -ffunction-sections -fdata-sections)
if(APPLE)
  add_link_options(-Wl,-dead_strip)
else()
  add_link_options(-Wl,--gc-sections)
endif()

add_library(sxlayout-objects OBJECT src/sxlayout.c src/layout.c src/solver-kiwi.cpp)
target_include_directories(sxlayout-objects PUBLIC include PRIVATE src kiwi)

add_library(sxlayout STATIC $<TARGET_OBJECTS:sxlayout-objects>)
target_include_directories(sxlayout PUBLIC include)

add_library(sxlayout-shared SHARED $<TARGET_OBJECTS:sxlayout-objects>)
set_target_properties(sxlayout-shared PROPERTIES OUTPUT_NAME sxlayout LINKER_LANGUAGE CXX)

if(NOT WIN32)
  target_link_libraries(sxlayout PUBLIC m)
  target_link_libraries(sxlayout-shared PRIVATE m)
endif()

if(SXL_TESTS)
  foreach(test records conform api)
    add_executable(sxlayout-${test} tests/${test}.c)
    target_include_directories(sxlayout-${test} PRIVATE src)
    target_link_libraries(sxlayout-${test} sxlayout)
    set_target_properties(sxlayout-${test} PROPERTIES LINKER_LANGUAGE CXX)
  endforeach()
endif()
