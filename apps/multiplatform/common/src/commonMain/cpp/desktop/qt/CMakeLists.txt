cmake_minimum_required(VERSION 3.21)

project(sxqt LANGUAGES CXX)

set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_AUTOMOC ON)
set(CMAKE_CXX_VISIBILITY_PRESET hidden)

find_package(Qt6 REQUIRED COMPONENTS Gui Network Qml Quick)

add_library(sxqt SHARED sxqt.cpp)
target_link_libraries(sxqt PRIVATE Qt6::Gui Qt6::Network Qt6::Qml Qt6::Quick)

if(UNIX AND NOT APPLE)
    find_package(X11 REQUIRED)
    target_link_libraries(sxqt PRIVATE X11::X11)
    set_target_properties(sxqt PROPERTIES
        BUILD_WITH_INSTALL_RPATH ON
        INSTALL_RPATH "$ORIGIN")
endif()
