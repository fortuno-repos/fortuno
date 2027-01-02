# Licensed under the BSD Zero Clause License
# May be freely copied, modified and used without attribution.
# SPDX-FileCopyrightText: The Fortuno authors
# SPDX-License-Identifier: 0BSD

# Example for a project with unit tests using the serial interface of Fortuno and Fypp macros

cmake_minimum_required(VERSION 3.25...4.1)

project(fortuno_example_serial_fypp LANGUAGES Fortran)

# Use Fortuno from the enclosing source tree, if available, or find an installed one
if (NOT TARGET Fortuno::fortuno_serial)
  find_package(Fortuno REQUIRED COMPONENTS serial)
endif ()

find_program(FYPP_EXECUTABLE fypp REQUIRED)

# The library to be tested
add_library(example_serial_fypp_mylib mylib.f90)

# Preprocess the Fypp source files
set(
  fypp_sources
  test_fixtured_fypp
  test_parametrized_fypp
  test_simple_fypp
)
set(f90_sources)
foreach (fypp_source IN LISTS fypp_sources)
  set(f90_source "${CMAKE_CURRENT_BINARY_DIR}/${fypp_source}.f90")
  add_custom_command(
    OUTPUT "${f90_source}"
    COMMAND ${FYPP_EXECUTABLE} "-I${Fortuno_FYPP_INCLUDE_DIR}"
        "${CMAKE_CURRENT_SOURCE_DIR}/${fypp_source}.fypp" "${f90_source}"
    MAIN_DEPENDENCY "${CMAKE_CURRENT_SOURCE_DIR}/${fypp_source}.fypp"
    VERBATIM
  )
  list(APPEND f90_sources "${f90_source}")
endforeach ()

# The app running the unit tests
add_executable(
  example_serial_fypp_testapp
  testapp.f90
  ${f90_sources}
)
target_link_libraries(example_serial_fypp_testapp PRIVATE example_serial_fypp_mylib Fortuno::fortuno_serial)

# Note: some of the tests fail on purpose to demonstrate how Fortuno reports failures
if (PROJECT_IS_TOP_LEVEL)
  enable_testing()
  add_test(NAME example_serial_fypp COMMAND example_serial_fypp_testapp)
endif ()
