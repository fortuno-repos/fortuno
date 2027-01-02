# Licensed under the BSD Zero Clause License
# May be freely copied, modified and used without attribution.
# SPDX-FileCopyrightText: The Fortuno authors
# SPDX-License-Identifier: 0BSD

# Example for a project with unit tests using the MPI interface of Fortuno and fpp-style macros

cmake_minimum_required(VERSION 3.25...4.1)

project(fortuno_example_mpi_fpp LANGUAGES Fortran)

# Use Fortuno from the enclosing source tree, if available, or find an installed one (which also
# finds MPI)
if (NOT TARGET Fortuno::fortuno_mpi)
  find_package(Fortuno REQUIRED COMPONENTS mpi)
endif ()

# The library to be tested
add_library(example_mpi_fpp_mylib mylib.f90)
target_link_libraries(example_mpi_fpp_mylib PRIVATE MPI::MPI_Fortran)

# The app running the unit tests
add_executable(
  example_mpi_fpp_testapp
  testapp.f90
  test_simple_fpp.F90
)
target_link_libraries(example_mpi_fpp_testapp PRIVATE example_mpi_fpp_mylib Fortuno::fortuno_mpi)
if (CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
  # The expanded macros can exceed the default line length limit
  target_compile_options(example_mpi_fpp_testapp PRIVATE -ffree-line-length-none)
endif ()

# Note: when run with more than two processes, some of the tests fail on purpose to demonstrate how
# Fortuno reports failures
if (PROJECT_IS_TOP_LEVEL)
  enable_testing()
  add_test(
    NAME example_mpi_fpp
    COMMAND ${MPIEXEC_EXECUTABLE} ${MPIEXEC_NUMPROC_FLAG} 2 ${MPIEXEC_PREFLAGS}
        $<TARGET_FILE:example_mpi_fpp_testapp> ${MPIEXEC_POSTFLAGS}
  )
endif ()
