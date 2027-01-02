# This file is part of Fortuno
# SPDX-FileCopyrightText: The Fortuno authors
# SPDX-License-Identifier: BSD-2-Clause-Patent

# Folder for generated mod-files
set(moduledir "${CMAKE_CURRENT_BINARY_DIR}/modules")

# Sets up the common properties of the Fortuno libraries
function (fortuno_setup_library target)

  add_library(Fortuno::${target} ALIAS ${target})

  target_include_directories(
    ${target} PUBLIC
    $<BUILD_INTERFACE:${moduledir}>
    $<INSTALL_INTERFACE:${CMAKE_INSTALL_LIBDIR}/${FORTUNO_INSTALL_MODULEDIR}>
  )
  set_target_properties(
    ${target}
    PROPERTIES
      VERSION ${PROJECT_VERSION}
      # TODO: change to ${PROJECT_VERSION_MAJOR} once project version reaches 1.0
      SOVERSION ${PROJECT_VERSION_MAJOR}.${PROJECT_VERSION_MINOR}
      EXPORT_NAME ${target}
      OUTPUT_NAME ${target}
      Fortran_MODULE_DIRECTORY "${moduledir}"
  )

endfunction ()


add_library(fortuno)
target_sources(fortuno PRIVATE fortuno.f90)
add_subdirectory(fortuno)
target_compile_options(fortuno PRIVATE ${FORTUNO_THREADSAFE_FLAGS})
target_link_options(fortuno PRIVATE ${FORTUNO_THREADSAFE_FLAGS})
# Propagate include directory, so that all user projects using Fortuno can automatically access it
target_link_libraries(fortuno PUBLIC Fortuno::fortuno_include_dir)
if (FORTUNO_WITH_COARRAY)
  # In a coarray enabled build, all libraries and the code using them must be compiled (Fortran
  # sources only) and linked with the coarray flags, as some compilers (e.g. gfortran) change the
  # layout of derived types with allocatable components in coarray mode. All other Fortuno libraries
  # link to fortuno, so the flags are set (publicly) here. At link time, the flags and the coarray
  # link libraries are only applied to executables, as they may pull in a static coarray runtime
  # (e.g. gfortran's libcaf_shmem.a), which can not be linked into shared libraries.
  target_compile_options(
    fortuno PUBLIC "$<$<COMPILE_LANGUAGE:Fortran>:${FORTUNO_COARRAY_COMPILE_OPTIONS}>"
  )
  target_link_options(
    fortuno PUBLIC
    "$<$<STREQUAL:$<TARGET_PROPERTY:TYPE>,EXECUTABLE>:${FORTUNO_COARRAY_LINK_OPTIONS}>"
  )
  target_link_libraries(
    fortuno INTERFACE
    "$<$<STREQUAL:$<TARGET_PROPERTY:TYPE>,EXECUTABLE>:${FORTUNO_COARRAY_LINK_ITEMS}>"
  )
endif ()
fortuno_setup_library(fortuno)
set(install_targets fortuno)

if (FORTUNO_WITH_SERIAL)
  add_library(fortuno_serial)
  target_sources(fortuno_serial PRIVATE fortuno_serial.f90)
  add_subdirectory(fortuno_serial)
  target_link_libraries(fortuno_serial PUBLIC Fortuno::fortuno)
  fortuno_setup_library(fortuno_serial)
  list(APPEND install_targets fortuno_serial)
endif ()

if (FORTUNO_WITH_MPI)
  add_library(fortuno_mpi)
  target_sources(fortuno_mpi PRIVATE fortuno_mpi.F90)
  add_subdirectory(fortuno_mpi)
  target_compile_definitions(fortuno_mpi PRIVATE FORTUNO_WITH_MPI)
  # MPI is public, as the interface of the library contains derived types of the mpi_f08 module
  target_link_libraries(fortuno_mpi PUBLIC Fortuno::fortuno MPI::MPI_Fortran)
  fortuno_setup_library(fortuno_mpi)
  list(APPEND install_targets fortuno_mpi)
endif ()

if (FORTUNO_WITH_COARRAY)
  add_library(fortuno_coarray)
  target_sources(fortuno_coarray PRIVATE fortuno_coarray.F90)
  add_subdirectory(fortuno_coarray)
  target_compile_definitions(fortuno_coarray PRIVATE FORTUNO_WITH_COARRAY)
  target_link_libraries(fortuno_coarray PUBLIC Fortuno::fortuno)
  fortuno_setup_library(fortuno_coarray)
  list(APPEND install_targets fortuno_coarray)
endif ()


if (FORTUNO_INSTALL)
  install(
    TARGETS ${install_targets}
    EXPORT FortunoTargets
    LIBRARY
      DESTINATION "${CMAKE_INSTALL_LIBDIR}"
      COMPONENT Fortuno_runtime
      NAMELINK_COMPONENT Fortuno_development
    ARCHIVE
      DESTINATION "${CMAKE_INSTALL_LIBDIR}"
      COMPONENT Fortuno_development
    RUNTIME
      DESTINATION "${CMAKE_INSTALL_BINDIR}"
      COMPONENT Fortuno_runtime
  )
  install(
    DIRECTORY "${moduledir}/"
    DESTINATION "${CMAKE_INSTALL_LIBDIR}/${FORTUNO_INSTALL_MODULEDIR}"
    COMPONENT Fortuno_development
  )
endif ()
