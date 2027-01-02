# This file is part of Fortuno.
# Licensed under the BSD-2-Clause Plus Patent license.
# SPDX-License-Identifier: BSD-2-Clause-Patent

# Tests of the examples as standalone projects using an installed Fortuno
#
# Fortuno is installed into a fresh prefix within the build tree, each example project is built
# against it (in the same configuration as Fortuno) and the resulting executables are run.

list(APPEND CMAKE_MESSAGE_CONTEXT Integration)

set(prefix "${CMAKE_CURRENT_BINARY_DIR}/install")

# Multi-config generators place the executables into a configuration dependent sub-folder
get_property(is_multi_config GLOBAL PROPERTY GENERATOR_IS_MULTI_CONFIG)
set(config_subdir "$<${is_multi_config}:/$<CONFIG>>")

# Settings passed to all projects, so that they are built in the same way as Fortuno
set(common_options "-DCMAKE_Fortran_COMPILER=${CMAKE_Fortran_COMPILER}")
foreach (
  var IN ITEMS
  CMAKE_Fortran_FLAGS CMAKE_Fortran_FLAGS_DEBUG CMAKE_Fortran_FLAGS_RELEASE
  CMAKE_Fortran_FLAGS_RELWITHDEBINFO CMAKE_Fortran_FLAGS_MINSIZEREL CMAKE_EXE_LINKER_FLAGS
  CMAKE_SHARED_LINKER_FLAGS
)
  list(APPEND common_options "-D${var}=${${var}}")
endforeach ()

# Additional settings for the projects using the installed Fortuno (all except the subproject test)
set(installed_fortuno_options "-DCMAKE_BUILD_TYPE=$<CONFIG>" "-DCMAKE_PREFIX_PATH=${prefix}")
find_program(FYPP_EXECUTABLE fypp)
if (FYPP_EXECUTABLE)
  list(APPEND installed_fortuno_options "-DFYPP_EXECUTABLE=${FYPP_EXECUTABLE}")
endif ()
if (MPI_Fortran_COMPILER)
  list(APPEND installed_fortuno_options "-DMPI_Fortran_COMPILER=${MPI_Fortran_COMPILER}")
endif ()


add_test(
  NAME install_fortuno
  COMMAND ${CMAKE_COMMAND} -DBINARY_DIR=${PROJECT_BINARY_DIR} -DPREFIX=${prefix}
      -DCONFIG=$<CONFIG> -P ${CMAKE_CURRENT_SOURCE_DIR}/install.cmake
)
set_tests_properties(install_fortuno PROPERTIES FIXTURES_SETUP fortuno_installed)


# Adds a test configuring and building a project
#
# Usage: fortuno_add_build_test(
#   NAME <name> SOURCE_DIR <dir> BUILD_DIR <dir> PROJECT <project> [NO_BUILD_TYPE]
#   [OPTIONS <option>...]
# )
#
# The test provides the fixture <name>. With NO_BUILD_TYPE, the build type is left unset (except for
# multi-config generators, where the configuration is selected when building).
#
function (fortuno_add_build_test)
  cmake_parse_arguments(
    PARSE_ARGV 0 arg "NO_BUILD_TYPE" "NAME;SOURCE_DIR;BUILD_DIR;PROJECT" "OPTIONS"
  )
  # Note: CTest sets also CMAKE_BUILD_TYPE, if --build-config is specified
  set(build_config --build-config $<CONFIG>)
  if (arg_NO_BUILD_TYPE AND NOT is_multi_config)
    set(build_config)
  endif ()
  add_test(
    NAME ${arg_NAME}
    COMMAND ${CMAKE_CTEST_COMMAND}
      --build-and-test "${arg_SOURCE_DIR}" "${arg_BUILD_DIR}"
      --build-generator "${CMAKE_GENERATOR}"
      --build-makeprogram "${CMAKE_MAKE_PROGRAM}"
      --build-project ${arg_PROJECT}
      ${build_config}
      --build-options ${common_options} ${arg_OPTIONS}
  )
  set_tests_properties(${arg_NAME} PROPERTIES FIXTURES_SETUP ${arg_NAME})
endfunction ()


# Adds a test running an executable
#
# Usage: fortuno_add_run_test(
#   NAME <name> INTERFACE <serial|mpi|coarray> FIXTURE <fixture> EXECUTABLE <executable>
#   [NPROCS <nprocs>] [ARGS <argument>...]
# )
#
# NPROCS is the number of the MPI processes or coarray images (ignored for the serial interface).
#
function (fortuno_add_run_test)
  cmake_parse_arguments(PARSE_ARGV 0 arg "" "NAME;INTERFACE;FIXTURE;EXECUTABLE;NPROCS" "ARGS")
  set(launcher)
  set(postflags)
  set(nprocs ${arg_NPROCS})
  if (arg_INTERFACE STREQUAL "serial")
    set(nprocs 1)
  elseif (arg_INTERFACE STREQUAL "mpi")
    set(launcher ${MPIEXEC_EXECUTABLE} ${MPIEXEC_NUMPROC_FLAG} ${nprocs} ${MPIEXEC_PREFLAGS})
    set(postflags ${MPIEXEC_POSTFLAGS})
  elseif (FORTUNO_TEST_COARRAY_LAUNCHER)
    set(launcher ${FORTUNO_TEST_COARRAY_LAUNCHER} ${nprocs})
  endif ()

  add_test(NAME ${arg_NAME} COMMAND ${launcher} "${arg_EXECUTABLE}" ${postflags} ${arg_ARGS})
  # Parallel runs may hang, if one of the processes or images crashes
  set_tests_properties(
    ${arg_NAME} PROPERTIES PROCESSORS ${nprocs} TIMEOUT 60 FIXTURES_REQUIRED ${arg_FIXTURE}
  )
  # In coarray enabled builds, the serial examples are coarray programs as well
  if (FORTUNO_WITH_COARRAY)
    fortuno_get_coarray_env(env ${nprocs})
    set_tests_properties(${arg_NAME} PROPERTIES ENVIRONMENT "${env}")
  endif ()
endfunction ()


# Adds the tests for an example project
#
# Usage: fortuno_add_example_tests(
#   <name> INTERFACE <serial|mpi|coarray> TOTAL <total> FAILURE <regex>
#   [PASS_TOTAL <total>] [PASS_ARGS <argument>...] [CHECK_EXIT_CODES]
# )
#
# The examples contain tests failing on purpose (in the parallel examples only on every third
# process or image), and some of the serial ones fail at random. Therefore, two runs are checked:
#
# example_<name>_demo: runs all tests (with several processes or images) and checks whether the
#   number of all tests is TOTAL and a failure matching the regular expression FAILURE is reported.
# example_<name>_pass: runs only tests which must succeed (selected by PASS_ARGS, with two processes
#   or images) and checks whether the number of successful tests is PASS_TOTAL (default: TOTAL).
#
# As CTest ignores the exit code, if the output is checked, CHECK_EXIT_CODES adds further runs
# (example_<name>_exit_success, example_<name>_exit_failure) checking the exit codes only.
function (fortuno_add_example_tests name)
  cmake_parse_arguments(
    PARSE_ARGV 1 arg "CHECK_EXIT_CODES" "INTERFACE;TOTAL;FAILURE;PASS_TOTAL" "PASS_ARGS"
  )
  if (NOT DEFINED arg_PASS_TOTAL)
    set(arg_PASS_TOTAL ${arg_TOTAL})
  endif ()

  string(REPLACE "-" "_" id "example_${name}")
  set(build_dir "${CMAKE_CURRENT_BINARY_DIR}/${name}")
  fortuno_add_build_test(
    NAME ${id}_build
    SOURCE_DIR "${PROJECT_SOURCE_DIR}/example/${name}"
    BUILD_DIR "${build_dir}"
    PROJECT fortuno_${id}
    OPTIONS ${installed_fortuno_options}
  )
  set_tests_properties(${id}_build PROPERTIES FIXTURES_REQUIRED fortuno_installed)

  set(run_options
    INTERFACE ${arg_INTERFACE}
    FIXTURE ${id}_build
    EXECUTABLE "${build_dir}${config_subdir}/${id}_testapp"
  )

  # Memory leaks reported by the address sanitizer (if enabled) must not change the exit code
  set(sanitizer_env LSAN_OPTIONS=exitcode=0)

  set(demo_nprocs 1)
  if (arg_INTERFACE STREQUAL "mpi")
    set(demo_nprocs ${FORTUNO_TEST_MPI_NPROCS})
  elseif (arg_INTERFACE STREQUAL "coarray")
    set(demo_nprocs ${FORTUNO_TEST_COARRAY_NIMAGES})
  endif ()

  # The intended failures of the coarray examples do not occur with a single image
  if (NOT (arg_INTERFACE STREQUAL "coarray" AND coarray_single_image))
    fortuno_add_run_test(NAME ${id}_demo ${run_options} NPROCS ${demo_nprocs})
    set_tests_properties(
      ${id}_demo PROPERTIES
      PASS_REGULAR_EXPRESSION "${arg_FAILURE}.*# Test runs\nTotal: +${arg_TOTAL}\n.*FAILED"
    )
    if (arg_CHECK_EXIT_CODES)
      fortuno_add_run_test(NAME ${id}_exit_failure ${run_options} NPROCS ${demo_nprocs})
      set_tests_properties(${id}_exit_failure PROPERTIES WILL_FAIL TRUE)
      set_property(TEST ${id}_exit_failure APPEND PROPERTY ENVIRONMENT ${sanitizer_env})
    endif ()
  endif ()

  fortuno_add_run_test(NAME ${id}_pass ${run_options} NPROCS 2 ARGS ${arg_PASS_ARGS})
  set_tests_properties(
    ${id}_pass PROPERTIES
    PASS_REGULAR_EXPRESSION "# Test runs\nTotal: +${arg_PASS_TOTAL}\nSucceeded: +${arg_PASS_TOTAL} "
  )
  if (arg_CHECK_EXIT_CODES)
    fortuno_add_run_test(NAME ${id}_exit_success ${run_options} NPROCS 2 ARGS ${arg_PASS_ARGS})
    set_property(TEST ${id}_exit_success APPEND PROPERTY ENVIRONMENT ${sanitizer_env})
  endif ()
endfunction ()


if (FORTUNO_WITH_SERIAL AND NOT FORTUNO_SKIP_SERIAL_EXAMPLES)
  set(failure "Failed[^\n]*\\[run\\] simple/factorial_2\n")
  fortuno_add_example_tests(
    serial INTERFACE serial TOTAL 21 FAILURE "${failure}"
    PASS_TOTAL 2 PASS_ARGS simple/factorial_0 simple/factorial_1
    CHECK_EXIT_CODES
  )
  fortuno_add_example_tests(
    serial-fpp INTERFACE serial TOTAL 22 FAILURE "${failure}"
    PASS_TOTAL 2 PASS_ARGS factorial_0 simple/factorial_1
  )
  if (FYPP_EXECUTABLE)
    fortuno_add_example_tests(
      serial-fypp INTERFACE serial TOTAL 10 FAILURE "${failure}"
      PASS_TOTAL 2 PASS_ARGS factorial_0 simple/factorial_1
    )
  endif ()
endif ()

if (FORTUNO_WITH_MPI)
  if (FORTUNO_TEST_MPI_NPROCS LESS 3)
    message(FATAL_ERROR "FORTUNO_TEST_MPI_NPROCS must be at least 3")
  endif ()
  set(failure "Failing on rank 2 on purpose")
  fortuno_add_example_tests(
    mpi INTERFACE mpi TOTAL 1 FAILURE "${failure}" CHECK_EXIT_CODES
  )
  fortuno_add_example_tests(mpi-fpp INTERFACE mpi TOTAL 1 FAILURE "${failure}")
  if (FYPP_EXECUTABLE)
    fortuno_add_example_tests(mpi-fypp INTERFACE mpi TOTAL 2 FAILURE "${failure}")
  endif ()
endif ()

if (FORTUNO_WITH_COARRAY)
  # Detect settings creating programs with one image only: explicit choice (gfortran, nagfor) or
  # missing coarray flag (nagfor)
  set(coarray_single_image FALSE)
  if (FORTUNO_COARRAY_FLAGS MATCHES "coarray=single"
      OR (CMAKE_Fortran_COMPILER_ID STREQUAL "NAG" AND NOT FORTUNO_COARRAY_FLAGS MATCHES "-coarray"))
    set(coarray_single_image TRUE)
    message(STATUS "Coarray programs run with a single image, skipping the runs with failing tests")
  elseif (FORTUNO_TEST_COARRAY_NIMAGES LESS 3)
    message(FATAL_ERROR "FORTUNO_TEST_COARRAY_NIMAGES must be at least 3")
  endif ()
  set(failure "Failing on image 3 on purpose")
  fortuno_add_example_tests(
    coarray INTERFACE coarray TOTAL 1 FAILURE "${failure}" CHECK_EXIT_CODES
  )
  fortuno_add_example_tests(coarray-fpp INTERFACE coarray TOTAL 1 FAILURE "${failure}")
  if (FYPP_EXECUTABLE)
    fortuno_add_example_tests(coarray-fypp INTERFACE coarray TOTAL 2 FAILURE "${failure}")
  endif ()
endif ()


# Test of the lookup of an installed Fortuno without the requested component
fortuno_add_build_test(
  NAME missing_component
  SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/missing_component"
  BUILD_DIR "${CMAKE_CURRENT_BINARY_DIR}/missing_component"
  PROJECT fortuno_test_missing_component
  OPTIONS ${installed_fortuno_options}
)
set_tests_properties(missing_component PROPERTIES FIXTURES_REQUIRED fortuno_installed)


# Test of Fortuno as subproject. The build type is left unset, as the project checks that Fortuno
# does not set it.
set(build_dir "${CMAKE_CURRENT_BINARY_DIR}/subproject")
fortuno_add_build_test(
  NAME subproject_build
  SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/subproject"
  BUILD_DIR "${build_dir}"
  PROJECT fortuno_test_subproject
  NO_BUILD_TYPE
  OPTIONS "-DFORTUNO_SOURCE_DIR=${PROJECT_SOURCE_DIR}"
)
fortuno_add_run_test(
  NAME subproject_run INTERFACE serial FIXTURE subproject_build
  EXECUTABLE "${build_dir}${config_subdir}/testapp"
)
