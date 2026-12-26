# This file is part of Fortuno.
# Licensed under the BSD-2-Clause Plus Patent license.
# SPDX-License-Identifier: BSD-2-Clause-Patent

# Sets up the build type.
function (fortuno_setup_build_type default_build_type)

  get_property(_multiConfig GLOBAL PROPERTY GENERATOR_IS_MULTI_CONFIG)
  if(_multiConfig)
    message(STATUS "Build type multi-config (build type selected at the build step)")
  else()
    if(NOT CMAKE_BUILD_TYPE)
      message(STATUS "Build type ${default_build_type} (default single-config)")
      set(CMAKE_BUILD_TYPE "${default_build_type}" CACHE STRING "Build type" FORCE)
      set_property(CACHE CMAKE_BUILD_TYPE PROPERTY HELPSTRING "Choose the type of build")
      set_property(
        CACHE CMAKE_BUILD_TYPE PROPERTY STRINGS "Debug" "Release" "RelWithDebInfo"
      )
    else()
      message(STATUS "Fortuno: build type: ${CMAKE_BUILD_TYPE} (manually selected single-config)")
    endif()
  endif()

endfunction()


# Checks whether the version in the Fortran sources is consistent with the project version.
function (fortuno_check_source_version)

  set(_version_file "${PROJECT_SOURCE_DIR}/src/fortuno/version.f90")
  set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS "${_version_file}")
  file(READ "${_version_file}" _content)
  if (NOT _content MATCHES "versions\\(3\\) = \\[([0-9]+), *([0-9]+), *([0-9]+)\\]")
    message(FATAL_ERROR "Could not extract the version from ${_version_file}")
  endif ()
  set(_source_version "${CMAKE_MATCH_1}.${CMAKE_MATCH_2}.${CMAKE_MATCH_3}")
  if (NOT _source_version VERSION_EQUAL PROJECT_VERSION)
    message(FATAL_ERROR
      "Version in ${_version_file} (${_source_version}) differs from the version in the file "
      "VERSION (${PROJECT_VERSION})"
    )
  endif ()

endfunction ()


# Provides backwards compatibility for a renamed option.
#
# If the old name is set, its value is used for the new one. The new name is only set as normal
# variable (which takes precedence over the option defined later), so that later changes of the old
# one are respected in already configured build folders. Must be called before the new option is
# defined. If both names are set to different values, the old one is ignored with a warning.
#
function (fortuno_rename_option old new)

  if (NOT DEFINED ${old})
    return()
  endif ()
  if (NOT DEFINED ${new})
    message(DEPRECATION "Option ${old} is deprecated, use ${new} instead")
    set(${new} "${${old}}" PARENT_SCOPE)
  elseif (NOT "${${old}}" STREQUAL "${${new}}")
    message(WARNING
      "Ignoring deprecated option ${old} (${${old}}), as ${new} is already set (${${new}}). "
      "Remove ${old} from the CMake cache (-U ${old}) to silence this warning."
    )
  endif ()

endfunction ()


# Provides backwards compatibility for the old coarray options.
#
# The separate compiler and linker flags were replaced by one option containing both.
#
function (fortuno_rename_coarray_flags)

  if (DEFINED FORTUNO_COARRAY_FLAGS)
    foreach (_old IN ITEMS FORTUNO_FFLAGS_COARRAY FORTUNO_LDFLAGS_COARRAY)
      fortuno_rename_option(${_old} FORTUNO_COARRAY_FLAGS)
    endforeach ()
    return()
  endif ()

  if (NOT DEFINED FORTUNO_FFLAGS_COARRAY AND NOT DEFINED FORTUNO_LDFLAGS_COARRAY)
    return()
  endif ()
  if (DEFINED FORTUNO_LDFLAGS_COARRAY
      AND NOT "${FORTUNO_LDFLAGS_COARRAY}" STREQUAL "${FORTUNO_FFLAGS_COARRAY}")
    message(FATAL_ERROR
      "The deprecated options FORTUNO_FFLAGS_COARRAY (${FORTUNO_FFLAGS_COARRAY}) and "
      "FORTUNO_LDFLAGS_COARRAY (${FORTUNO_LDFLAGS_COARRAY}) differ. Use FORTUNO_COARRAY_FLAGS for "
      "the flags needed for compiling and linking and FORTUNO_COARRAY_LINK_LIBRARIES for additional "
      "libraries instead."
    )
  endif ()
  message(DEPRECATION
    "Options FORTUNO_FFLAGS_COARRAY and FORTUNO_LDFLAGS_COARRAY are deprecated, use "
    "FORTUNO_COARRAY_FLAGS instead"
  )
  # The old options were lists, the new one contains flags as on the command line
  list(JOIN FORTUNO_FFLAGS_COARRAY " " _flags)
  set(FORTUNO_COARRAY_FLAGS "${_flags}" PARENT_SCOPE)

endfunction ()


# Sets up the coarray flags.
#
# No default flags are chosen, so that the coarray runtime is always selected explicitly by whoever
# builds Fortuno. If the compiler needs flags, but none were set, the check below fails. The flags
# are used to compile and link, FORTUNO_COARRAY_LINK_LIBRARIES only to link. The latter are passed
# as link libraries, so that they follow the object files and libraries on the link line (as needed
# for static libraries). Sets FORTUNO_COARRAY_COMPILE_OPTIONS, FORTUNO_COARRAY_LINK_OPTIONS and
# FORTUNO_COARRAY_LINK_ITEMS (lists) in the parent scope.
#
function (fortuno_setup_coarray_flags)

  message(STATUS "Coarray flags: ${FORTUNO_COARRAY_FLAGS}")
  message(STATUS "Coarray link libraries: ${FORTUNO_COARRAY_LINK_LIBRARIES}")
  # The check below can not detect the missing flag, as the program is built also without it
  if (CMAKE_Fortran_COMPILER_ID STREQUAL "NAG" AND FORTUNO_COARRAY_FLAGS STREQUAL "")
    message(WARNING
      "FORTUNO_COARRAY_FLAGS is empty. The NAG compiler creates programs running on a single image "
      "only, unless the flag '-coarray' is specified."
    )
  endif ()

  separate_arguments(FORTUNO_COARRAY_COMPILE_OPTIONS NATIVE_COMMAND "${FORTUNO_COARRAY_FLAGS}")
  separate_arguments(FORTUNO_COARRAY_LINK_OPTIONS NATIVE_COMMAND "${FORTUNO_COARRAY_FLAGS}")
  separate_arguments(
    FORTUNO_COARRAY_LINK_ITEMS NATIVE_COMMAND "${FORTUNO_COARRAY_LINK_LIBRARIES}"
  )

  # Check whether a program using the coarray features needed by Fortuno can be built with the
  # flags. The program is only linked, not run, as some coarray runtimes need a launcher (e.g. cafrun
  # for OpenCoarrays). The check is only repeated, if the flags changed since the last success.
  set(_checked_flags "${FORTUNO_COARRAY_FLAGS};${FORTUNO_COARRAY_LINK_LIBRARIES}")
  if (NOT _checked_flags STREQUAL "${FORTUNO_COARRAY_CHECKED_FLAGS}")
    try_compile(
      _compile_result
      SOURCE_FROM_CONTENT check_coarray.f90 [=[
program check_coarray
  implicit none
  integer, allocatable :: array(:)[:]
  integer :: val
  allocate(array(1)[*])
  array(1) = this_image()
  sync all
  val = array(1)[1]
  call co_broadcast(val, 1)
  call co_reduce(val, largest)
  if (val /= 1 .or. num_images() < 1) error stop
contains
  pure function largest(lhs, rhs) result(res)
    integer, intent(in) :: lhs, rhs
    integer :: res
    res = max(lhs, rhs)
  end function largest
end program check_coarray
]=]
      COMPILE_DEFINITIONS ${FORTUNO_COARRAY_COMPILE_OPTIONS}
      LINK_OPTIONS ${FORTUNO_COARRAY_LINK_OPTIONS}
      LINK_LIBRARIES ${FORTUNO_COARRAY_LINK_ITEMS}
      OUTPUT_VARIABLE _compile_output
    )
    if (NOT _compile_result)
      message(FATAL_ERROR
        "Building a coarray program failed with the coarray flags '${FORTUNO_COARRAY_FLAGS}' and "
        "link libraries '${FORTUNO_COARRAY_LINK_LIBRARIES}'. Set FORTUNO_COARRAY_FLAGS (and "
        "FORTUNO_COARRAY_LINK_LIBRARIES if needed) as required by your compiler, e.g. '-coarray' "
        "for ifx and nagfor or '-fcoarray=shared' for recent gfortran versions."
        "\n"
        "Compilation output:\n${_compile_output}"
      )
    endif ()
    message(STATUS "Checking coarray program - builds")
    set(FORTUNO_COARRAY_CHECKED_FLAGS
      "${_checked_flags}" CACHE INTERNAL "Successfully checked flags"
    )
  endif ()

  return(
    PROPAGATE
    FORTUNO_COARRAY_COMPILE_OPTIONS FORTUNO_COARRAY_LINK_OPTIONS FORTUNO_COARRAY_LINK_ITEMS
  )

endfunction ()


# Warns at install time, if the config file of an older Fortuno version is found in the target folder.
#
# Up to version 0.1.0, the config file was named FortunoConfig.cmake. CMake prefers this name over
# fortuno-config.cmake, so that a left-over file would hide the newly installed version.
# TODO: Remove this check, once upgrading from version 0.1.0 is not relevant any more.
#
function (fortuno_install_stale_config_check config_install_dir)

  install(
    CODE "set(_fortuno_config_dir \"${config_install_dir}\")"
    COMPONENT Fortuno_development
  )
  install(
    CODE [=[
cmake_path(ABSOLUTE_PATH _fortuno_config_dir BASE_DIRECTORY "${CMAKE_INSTALL_PREFIX}")
if (EXISTS "$ENV{DESTDIR}${_fortuno_config_dir}/FortunoConfig.cmake")
  message(WARNING
    "Found config files of an older Fortuno version, which hide the version being installed. Remove "
    "FortunoConfig*.cmake and FortunoTargets*.cmake from $ENV{DESTDIR}${_fortuno_config_dir}"
  )
endif ()
]=]
    COMPONENT Fortuno_development
  )

endfunction ()
