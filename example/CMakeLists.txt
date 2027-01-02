# Licensed under the BSD Zero Clause License
# May be freely copied, modified and used without attribution.
# SPDX-FileCopyrightText: The Fortuno authors
# SPDX-License-Identifier: 0BSD

list(APPEND CMAKE_MESSAGE_CONTEXT Example)

# The Fypp examples are only built, if Fypp is found
find_program(FYPP_EXECUTABLE fypp)
if (NOT FYPP_EXECUTABLE)
  message(STATUS "Fypp not found, skipping the Fypp examples")
endif ()

if (FORTUNO_WITH_SERIAL AND NOT FORTUNO_SKIP_SERIAL_EXAMPLES)
  add_subdirectory(serial)
  add_subdirectory(serial-fpp)
  if (FYPP_EXECUTABLE)
    add_subdirectory(serial-fypp)
  endif ()
endif ()

if (FORTUNO_WITH_MPI)
  add_subdirectory(mpi)
  add_subdirectory(mpi-fpp)
  if (FYPP_EXECUTABLE)
    add_subdirectory(mpi-fypp)
  endif ()
endif ()

if (FORTUNO_WITH_COARRAY)
  add_subdirectory(coarray)
  add_subdirectory(coarray-fpp)
  if (FYPP_EXECUTABLE)
    add_subdirectory(coarray-fypp)
  endif ()
endif ()
