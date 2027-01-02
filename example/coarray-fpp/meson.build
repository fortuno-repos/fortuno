# Licensed under the BSD Zero Clause License
# May be freely copied, modified and used without attribution.
# SPDX-FileCopyrightText: The Fortuno authors
# SPDX-License-Identifier: 0BSD

example_mylib_fpp_lib = library(
  'mylib',
  sources: ['mylib.f90'],
  install: false,
  fortran_args: fflags_coarray,
  link_args: ldflags_coarray,
)
example_mylib_fpp_dep = declare_dependency(
  link_with: example_mylib_fpp_lib,
)

example_testapp_exe = executable(
  'testapp',
  sources: [
    'test_simple_fpp.F90',
    'testapp.f90',
  ],
  dependencies: [example_mylib_fpp_dep, fortuno_coarray_dep],
  install: false,
  fortran_args: fflags_coarray,
  link_args: ldflags_coarray,
)
