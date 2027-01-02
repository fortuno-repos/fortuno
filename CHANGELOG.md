<!--
This file is part of Fortuno
SPDX-FileCopyrightText: The Fortuno authors
SPDX-License-Identifier: BSD-2-Clause-Patent
-->

# Changelog


## Unreleased

### New features

- Fpm projects (fpm 0.13 or newer) can use the Fortuno repository directly. The
  MPI and coarray interfaces are requested with the features `mpi` and `coarray`.

- The interfaces can be requested as components, e.g.
  `find_package(Fortuno REQUIRED COMPONENTS mpi)`.

- All targets linking to Fortuno obtain the necessary coarray flags
  automatically.

- The variables `Fortuno_FYPP_INCLUDE_DIR` and `Fortuno_COARRAY_COMPILE_OPTIONS`
  are provided to projects using Fortuno.

- The examples are standalone CMake projects.

- The number of images, the launcher and the environment variables used for
  Fortuno's own coarray tests can be configured with the
  `FORTUNO_TEST_COARRAY_*` options.

- Fortuno is compliant with the [REUSE specification](https://reuse.software).


### Changes

- The repositories `fortuno-fpm-serial`, `fortuno-fpm-mpi` and
  `fortuno-fpm-coarray` are deprecated. Use directly the Fortuno repository
  instead with fpm.

- The examples are licensed under the BSD Zero Clause License (`0BSD`), so that
  they can be freely copied into other projects without attribution.

- CMake 3.25 or newer is required.

- The coarray flags must be specified explicitly with `FORTUNO_COARRAY_FLAGS`.
  There are no compiler dependent defaults any more. The option replaces
  `FORTUNO_FFLAGS_COARRAY` and `FORTUNO_LDFLAGS_COARRAY`.

- The MPI and the coarray interfaces can not be enabled in the same build any
  more, as the coarray flags are now applied to all Fortuno libraries. Use
  separate builds instead.

- If you install into a folder containing Fortuno 0.1.0, remove the files
  `FortunoConfig*.cmake` and `FortunoTargets*.cmake` in `lib/cmake/Fortuno` (or
  `lib64/cmake/Fortuno`). CMake would find the old version otherwise. A warning
  is issued during the installation in this case.

- Some options have been renamed. The old names still work, but are deprecated
  and will be removed in a future release:

  | Old name                     | New name                   |
  |------------------------------|----------------------------|
  | `FORTUNO_WITH_TESTS`         | `FORTUNO_BUILD_TESTS`      |
  | `FORTUNO_WITH_EXAMPLES`      | `FORTUNO_BUILD_EXAMPLES`   |
  | `FORTUNO_FFLAGS_THREADSAFE`  | `FORTUNO_THREADSAFE_FLAGS` |
  | `FORTUNO_LDFLAGS_THREADSAFE` | `FORTUNO_THREADSAFE_FLAGS` |
  | `FORTUNO_FFLAGS_COARRAY`     | `FORTUNO_COARRAY_FLAGS`    |
  | `FORTUNO_LDFLAGS_COARRAY`    | `FORTUNO_COARRAY_FLAGS`    |

- The Meson option `with_examples` has been renamed to `build_examples`. The old
  name still works, but is deprecated and will be removed in a future release.

- The options `FORTUNO_WITH_FPP` and `FORTUNO_FFLAGS_FPP` and the file
  `config.cmake` have been removed.


### Fixes

- Static libraries with the MPI interface can be used without looking up MPI
  first.

- The coarray interface can be built with multi-image runtimes of `gfortran`.

- Fortuno does not change the build type of projects including it any more.

- Fortuno can be built with tests, if the serial interface is disabled.
