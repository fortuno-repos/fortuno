<!--
Licensed under the BSD Zero Clause License
May be freely copied, modified and used without attribution.
SPDX-FileCopyrightText: The Fortuno authors
SPDX-License-Identifier: 0BSD
-->

# Fortuno examples

Documented examples demonstrating the usage of the Fortuno unit testing
framework for various test scenarios.

Each folder contains a standalone CMake project, which you can copy and use as a
starting point for your own project. To build and run an example (e.g. `serial`)
with an installed Fortuno, issue:

```sh
export CMAKE_PREFIX_PATH="${HOME}/opt/fortuno:${CMAKE_PREFIX_PATH}"
cmake -S serial -B build-serial
cmake --build build-serial
./build-serial/example_serial_testapp
```

The examples with Fypp macros additionally need the [Fypp
preprocessor](https://github.com/aradi/fypp).

*Note*: Some of the tests fail on purpose to demonstrate how Fortuno reports
failures. In the MPI and coarray examples, this only happens if they are run
with at least three processes or images.

**Serial unit tests**

- [serial](serial): Unit tests in pure Fortran.
- [serial-fpp](serial-fpp): Unit tests utilizing fpp-style macros (which are
  natively understood by basically all Fortran compilers). Allows for
  automatically added file and line information when reporting failure.
- [serial-fypp](serial-fypp): Unit tests utilizing Fypp macros (helpful if your
  project uses the Fypp-preprocessor). Allows for automatic test registration as
  well as for automatic file and line information when reporting failure.

**MPI-parallel unit tests**

- [mpi](mpi): Unit tests in pure Fortran.
- [mpi-fpp](mpi-fpp): Unit tests utilizing fpp-style macros (which are natively
  understood by basically all Fortran compilers). Allows for automatically added
  file and line information when reporting failure.
- [mpi-fypp](mpi-fypp): Unit tests utilizing Fypp macros (helpful if your
  project uses the Fypp-preprocessor). Allows for automatic test registration as
  well as for automatic file and line information when reporting failure.

**Coarray-parallel unit tests**

- [coarray](coarray): Unit tests in pure Fortran.
- [coarray-fpp](coarray-fpp): Unit tests utilizing fpp-style macros (which are
  natively understood by basically all Fortran compilers). Allows for
  automatically added file and line information when reporting failure.
- [coarray-fypp](coarray-fypp): Unit tests utilizing Fypp macros (helpful if
  your project uses the Fypp-preprocessor). Allows for automatic test
  registration as well as for automatic file and line information when reporting
  failure.
