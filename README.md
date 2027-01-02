<!--
This file is part of Fortuno
SPDX-FileCopyrightText: The Fortuno authors
SPDX-License-Identifier: BSD-2-Clause-Patent
-->

# Fortuno – flextensible unit testing framework for Fortran

**Fortuno** (Fortran Unit Testing Objects) is a flexible & extensible,
object-oriented unit testing framework designed for the Fortran programming
language. It emphasizes ease of use by minimizing boiler plate code when writing
tests while prioratizing modularity and extensibility. Fortuno provides the
essential building blocks to help developers create customized unit testing
solutions.

Fortuno provides:

- serial unit testing,

- parallel unit testing for MPI- and coarray-parallel projects,

- simple unit tests,

- fixtured tests,

- parametrized tests,

- automatic test registration (in combination with the
  [Fypp-preprocessor](https://github.com/aradi/fypp)), and
  
- integration with the [fpm](https://fpm.fortran-lang.org/),
  [CMake](https://cmake.org/) and [Meson](https://mesonbuild.com/) build
  systems.

**Documentation** can be found on the [Fortuno documentation
site](https://fortuno.readthedocs.io). Additionally, you may want to explore the
examples provided in the [example](example/) folder.


## Obtaining Fortuno

You can obtain Fortuno by installing it as a Conda package, downloading it and
building it during your build process, or manually building and installing it
from source.


### Install Fortuno as a Conda package

The easiest way to obtain Fortuno is by installing a precompiled version via the
Conda package management framework from the
[conda-forge](https://conda-forge.org/) channel. Ensure you are using either a
Conda client with this channel as default (e.g.
[miniforge](https://github.com/conda-forge/miniforge)) or manually add the
channel. If you're not familiar with Conda, consult the
[miniforge](https://github.com/conda-forge/miniforge) project for setup
instructions.

After switching to the desired Conda environment, run:

```sh
conda install 'fortuno=*=nompi_*'
```

to obtain Fortuno with serial interface only. If you wish to use Fortuno for
testing both serial and MPI-parallel routines, run:

```sh
conda install 'fortuno=*=openmpi_*'
```

or:

```sh
conda install 'fortuno=*=mpich_*'
```

depending on the preferred MPI-framework.

*Note:* The coarray interface is not available through Conda yet. To use the
coarray interface, build Fortuno during your build process or manually, as
described below.


### Building Fortuno as part of your build process

If your project is built with Fpm, CMake or Meson, you can seamlessly download
and build Fortuno as part of your project's build process. The setup steps
differ depending on the build system you are using:

- **Fpm** (version 0.13 or newer): Add Fortuno as a development dependency in
  your `fpm.toml` file:

  - **Serial interface**:

    ```toml
    [dev-dependencies]
    fortuno = { git = "https://github.com/fortuno-repos/fortuno.git" }
    ```

  - **MPI interface**: Request the `mpi` feature and declare the MPI metapackage
    of fpm as dependency:

    ```toml
    [dependencies]
    mpi = "*"

    [dev-dependencies]
    fortuno = { git = "https://github.com/fortuno-repos/fortuno.git", features = ["mpi"] }

    # Required by the MPI metapackage
    [fortran]
    implicit-typing = true
    implicit-external = true
    ```

  - **Coarray interface**: Request the `coarray` feature:

    ```toml
    [dev-dependencies]
    fortuno = { git = "https://github.com/fortuno-repos/fortuno.git", features = ["coarray"] }
    ```

    Fpm ignores the compiler and linker flags of dependencies, so your project
    must set the coarray flags (see the table in the CMake section below). Pass
    them on the command line, e.g.

    ```sh
    fpm test --flag "-coarray" --link-flag "-coarray"
    ```

    or add them to the build profiles in your `fpm.toml` file:

    ```toml
    [features]
    coarray.ifx.flags = "-coarray"
    coarray.ifx.link-time-flags = "-coarray"

    [profiles]
    debug = ["debug", "coarray"]
    release = ["release", "coarray"]
    ```

    In the latter case, always select a profile (e.g. `fpm test --profile
    debug`), as the flags are not used otherwise.

  The `mpi` and the `coarray` features can not be combined. If fpm reports that
  it is *unable to find source for module dependency* `fortuno_mpi` or
  `fortuno_coarray`, the corresponding feature has not been requested.

  *Note*: The repositories `fortuno-fpm-serial`, `fortuno-fpm-mpi` and
  `fortuno-fpm-coarray`, which had to be used in fpm projects previously, are
  deprecated.

- **CMake** (version 3.25 or newer): Add the relevant snippet to your
  `CMakeLists.txt` file:

  - **Serial interface**:

    ```cmake
    include(FetchContent)
    FetchContent_Declare(
      Fortuno
      GIT_REPOSITORY "https://github.com/fortuno-repos/fortuno"
      GIT_TAG "main"
      FIND_PACKAGE_ARGS COMPONENTS serial
    )
    FetchContent_MakeAvailable(Fortuno)
    ```

  - **MPI interface**:

    ```cmake
    find_package(MPI REQUIRED COMPONENTS Fortran)
    set(FORTUNO_WITH_MPI ON)
    include(FetchContent)
    FetchContent_Declare(
      Fortuno
      GIT_REPOSITORY "https://github.com/fortuno-repos/fortuno"
      GIT_TAG "main"
      FIND_PACKAGE_ARGS COMPONENTS mpi
    )
    FetchContent_MakeAvailable(Fortuno)
    ```

  - **Coarray interface**:

    ```cmake
    set(FORTUNO_WITH_COARRAY ON)
    set(FORTUNO_COARRAY_FLAGS "-coarray")
    include(FetchContent)
    FetchContent_Declare(
      Fortuno
      GIT_REPOSITORY "https://github.com/fortuno-repos/fortuno"
      GIT_TAG "main"
      FIND_PACKAGE_ARGS COMPONENTS coarray
    )
    FetchContent_MakeAvailable(Fortuno)
    ```

    Set `FORTUNO_COARRAY_FLAGS` to the flags your compiler needs to compile and
    link coarray code:

    | Compiler   | Flags                                                                                    |
    |------------|------------------------------------------------------------------------------------------|
    | `ifx`      | `-coarray`                                                                               |
    | `nagfor`   | `-coarray`                                                                               |
    | `gfortran` | `-fcoarray=shared` (if supported by your version) or `-fcoarray=single` (one image only) |

    The flags are automatically applied to all targets linking to Fortuno. Your
    coarray library being tested usually does not link to Fortuno, but must be
    compiled with the same flags:

    ```cmake
    target_compile_options(mylib PRIVATE ${Fortuno_COARRAY_COMPILE_OPTIONS})
    ```

    The coarray and the MPI interfaces can not be enabled in the same build.

  *Note*: If Fortuno is already installed on your system with the requested
  interface, the installed version is used instead of downloading and building
  it during your build process.

- **Meson**: Create a `fortuno.wrap` file in the `subprojects/` directory with
  the following content:

  ```ini
  [wrap-git]
  directory=fortuno
  url=https://github.com/fortuno-repos/fortuno
  revision=main
  ```

  Then register Fortuno as a subproject in `meson.build`:

  - **Serial interface**:

    ```meson
    fortuno_serial_dep = dependency(
      'fortuno_serial',
      fallback: ['fortuno', 'fortuno_serial_dep']
    )
    ```

  - **MPI interface**:

    ```meson
    fortuno_mpi_dep = dependency(
      'fortuno_mpi',
      fallback: ['fortuno', 'fortuno_mpi_dep'],
      default_options: {'with_mpi': true}
    )
    ```

  - **Coarray interface**:

    ```meson
    fortuno_coarray_dep = dependency(
      'fortuno_coarray',
      fallback: ['fortuno', 'fortuno_coarray_dep'],
      default_options: {
        'with_coarray': true,
        'fflags_coarray': fflags_coarray,
        'ldflags_coarray': ldflags_coarray,
      },
    )
    ```

    Define `fflags_coarray` and `ldflags_coarray` in your project to contain the
    flags needed to compile and link coarray-parallel code.

    *Note*: If Fortuno is already installed on your system, these settings will
    automatically use the installed version instead of downloading and building
    it during your build process.


### Building and installing Fortuno from source

You can also build and install Fortuno from source using a typical CMake
workflow.

- Configure Fortuno:

  ```sh
  FC=gfortran cmake -DCMAKE_INSTALL_PREFIX=${HOME}/opt/fortuno -B build
  ```

  Ensure CMake selects the correct Fortran compiler by explicitly setting the
  `FC` environment variable. You should also customize the installation
  directory by setting `CMAKE_INSTALL_PREFIX`. The build can be customized with
  the options listed below.

- Build the library:

  ```sh
  cmake --build build
  ```

- Optionally, run the tests:

  ```sh
  ctest --test-dir build
  ```

- Install Fortuno:

  ```sh
  cmake --install build
  ```

The following options can be passed to CMake (as `-D<option>=<value>`) in the
configuration step:

| Option                           | Default | Description                                                              |
|----------------------------------|---------|--------------------------------------------------------------------------|
| `FORTUNO_WITH_SERIAL`            | ON      | Build the serial interface                                               |
| `FORTUNO_WITH_MPI`               | OFF     | Build the MPI interface                                                  |
| `FORTUNO_WITH_COARRAY`           | OFF     | Build the coarray interface (can not be combined with the MPI interface) |
| `FORTUNO_COARRAY_FLAGS`          |         | Compiler and linker flags enabling coarrays (see the table above)        |
| `FORTUNO_COARRAY_LINK_LIBRARIES` |         | Additional libraries needed to link coarray programs                     |
| `FORTUNO_BUILD_SHARED_LIBS`      | ON\*    | Build shared instead of static libraries                                 |
| `FORTUNO_BUILD_TESTS`            | ON\*    | Build the tests                                                          |
| `FORTUNO_BUILD_EXAMPLES`         | ON\*    | Build the examples                                                       |
| `FORTUNO_INSTALL`                | ON\*    | Create the installation rules                                            |

(\*) The default is OFF, if Fortuno is built as part of an other project.

If Open MPI refuses to start the tests due to the lack of free processor cores,
configure with `-DMPIEXEC_PREFLAGS=--oversubscribe`.

By default, the coarray tests are started directly, and the number of images is
passed in the environment variables used by gfortran, ifx and nagfor. The
following options adapt this to other setups:

- `FORTUNO_TEST_COARRAY_NIMAGES`: Number of images (default: 4, at least 3).
  Some tests always use fewer images.

- `FORTUNO_TEST_COARRAY_LAUNCHER`: Launcher for coarray programs, if they can
  not be started directly. The number of images is appended to it, e.g.
  `-DFORTUNO_TEST_COARRAY_LAUNCHER="cafrun;-n"`.

- `FORTUNO_TEST_COARRAY_ENV_VARS`: Names of the environment variables specifying
  the number of images. Set it, if your compiler uses a different one, e.g.
  `-DFORTUNO_TEST_COARRAY_ENV_VARS="MYCOMPILER_NUM_IMAGES"`.

These options only affect Fortuno's own tests. See [Running the
tests](#running-the-tests) for setting the number of images in your project.


#### Using the installed library

To integrate the manually installed Fortuno library into your project, follow
these instructions based on your build system:

- **CMake**: Request the interface you need as component (`serial`, `mpi` or
  `coarray`) in your `CMakeLists.txt` file:

  ```cmake
  find_package(Fortuno REQUIRED COMPONENTS serial)
  ```

  The snippets outlined earlier use the installed library as well. Ensure the
  `CMAKE_PREFIX_PATH` environment variable includes Fortuno's installation
  location:

  ```sh
  export CMAKE_PREFIX_PATH="${HOME}/opt/fortuno:${CMAKE_PREFIX_PATH}"
  ```

- **Meson**: Follow the Meson instructions from the previous section. Set the
  `PKG_CONFIG_PATH` environment variable to include Fortuno’s installation
  location:

  ```sh
  export PKG_CONFIG_PATH="${HOME}/opt/fortuno/lib/pkgconfig:${PKG_CONFIG_PATH}"
  ```

  (Depending on your Linux distribution, you might need to use `lib64` instead
  of `lib`.)

- **Other build systems (e.g., Make)**: Follow your usual workflow. Add the
  directory containing the installed `.mod` files to the compiler's search path
  using the appropriate compiler flag:

  ```text
  -I${HOME}/opt/fortuno/lib/modules
  ```

  Link the appropriate interface-specific library and the general library with
  the appropriate compiler/linker flags:

  ```text
  -L${HOME}/opt/fortuno/lib -lfortuno_serial -lfortuno
  ```

  (You may need to use `lib64` instead of `lib` depending on your system's
  configuration.)


## Quickstart

The easiest way to start a new project utilizing the Fortuno unit testing
framework is by using the
[Cookiecutter-Fortran-project](https://github.com/fortuno-repos/cookiecutter-fortran-project)
template. This tool creates a minimal project ready for building, testing, and
installation, with options to select your preferred build system (CMake, Fpm, or
Meson), parallelization method (serial, MPI-parallel, or coarray-parallel), and
Fortuno integration.

To add Fortuno unit tests to an existing project, follow the instructions below.
The examples assume your library includes a module called `mylib` with a
`factorial()` function for calculating the factorial of integers. Adjust the
names to match your actual library and function names.


### Writing unit tests

Writing unit tests in Fortuno is straightforward. For basic cases, tests are
written as simple subroutines without arguments. Minimal additional code is
required to register the tests and provide a command-line test driver.

For example, the following minimal working example tests a `factorial()`
function in a hypothetical library `mylib`:

```fortran
! file: testapp.f90

!> Module containing the tests
module testapp_tests
  use mylib, only : factorial
  use fortuno_serial, only : is_equal, test => serial_case_item, check => serial_check, test_list
  implicit none

contains

  !> Returns the tests in this module
  function tests()
    type(test_list) :: tests

    tests = test_list([&
        test("factorial_0", test_factorial_0),&
        test("factorial_1", test_factorial_1)&
    ])

  end function tests

  ! Test: 0! = 1
  subroutine test_factorial_0()
    call check(factorial(0) == 1)
  end subroutine test_factorial_0

  ! Test: 1! = 1
  ! This routine uses is_equal() for comparison in order to obtain detailed
  ! information in case of a failure.
  subroutine test_factorial_1()
    call check(is_equal(factorial(1), 1))
  end subroutine test_factorial_1

end module testapp_tests


!> Test app driving Fortuno unit tests.
program testapp
  use fortuno_serial, only : execute_serial_cmd_app
  use testapp_tests, only : tests
  implicit none

  ! Register tests by providing name and subroutine to run for each test.
  ! Note: this routine does not return but stops the program with the right exit code.
  call execute_serial_cmd_app(tests())

end program testapp
```


### Bulding the test-driver app

To run your unit tests, you'll first need to build the test driver app using
your chosen build system:

- **Fpm**: If the `testapp.f90` source file is stored in the `test/` folder, fpm
  will automatically compile it and link it with the Fortuno library when you
  build your project. Simply run:

  ```sh
  fpm build
  ```

- **CMake**: In your `CMakeLists.txt` file, declare an executable `testapp`
  using `testapp.f90` as the source file and add `Fortuno::fortuno_serial` as a
  dependency. Be sure to also link your library (e.g. `mylib`). Additionally,
  register the executable as a test, so that it can be executed with `ctest`:

  ```cmake
  add_executable(testapp testapp.f90)
  target_link_libraries(testapp PRIVATE mylib Fortuno::fortuno_serial)
  add_test(NAME factorial COMMAND testapp)
  ```

  *Note*: If you are using the MPI or coarray interface, replace
  `Fortuno::fortuno_serial` with `Fortuno::fortuno_mpi` or
  `Fortuno::fortuno_coarray`, respectively.

  Ensure that you call `enable_testing()` in your main `CMakeLists.txt` file
  before defining the rules for `testapp` so that `ctest` can be used for
  testing.

  Afterward, configure and build your project as usual:

  ```sh
  cmake -B _build
  cmake --build _build
  ```

- **Meson**: In the `meson.build` file, declare an executable `testapp` using
  `testapp.f90` as the source and `fortuno_serial_dep` as a dependency. Also,
  include your library (e.g., `mylib_dep`) as a dependency:

  ```meson
  testapp_exe = executable(
    'testapp',
    sources: ['testapp.f90'],
    dependencies: [mylib_dep, fortuno_serial_dep],
  )
  test('factorial', testapp_exe)
  ```

  *Note*: If you're using the MPI or coarray interface, replace
  `fortuno_serial_dep` with `fortuno_mpi_dep` or `fortuno_coarray_dep`,
  respectively.

  Build your project as usual:

  ```sh
  meson setup _build
  ninja -C _build
  ```


### Running the tests

Once your test driver app is built, you can run the unit tests using the testing
features of your build system:

- **Fpm**:

  ```sh
  fpm test
  ```

- **CMake**:

  ```sh
  ctest --verbose --test-dir _build
  ```

- **Meson**:

  ```sh
  meson test -v -C _build
  ```

Coarray tests started without a launcher use the default number of images of your
compiler, unless you set the appropriate environment variable:

| Compiler                        | Environment variable     |
|---------------------------------|--------------------------|
| `ifx`                           | `FOR_COARRAY_NUM_IMAGES` |
| `nagfor`                        | `NAGFORTRAN_NUM_IMAGES`  |
| `gfortran` (`-fcoarray=shared`) | `GFORTRAN_NUM_IMAGES`    |

You can export it in your shell or, when using CMake, set it for the given test:

```cmake
set_tests_properties(factorial PROPERTIES ENVIRONMENT "GFORTRAN_NUM_IMAGES=4")
```

The test results are conveyed through the exit code of the test app: zero
indicates success, while a non-zero value signals a failure. Additionally,
Fortuno logs detailed information to the console during the test run:

```text
=== Fortuno - flextensible unit testing framework for Fortran ===

# Executing test items
..

# Test runs
Total:      2
Succeeded:  2  (100.0%)

=== Succeeded ===
```


### Further information

For more detailed explanations, additional features, and various use cases,
refer to the [Fortuno documentation](https://fortuno.readthedocs.io) and explore
the examples in the [example](example/) folder.


## Compiler compatibility

To provide a simple interface with maximum flexibility and extensibility,
Fortuno leverages modern Fortran constructs extensively. Therefore, building
Fortuno requires a compiler that supports Fortran 2018. Below is a table of
compilers that have been successfully tested for building Fortuno. We recommend
using these or newer versions.

| Compiler             | Status                               |
|----------------------|--------------------------------------|
| Intel 2024.{0,1,2}   | OK (serial, mpi, coarray)            |
| NAG 7.2 (build 7202) | OK (serial, mpi, coarray)            |
| GNU 13.2, 14.1       | OK (serial, mpi), untested (coarray) |
| Flang 20.1.0         | OK (serial), untested (mpi, coarray) |

If you know of other compilers that can successfully build Fortuno, please
consider opening a pull request to update this table.


## License

Fortuno is licensed under the [BSD-2-Clause Plus Patent License](LICENSE.txt).
This [OSI-approved](https://opensource.org/licenses/BSDplusPatent) license
combines the 2-clause BSD license with an explicit patent grant from
contributors. The SPDX license identifier for this project is
[BSD-2-Clause-Patent](https://spdx.org/licenses/BSD-2-Clause-Patent.html).
The copyright holders are the Fortuno authors (see [AUTHORS](AUTHORS)).

The examples in [example/](example) are licensed under the [BSD Zero Clause
License](LICENSES/0BSD.txt) (SPDX identifier `0BSD`), so that they can be freely
copied into your own projects without attribution. The texts of all licenses
used can be found in the [LICENSES/](LICENSES) directory.
