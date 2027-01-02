<!--
This file is part of Fortuno
SPDX-FileCopyrightText: The Fortuno authors
SPDX-License-Identifier: BSD-2-Clause-Patent
-->

# Fortuno – flextensible unit testing framework for Fortran

> [!WARNING]
> **This repository is deprecated.** It will not receive any updates in the near
> future any more. Please use the [Fortuno
> repository](https://github.com/fortuno-repos/fortuno) directly in your fpm
> project, as described below.

**Fortuno** (Fortran Unit Testing Objects) is a flexible & extensible,
object-oriented unit testing framework designed for the Fortran programming
language.

This repository was automatically deployed from the Fortuno repository for
projects built with the [Fortran package manager
(fpm)](https://fpm.fortran-lang.org/). It is not needed any more, as fpm
projects can use the Fortuno repository directly. Please direct any pull
requests, issues, or other contributions to the [Fortuno
repository](https://github.com/fortuno-repos/fortuno).


## Switching to the Fortuno repository

Make sure to use fpm 0.13 or newer and replace the Fortuno dependency in the
`fpm.toml` file of your project. Your source files do not have to be changed.

- **Serial interface** (instead of `fortuno-fpm-serial`):

  ```toml
  [dev-dependencies]
  fortuno = { git = "https://github.com/fortuno-repos/fortuno.git" }
  ```

- **MPI interface** (instead of `fortuno-fpm-mpi`):

  ```toml
  [dev-dependencies]
  fortuno = { git = "https://github.com/fortuno-repos/fortuno.git", features = ["mpi"] }
  ```

- **Coarray interface** (instead of `fortuno-fpm-coarray`):

  ```toml
  [dev-dependencies]
  fortuno = { git = "https://github.com/fortuno-repos/fortuno.git", features = ["coarray"] }
  ```

All other settings of your project (e.g. the MPI metapackage dependency or the
coarray compiler and linker flags) remain unchanged. See the [Fortuno
repository](https://github.com/fortuno-repos/fortuno) for more information.


## License

Fortuno is licensed under the [BSD-2-Clause Plus Patent License](LICENSE.txt).
This [OSI-approved](https://opensource.org/licenses/BSDplusPatent) license
combines the 2-clause BSD license with an explicit patent grant from
contributors. The SPDX license identifier for this project is
[BSD-2-Clause-Patent](https://spdx.org/licenses/BSD-2-Clause-Patent.html).
The copyright holders are the Fortuno authors (see [AUTHORS](AUTHORS)).
