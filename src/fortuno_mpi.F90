! This file is part of Fortuno
! SPDX-FileCopyrightText: The Fortuno authors
! SPDX-License-Identifier: BSD-2-Clause-Patent

! Compiled only if the MPI interface is requested (fpm compiles all source files)
#ifdef FORTUNO_WITH_MPI

!> Interface module for the Fortuno testing framework with the MPI interface.
module fortuno_mpi
  use fortuno
  use fortuno_mpi_mpibasetypes, only : mpi_case_base, mpi_suite_base
  use fortuno_mpi_mpicmdapp, only : execute_mpi_cmd_app, init_mpi_cmd_app, mpi_cmd_app,&
      & run_mpi_cmd_app
  use fortuno_mpi_mpicontext, only : mpi_context
  use fortuno_mpi_mpiglobalctx, only : global_comm, global_comm_id, mpi_check, mpi_check_failed,&
      & mpi_failed, mpi_scope_pointers, mpi_skip, mpi_skipped, num_ranks, this_rank
  use fortuno_mpi_mpicase, only : mpi_case, mpi_case_item
  use fortuno_mpi_mpisuite, only : mpi_suite, mpi_suite_item
  implicit none

end module fortuno_mpi

#endif
