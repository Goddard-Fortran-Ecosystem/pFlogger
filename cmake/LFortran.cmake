# Compiler specific flags for LFortran

set(cpp "--cpp")

# --separate-compilation emits object code for modules into .o files instead of
# leaving module .o files empty for whole-program .mod compilation (required for
# static libraries and external procedures calling module procedures).
# --realloc-lhs-arrays enables Fortran 2003 automatic array reallocation on assignment.
# --implicit-interface: MPICH's F90 `use mpi` bindings omit choice-buffer
# routines (e.g. MPI_Win_create, MPI_Alloc_mem, MPI_Get, MPI_Put) when built
# without ignore_tkr, relying on Fortran implicit external interfaces.
set(CMAKE_Fortran_FLAGS_DEBUG "-O0 -g")
set(CMAKE_Fortran_FLAGS_RELEASE "-O3")
set(CMAKE_Fortran_FLAGS "${cpp} --no-style-suggestions --separate-compilation --realloc-lhs-arrays --implicit-interface")
