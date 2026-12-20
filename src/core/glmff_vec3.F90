module glmff_vec3
    use, intrinsic :: iso_fortran_env, only: int32, real32, real64

#include "glmff_macros.h"

    implicit none
    private

    ! --------------
    ! --- Data types
    ! --------------

    public :: bvec3
    type :: bvec3
        logical, dimension(3) :: data = .false.
    end type bvec3

    public :: ivec3
    type :: ivec3
        integer(kind=int32), dimension(3) :: data = 0
    end type ivec3

    public :: vec3
    type :: vec3
        real(kind=real32), dimension(3) :: data = 0.0
    end type vec3

    public :: dvec3
    type :: dvec3
        real(kind=real64), dimension(3) :: data = 0.0d0
    end type dvec3

#define VECTOR_TYPE_SIZE 3
#include "detail/vec_type_impl.inc"

    contains

#define GLMFF_IMPLEMENTATION
#include "detail/vec_type_impl.inc"

end module glmff_vec3
