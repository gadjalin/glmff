module glmff_vec2
    use, intrinsic :: iso_fortran_env, only: int32, real32, real64

#include "glmff_macros.h"

    implicit none
    private

    ! --------------
    ! --- Data types
    ! --------------

    public :: bvec2
    type :: bvec2
        logical, dimension(2) :: data = .false.
    end type bvec2

    public :: ivec2
    type :: ivec2
        integer(kind=int32), dimension(2) :: data = 0
    end type ivec2

    public :: vec2
    type :: vec2
        real(kind=real32), dimension(2) :: data = 0.0
    end type vec2

    public :: dvec2
    type :: dvec2
        real(kind=real64), dimension(2) :: data = 0.0d0
    end type dvec2

#define VECTOR_TYPE_SIZE 2
#include "detail/vec_type_impl.inc"

    contains

#define GLMFF_IMPLEMENTATION
#include "detail/vec_type_impl.inc"

end module glmff_vec2
