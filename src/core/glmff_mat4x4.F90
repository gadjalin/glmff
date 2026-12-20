module glmff_mat4x4
    use, intrinsic :: iso_fortran_env, only: real32, real64
    use glmff_vec4, only: vec4, dvec4

#include "glmff_macros.h"

    implicit none
    private

    ! --------------
    ! --- Data types
    ! --------------

    public :: mat4x4
    type :: mat4x4
        real(kind=real32), dimension(4,4) :: data = reshape( &
            [1.0, 0.0, 0.0, 0.0, &
             0.0, 1.0, 0.0, 0.0, &
             0.0, 0.0, 1.0, 0.0, &
             0.0, 0.0, 0.0, 1.0], [4,4])
    end type mat4x4

    public :: dmat4x4
    type :: dmat4x4
        real(kind=real64), dimension(4,4) :: data = reshape( &
            [1.0d0, 0.0d0, 0.0d0, 0.0d0, &
             0.0d0, 1.0d0, 0.0d0, 0.0d0, &
             0.0d0, 0.0d0, 1.0d0, 0.0d0, &
             0.0d0, 0.0d0, 0.0d0, 1.0d0], [4,4])
    end type dmat4x4

#define MATRIX_TYPE_NCOL 4
#define MATRIX_TYPE_NROW 4
#include "detail/mat_type_impl.inc"

    contains

#define GLMFF_IMPLEMENTATION
#include "detail/mat_type_impl.inc"

end module glmff_mat4x4
