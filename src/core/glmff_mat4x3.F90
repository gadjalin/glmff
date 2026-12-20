module glmff_mat4x3
    use, intrinsic :: iso_fortran_env, only: real32, real64
    use glmff_vec3, only: vec3, dvec3

#include "glmff_macros.h"

    implicit none
    private

    ! --------------
    ! --- Data types
    ! --------------

    public :: mat4x3
    type :: mat4x3
        real(kind=real32), dimension(3,4) :: data = reshape( &
            [1.0, 0.0, 0.0, &
             0.0, 1.0, 0.0, &
             0.0, 0.0, 1.0, &
             0.0, 0.0, 0.0], [3,4])
    end type mat4x3

    public :: dmat4x3
    type :: dmat4x3
        real(kind=real64), dimension(3,4) :: data = reshape( &
            [1.0d0, 0.0d0, 0.0d0, &
             0.0d0, 1.0d0, 0.0d0, &
             0.0d0, 0.0d0, 1.0d0, &
             0.0d0, 0.0d0, 0.0d0], [3,4])
    end type dmat4x3

#define MATRIX_TYPE_NCOL 4
#define MATRIX_TYPE_NROW 3
#include "detail/mat_type_impl.inc"

    contains

#define GLMFF_IMPLEMENTATION
#include "detail/mat_type_impl.inc"

end module glmff_mat4x3
