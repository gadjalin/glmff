module glmff_mat2x2
    use, intrinsic :: iso_fortran_env, only: real32, real64
    use glmff_vec2, only: vec2, dvec2

#include "glmff_macros.h"

    implicit none
    private

    ! --------------
    ! --- Data types
    ! --------------

    public :: mat2x2
    type :: mat2x2
        real(kind=real32), dimension(2,2) :: data = reshape( &
            [1.0, 0.0, &
             0.0, 1.0], [2,2])
    end type mat2x2

    public :: dmat2x2
    type :: dmat2x2
        real(kind=real64), dimension(2,2) :: data = reshape( &
            [1.0d0, 0.0d0, &
             0.0d0, 1.0d0], [2,2])
    end type dmat2x2

#define MATRIX_TYPE_NCOL 2
#define MATRIX_TYPE_NROW 2
#include "detail/mat_type_impl.inc"

    contains

#define GLMFF_IMPLEMENTATION
#include "detail/mat_type_impl.inc"

end module glmff_mat2x2
