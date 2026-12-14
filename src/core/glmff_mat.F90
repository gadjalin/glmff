module glmff_mat
    use, intrinsic :: iso_fortran_env, only: real32, real64

    use glmff_mat2x2, only: mat2x2, dmat2x2, mat2 => mat2x2, dmat2 => dmat2x2
    use glmff_mat2x3, only: mat2x3, dmat2x3
    use glmff_mat2x4, only: mat2x4, dmat2x4
    use glmff_mat3x2, only: mat3x2, dmat3x2
    use glmff_mat3x3, only: mat3x3, dmat3x3, mat3 => mat3x3, dmat3 => dmat3x3
    use glmff_mat3x4, only: mat3x4, dmat3x4
    use glmff_mat4x2, only: mat4x2, dmat4x2
    use glmff_mat4x3, only: mat4x3, dmat4x3
    use glmff_mat4x4, only: mat4x4, dmat4x4, mat4 => mat4x4, dmat4 => dmat4x4

    use glmff_vec, only: vec2, dvec2, vec3, dvec3, vec4, dvec4, normalize, cross, dot, &
        operator(-), operator(*)

#include "glmff_macros.h"

    implicit none
    private

    public :: mat2x2, dmat2x2, mat2, dmat2
    public :: mat2x3, dmat2x3
    public :: mat2x4, dmat2x4
    public :: mat3x2, dmat3x2
    public :: mat3x3, dmat3x3, mat3, dmat3
    public :: mat3x4, dmat3x4
    public :: mat4x2, dmat4x2
    public :: mat4x3, dmat4x3
    public :: mat4x4, dmat4x4, mat4, dmat4

    ! --------------
    ! --- Conversion
    ! --------------

    public :: to_mat2, to_mat2x3, to_mat2x4, to_mat3x2, to_mat3, to_mat3x4, to_mat4x2
    public :: to_mat4x3, to_mat4

    ! -------------
    ! --- Operators
    ! -------------

    public :: operator(+), operator(-), operator(*), operator(/), operator(==)
    public :: operator(/=)

    ! -------------
    ! --- Functions
    ! -------------

    public :: abs, mix, matrixCompMult, outerProduct, transpose, determinant, inverse

    ! -------------------
    ! --- Transformations
    ! -------------------

    public :: translate, rotate, scale, shear

    ! --------------
    ! --- Clip space
    ! --------------

    public :: ortho, orthoZO, orthoNO, orthoLH, orthoRH, orthoLH_ZO, orthoLH_NO
    public :: orthoRH_ZO, orthoRH_NO, frustum, frustumZO, frustumNO, frustumLH
    public :: frustumRH, frustumLH_ZO, frustumLH_NO, frustumRH_ZO, frustumRH_NO
    public :: perspective, perspectiveZO, perspectiveNO, perspectiveLH, perspectiveRH
    public :: perspectiveLH_ZO, perspectiveLH_NO, perspectiveRH_ZO, perspectiveRH_NO
    public :: infinitePerspective, infinitePerspectiveLH, infinitePerspectiveRH
    public :: infinitePerspectiveLH_ZO, infinitePerspectiveLH_NO
    public :: infinitePerspectiveRH_ZO, infinitePerspectiveRH_NO
    public :: tweakedInfinitePerspective

    ! --------------
    ! --- Projection
    ! --------------

    public :: projectNO, projectZO, project, unprojectNO, unprojectZO, unproject
    public :: pickMatrix, lookAtRH, lookAtLH, lookAt



#undef MATRIX_TYPE_NCOL
#undef MATRIX_TYPE_NROW
#define MATRIX_TYPE_NCOL 2
#define MATRIX_TYPE_NROW 2
#include "detail/mat_impl.inc"

#undef MATRIX_TYPE_NCOL
#undef MATRIX_TYPE_NROW
#define MATRIX_TYPE_NCOL 2
#define MATRIX_TYPE_NROW 3
#include "detail/mat_impl.inc"

#undef MATRIX_TYPE_NCOL
#undef MATRIX_TYPE_NROW
#define MATRIX_TYPE_NCOL 2
#define MATRIX_TYPE_NROW 4
#include "detail/mat_impl.inc"

#undef MATRIX_TYPE_NCOL
#undef MATRIX_TYPE_NROW
#define MATRIX_TYPE_NCOL 3
#define MATRIX_TYPE_NROW 2
#include "detail/mat_impl.inc"

#undef MATRIX_TYPE_NCOL
#undef MATRIX_TYPE_NROW
#define MATRIX_TYPE_NCOL 3
#define MATRIX_TYPE_NROW 3
#include "detail/mat_impl.inc"

#undef MATRIX_TYPE_NCOL
#undef MATRIX_TYPE_NROW
#define MATRIX_TYPE_NCOL 3
#define MATRIX_TYPE_NROW 4
#include "detail/mat_impl.inc"

#undef MATRIX_TYPE_NCOL
#undef MATRIX_TYPE_NROW
#define MATRIX_TYPE_NCOL 4
#define MATRIX_TYPE_NROW 2
#include "detail/mat_impl.inc"

#undef MATRIX_TYPE_NCOL
#undef MATRIX_TYPE_NROW
#define MATRIX_TYPE_NCOL 4
#define MATRIX_TYPE_NROW 3
#include "detail/mat_impl.inc"

#undef MATRIX_TYPE_NCOL
#undef MATRIX_TYPE_NROW
#define MATRIX_TYPE_NCOL 4
#define MATRIX_TYPE_NROW 4
#include "detail/mat_impl.inc"

#undef VECTOR_TYPE_NAME
#undef MATRIX_TYPE_NAME
#undef SCALAR_TYPE_KIND
#define VECTOR_TYPE_NAME vec
#define MATRIX_TYPE_NAME mat
#define SCALAR_TYPE_KIND real32
#include "detail/mat_square.inc"
#include "detail/mat_clip_space.inc"
#include "detail/mat_projection.inc"
#include "detail/mat_transform.inc"

#undef VECTOR_TYPE_NAME
#undef MATRIX_TYPE_NAME
#undef SCALAR_TYPE_KIND
#define VECTOR_TYPE_NAME dvec
#define MATRIX_TYPE_NAME dmat
#define SCALAR_TYPE_KIND real64
#include "detail/mat_square.inc"
#include "detail/mat_clip_space.inc"
#include "detail/mat_projection.inc"
#include "detail/mat_transform.inc"

    contains

#define GLMFF_IMPLEMENTATION


#undef MATRIX_TYPE_NCOL
#undef MATRIX_TYPE_NROW
#define MATRIX_TYPE_NCOL 2
#define MATRIX_TYPE_NROW 2
#include "detail/mat_impl.inc"

#undef MATRIX_TYPE_NCOL
#undef MATRIX_TYPE_NROW
#define MATRIX_TYPE_NCOL 2
#define MATRIX_TYPE_NROW 3
#include "detail/mat_impl.inc"

#undef MATRIX_TYPE_NCOL
#undef MATRIX_TYPE_NROW
#define MATRIX_TYPE_NCOL 2
#define MATRIX_TYPE_NROW 4
#include "detail/mat_impl.inc"

#undef MATRIX_TYPE_NCOL
#undef MATRIX_TYPE_NROW
#define MATRIX_TYPE_NCOL 3
#define MATRIX_TYPE_NROW 2
#include "detail/mat_impl.inc"

#undef MATRIX_TYPE_NCOL
#undef MATRIX_TYPE_NROW
#define MATRIX_TYPE_NCOL 3
#define MATRIX_TYPE_NROW 3
#include "detail/mat_impl.inc"

#undef MATRIX_TYPE_NCOL
#undef MATRIX_TYPE_NROW
#define MATRIX_TYPE_NCOL 3
#define MATRIX_TYPE_NROW 4
#include "detail/mat_impl.inc"

#undef MATRIX_TYPE_NCOL
#undef MATRIX_TYPE_NROW
#define MATRIX_TYPE_NCOL 4
#define MATRIX_TYPE_NROW 2
#include "detail/mat_impl.inc"

#undef MATRIX_TYPE_NCOL
#undef MATRIX_TYPE_NROW
#define MATRIX_TYPE_NCOL 4
#define MATRIX_TYPE_NROW 3
#include "detail/mat_impl.inc"

#undef MATRIX_TYPE_NCOL
#undef MATRIX_TYPE_NROW
#define MATRIX_TYPE_NCOL 4
#define MATRIX_TYPE_NROW 4
#include "detail/mat_impl.inc"

#undef VECTOR_TYPE_NAME
#undef MATRIX_TYPE_NAME
#undef SCALAR_TYPE_KIND
#define VECTOR_TYPE_NAME vec
#define MATRIX_TYPE_NAME mat
#define SCALAR_TYPE_KIND real32
#include "detail/mat_square.inc"
#include "detail/mat_clip_space.inc"
#include "detail/mat_projection.inc"
#include "detail/mat_transform.inc"

#undef VECTOR_TYPE_NAME
#undef MATRIX_TYPE_NAME
#undef SCALAR_TYPE_KIND
#define VECTOR_TYPE_NAME dvec
#define MATRIX_TYPE_NAME dmat
#define SCALAR_TYPE_KIND real64
#include "detail/mat_square.inc"
#include "detail/mat_clip_space.inc"
#include "detail/mat_projection.inc"
#include "detail/mat_transform.inc"

end module glmff_mat

