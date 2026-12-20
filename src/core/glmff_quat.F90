module glmff_quat
    use, intrinsic :: iso_fortran_env, only: real32, real64
    use glmff_scalar, only: mix
    use glmff_vec, only: vec3, dvec3, bvec4, vec4, dvec4, dot, cross, length
    use glmff_mat, only: mat3x3, mat4x4, dmat3x3, dmat4x4

#include "glmff_macros.h"

    implicit none
    private

    ! --------------
    ! --- Data types
    ! --------------

    public :: quat
    type :: quat
        real(kind=real32) :: w = 1.0
        real(kind=real32), dimension(3) :: v = 0.0
    end type quat

    public :: dquat
    type :: dquat
        real(kind=real64) :: w = 1.0
        real(kind=real64), dimension(3) :: v = 0.0d0
    end type dquat

    ! --------------
    ! --- Conversion
    ! --------------

    public :: to_mat3, to_mat4, to_vec4

    ! -------------
    ! --- Operators
    ! -------------

    public :: operator(+), operator(-), operator(*), operator(/), operator(**)
    public :: operator(==), operator(/=)
    public :: operator(.dot.), dot, operator(.cross.), cross

    ! -------------
    ! --- Utilities
    ! -------------

    public :: rotate, length, normalize, angle, axis, angleAxis
    public :: mix, lerp, slerp, conjugate, inverse
    public :: exp, log, sqrt
    public :: isnan, isinf, equal, notEqual

#include "detail/quat_type_impl.inc"
#include "detail/quat_impl.inc"

    contains

#define GLMFF_IMPLEMENTATION
#include "detail/quat_type_impl.inc"
#include "detail/quat_impl.inc"

end module glmff_quat
