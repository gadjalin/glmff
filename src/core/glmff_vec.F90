module glmff_vec
    use, intrinsic :: iso_fortran_env, only: int32, real32, real64

    use glmff_vec2, only: bvec2, ivec2, vec2, dvec2
    use glmff_vec3, only: bvec3, ivec3, vec3, dvec3
    use glmff_vec4, only: bvec4, ivec4, vec4, dvec4

#include "glmff_macros.h"

    implicit none
    private

    public :: bvec2, ivec2, vec2, dvec2
    public :: bvec3, ivec3, vec3, dvec3
    public :: bvec4, ivec4, vec4, dvec4

    ! --------------
    ! --- Conversion
    ! --------------

    public :: to_vec2, to_vec3, to_vec4

    ! -------------
    ! --- Operators
    ! -------------

    public :: operator(+), operator(-), operator(*), operator(/)
    public :: operator(.dot.), dot
    public :: operator(.cross.), cross
    public :: operator(==), operator(/=)

    ! -------------
    ! --- Utilities
    ! -------------

    public :: length, distance, normalize, faceforward, reflect, refract
    public :: abs, sign, mod, floor, ceil, fract, trunc, round, roundEven
    public :: clamp, min, max, mix, step, smoothstep, fma
    public :: isinf, isnan

    ! ----------------
    ! --- Trigonometry
    ! ----------------

    public :: radians, degrees
    public :: sin, cos, tan, asin, acos, atan
    public :: sinh, cosh, tanh, asinh, acosh, atanh
    public :: sec, csc, cot, asec, acsc, acot
    public :: sech, csch, coth, asech, acsch, acoth

#define VECTOR_TYPE_SIZE 2
#include "detail/vec_impl.inc"

#undef VECTOR_TYPE_SIZE
#define VECTOR_TYPE_SIZE 3
#include "detail/vec_impl.inc"

#undef VECTOR_TYPE_SIZE
#define VECTOR_TYPE_SIZE 4
#include "detail/vec_impl.inc"

    contains

#define GLMFF_IMPLEMENTATION

#undef VECTOR_TYPE_SIZE
#define VECTOR_TYPE_SIZE 2
#include "detail/vec_impl.inc"

#undef VECTOR_TYPE_SIZE
#define VECTOR_TYPE_SIZE 3
#include "detail/vec_impl.inc"

#undef VECTOR_TYPE_SIZE
#define VECTOR_TYPE_SIZE 4
#include "detail/vec_impl.inc"

end module glmff_vec
