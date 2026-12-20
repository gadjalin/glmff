module glmff_scalar
    use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64

#include "glmff_macros.h"

    implicit none
    private

    public :: distance, faceforward, reflect, refract

    ! -------------
    ! --- Utilities
    ! -------------

    public :: fmin, fmax, sign, clamp, fclamp
    public :: repeat, mirrorClamp, mirrorRepeat
    public :: mix, fma, step, smoothstep, fract, roundEven
    public :: floatBitsToInt, intBitsToFloat
    public :: isinf, isnan, frexp, ldexp

    ! ----------------
    ! --- Trigonometry
    ! ----------------

    public :: radians, degrees
    public :: sec, csc, cot, asec, acsc, acot
    public :: sech, csch, coth, asech, acsch, acoth

#include "detail/scalar_impl.inc"

contains

#define GLMFF_IMPLEMENTATION
#include "detail/scalar_impl.inc"

end module glmff_scalar
