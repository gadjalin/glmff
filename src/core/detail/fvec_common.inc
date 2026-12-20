#ifndef GLMFF_IMPLEMENTATION
    interface floor
        module procedure CAT(floor_,VECTOR_TYPE_FULL)
    end interface floor
    interface ceil
        module procedure CAT(ceil_,VECTOR_TYPE_FULL)
    end interface ceil
    interface fract
        module procedure CAT(fract_,VECTOR_TYPE_FULL)
    end interface fract
    interface trunc
        module procedure CAT(trunc_,VECTOR_TYPE_FULL)
    end interface trunc
    interface round
        module procedure CAT(round_,VECTOR_TYPE_FULL)
    end interface round
    interface roundEven
        module procedure CAT(roundEven_,VECTOR_TYPE_FULL)
    end interface roundEven
    interface mix
        module procedure CAT(mix_,VECTOR_TYPE_FULL)
        module procedure CAT3(mix_,VECTOR_TYPE_FULL,_scalar)
    end interface mix
    interface step
        module procedure CAT(step_,VECTOR_TYPE_FULL)
        module procedure CAT3(step_,VECTOR_TYPE_FULL,_scalar)
    end interface step
    interface smoothstep
        module procedure CAT(smoothstep_,VECTOR_TYPE_FULL)
        module procedure CAT3(smoothstep_,VECTOR_TYPE_FULL,_scalar)
    end interface smoothstep
    interface fma
        module procedure CAT(fma_,VECTOR_TYPE_FULL)
    end interface fma
    interface isnan
        module procedure CAT(isnan_,VECTOR_TYPE_FULL)
    end interface isnan
    interface isinf
        module procedure CAT(isinf_,VECTOR_TYPE_FULL)
    end interface isinf
#else

elemental function CAT(floor_,VECTOR_TYPE_FULL)(x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    SCALAR_TYPE_FULL, parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    SCALAR_TYPE_FULL, dimension(VECTOR_TYPE_SIZE) :: t

    t = aint(x%data)
    res%data = merge(t - one, t, x%data < t)
end function

elemental function CAT(ceil_,VECTOR_TYPE_FULL)(x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    SCALAR_TYPE_FULL, parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    SCALAR_TYPE_FULL, dimension(VECTOR_TYPE_SIZE) :: t

    t = aint(x%data)
    res%data = merge(t + one, t, x%data > t)
end function

elemental function CAT(fract_,VECTOR_TYPE_FULL)(x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    SCALAR_TYPE_FULL, parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    SCALAR_TYPE_FULL, dimension(VECTOR_TYPE_SIZE) :: t

    t = aint(x%data)
    res%data = x%data - merge(t - one, t, x%data < t)
end function

elemental function CAT(trunc_,VECTOR_TYPE_FULL)(x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    res%data = aint(x%data)
end function

elemental function CAT(round_,VECTOR_TYPE_FULL)(x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    res%data = anint(x%data)
end function

elemental function CAT(roundEven_,VECTOR_TYPE_FULL)(x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    SCALAR_TYPE_FULL, parameter :: half = CAT(0.5_,SCALAR_TYPE_KIND)
    SCALAR_TYPE_FULL, parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    res%data = merge(two * anint(x%data * half), anint(x%data), abs(x%data - aint(x%data)) == half)
end function

elemental function CAT(mix_,VECTOR_TYPE_FULL)(x, y, a) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x, y, a
    type(VECTOR_TYPE_FULL) :: res

    SCALAR_TYPE_FULL, parameter :: one = CAT(1_,SCALAR_TYPE_KIND)

    res%data = x%data*(one - a%data) + y%data*a%data
end function

elemental function CAT3(mix_,VECTOR_TYPE_FULL,_scalar)(x, y, a) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x, y
    SCALAR_TYPE_FULL, intent(in) :: a
    type(VECTOR_TYPE_FULL) :: res

    SCALAR_TYPE_FULL, parameter :: one = CAT(1_,SCALAR_TYPE_KIND)

    res%data = x%data*(one - a) + y%data*a
end function

elemental function CAT(step_,VECTOR_TYPE_FULL)(edge, x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: edge, x
    type(VECTOR_TYPE_FULL) :: res

    SCALAR_TYPE_FULL, parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    SCALAR_TYPE_FULL, parameter :: one = CAT(1_,SCALAR_TYPE_KIND)

    res%data = merge(zero, one, x%data < edge%data)
end function

elemental function CAT3(step_,VECTOR_TYPE_FULL,_scalar)(edge, x) result(res)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: edge
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    SCALAR_TYPE_FULL, parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    SCALAR_TYPE_FULL, parameter :: one = CAT(1_,SCALAR_TYPE_KIND)

    res%data = merge(zero, one, x%data < edge)
end function

elemental function CAT(smoothstep_,VECTOR_TYPE_FULL)(edge0, edge1, x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: edge0, edge1, x
    type(VECTOR_TYPE_FULL) :: res

    SCALAR_TYPE_FULL, parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    SCALAR_TYPE_FULL, parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    SCALAR_TYPE_FULL, parameter :: two = CAT(2_,SCALAR_TYPE_KIND)
    SCALAR_TYPE_FULL, parameter :: three = CAT(3_,SCALAR_TYPE_KIND)
    SCALAR_TYPE_FULL, dimension(VECTOR_TYPE_SIZE) :: t

    t = (x%data - edge0%data) / (edge1%data - edge0%data)
    t = min(max(t, zero), one)
    res%data = t*t*(three - two*t)
end function

elemental function CAT3(smoothstep_,VECTOR_TYPE_FULL,_scalar)(edge0, edge1, x) result(res)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: edge0, edge1
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    SCALAR_TYPE_FULL, parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    SCALAR_TYPE_FULL, parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    SCALAR_TYPE_FULL, parameter :: two = CAT(2_,SCALAR_TYPE_KIND)
    SCALAR_TYPE_FULL, parameter :: three = CAT(3_,SCALAR_TYPE_KIND)
    SCALAR_TYPE_FULL, dimension(VECTOR_TYPE_SIZE) :: t

    t = (x%data - edge0) / (edge1 - edge0)
    t = min(max(t, zero), one)
    res%data = t*t*(three - two*t)
end function

elemental function CAT(fma_,VECTOR_TYPE_FULL)(a, b, c) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: a, b, c
    type(VECTOR_TYPE_FULL) :: res

    res%data = a%data * b%data + c%data
end function

elemental function CAT(isnan_,VECTOR_TYPE_FULL)(x) result(res)
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan

    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(CAT(bvec,VECTOR_TYPE_SIZE)) :: res

    res%data = ieee_is_nan(x%data)
end function

elemental function CAT(isinf_,VECTOR_TYPE_FULL)(x) result(res)
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_is_nan

    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(CAT(bvec,VECTOR_TYPE_SIZE)) :: res

    res%data = .not. ieee_is_finite(x%data) .and. .not. ieee_is_nan(x%data)
end function

#endif
