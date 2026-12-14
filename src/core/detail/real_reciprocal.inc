#ifndef GLMFF_IMPLEMENTATION
    interface sec
        module procedure CAT(sec_,SCALAR_TYPE_KIND)
    end interface sec
    interface csc
        module procedure CAT(csc_,SCALAR_TYPE_KIND)
    end interface csc
    interface cot
        module procedure CAT(cot_,SCALAR_TYPE_KIND)
    end interface cot
    interface asec
        module procedure CAT(asec_,SCALAR_TYPE_KIND)
    end interface asec
    interface acsc
        module procedure CAT(acsc_,SCALAR_TYPE_KIND)
    end interface acsc
    interface acot
        module procedure CAT(acot_,SCALAR_TYPE_KIND)
    end interface acot
    interface sech
        module procedure CAT(sech_,SCALAR_TYPE_KIND)
    end interface sech
    interface csch
        module procedure CAT(csch_,SCALAR_TYPE_KIND)
    end interface csch
    interface coth
        module procedure CAT(coth_,SCALAR_TYPE_KIND)
    end interface coth
    interface asech
        module procedure CAT(asech_,SCALAR_TYPE_KIND)
    end interface asech
    interface acsch
        module procedure CAT(acsch_,SCALAR_TYPE_KIND)
    end interface acsch
    interface acoth
        module procedure CAT(acoth_,SCALAR_TYPE_KIND)
    end interface acoth
#else

elemental function CAT(sec_,SCALAR_TYPE_KIND)(x) result(res)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: x
    SCALAR_TYPE_FULL :: res

    SCALAR_TYPE_FULL, parameter :: one = CAT(1_,SCALAR_TYPE_KIND)

    res = one / cos(x)
end function

elemental function CAT(csc_,SCALAR_TYPE_KIND)(x) result(res)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: x
    SCALAR_TYPE_FULL :: res

    SCALAR_TYPE_FULL, parameter :: one = CAT(1_,SCALAR_TYPE_KIND)

    res = one / sin(x)
end function

elemental function CAT(cot_,SCALAR_TYPE_KIND)(x) result(res)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: x
    SCALAR_TYPE_FULL :: res

    SCALAR_TYPE_FULL, parameter :: half_pi = acos(CAT(-1.0_,SCALAR_TYPE_KIND)) / CAT(2_,SCALAR_TYPE_KIND)

    res = tan(half_pi - x)
end function

elemental function CAT(asec_,SCALAR_TYPE_KIND)(x) result(res)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: x
    SCALAR_TYPE_FULL :: res

    SCALAR_TYPE_FULL, parameter :: one = CAT(1_,SCALAR_TYPE_KIND)

    res = acos(one / x)
end function

elemental function CAT(acsc_,SCALAR_TYPE_KIND)(x) result(res)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: x
    SCALAR_TYPE_FULL :: res

    SCALAR_TYPE_FULL, parameter :: one = CAT(1_,SCALAR_TYPE_KIND)

    res = asin(one / x)
end function

elemental function CAT(acot_,SCALAR_TYPE_KIND)(x) result(res)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: x
    SCALAR_TYPE_FULL :: res

    SCALAR_TYPE_FULL, parameter :: half_pi = acos(CAT(-1.0_,SCALAR_TYPE_KIND)) / CAT(2_,SCALAR_TYPE_KIND)

    res = half_pi - atan(x)
end function

elemental function CAT(sech_,SCALAR_TYPE_KIND)(x) result(res)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: x
    SCALAR_TYPE_FULL :: res

    SCALAR_TYPE_FULL, parameter :: one = CAT(1_,SCALAR_TYPE_KIND)

    res = one / cosh(x)
end function

elemental function CAT(csch_,SCALAR_TYPE_KIND)(x) result(res)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: x
    SCALAR_TYPE_FULL :: res

    SCALAR_TYPE_FULL, parameter :: one = CAT(1_,SCALAR_TYPE_KIND)

    res = one / sinh(x)
end function

elemental function CAT(coth_,SCALAR_TYPE_KIND)(x) result(res)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: x
    SCALAR_TYPE_FULL :: res

    res = cosh(x) / sinh(x)
end function

elemental function CAT(asech_,SCALAR_TYPE_KIND)(x) result(res)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: x
    SCALAR_TYPE_FULL :: res

    SCALAR_TYPE_FULL, parameter :: one = CAT(1_,SCALAR_TYPE_KIND)

    res = acosh(one / x)
end function

elemental function CAT(acsch_,SCALAR_TYPE_KIND)(x) result(res)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: x
    SCALAR_TYPE_FULL :: res

    SCALAR_TYPE_FULL, parameter :: one = CAT(1_,SCALAR_TYPE_KIND)

    res = asinh(one / x)
end function

elemental function CAT(acoth_,SCALAR_TYPE_KIND)(x) result(res)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: x
    SCALAR_TYPE_FULL :: res

    SCALAR_TYPE_FULL, parameter :: one = CAT(1_,SCALAR_TYPE_KIND)

    res = atanh(one / x)
end function

#endif
