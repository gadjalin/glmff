#ifndef GLMFF_IMPLEMENTATION
    interface radians
        module procedure CAT(radians_,VECTOR_TYPE_FULL)
    end interface radians
    interface degrees
        module procedure CAT(degrees_,VECTOR_TYPE_FULL)
    end interface degrees
    interface sin
        module procedure CAT(sin_,VECTOR_TYPE_FULL)
    end interface sin
    interface cos
        module procedure CAT(cos_,VECTOR_TYPE_FULL)
    end interface cos
    interface tan
        module procedure CAT(tan_,VECTOR_TYPE_FULL)
    end interface tan
    interface asin
        module procedure CAT(asin_,VECTOR_TYPE_FULL)
    end interface asin
    interface acos
        module procedure CAT(acos_,VECTOR_TYPE_FULL)
    end interface acos
    interface sinh
        module procedure CAT(sinh_,VECTOR_TYPE_FULL)
    end interface sinh
    interface cosh
        module procedure CAT(cosh_,VECTOR_TYPE_FULL)
    end interface cosh
    interface tanh
        module procedure CAT(tanh_,VECTOR_TYPE_FULL)
    end interface tanh
    interface asinh
        module procedure CAT(asinh_,VECTOR_TYPE_FULL)
    end interface asinh
    interface acosh
        module procedure CAT(acosh_,VECTOR_TYPE_FULL)
    end interface acosh
    interface atanh
        module procedure CAT(atanh_,VECTOR_TYPE_FULL)
    end interface atanh
    interface atan
        module procedure CAT(atan_,VECTOR_TYPE_FULL)
        module procedure CAT(atan2_,VECTOR_TYPE_FULL)
    end interface atan
#else

elemental function CAT(radians_,VECTOR_TYPE_FULL)(deg) result(rad)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: deg
    type(VECTOR_TYPE_FULL) :: rad
    SCALAR_TYPE_FULL, parameter :: pi = acos(CAT(-1.0_,SCALAR_TYPE_KIND))
    SCALAR_TYPE_FULL, parameter :: pi_over_180 = pi / CAT(180_,SCALAR_TYPE_KIND)

    rad%data = deg%data * pi_over_180
end function

elemental function CAT(degrees_,VECTOR_TYPE_FULL)(rad) result(deg)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: rad
    type(VECTOR_TYPE_FULL) :: deg
    SCALAR_TYPE_FULL, parameter :: pi = acos(CAT(-1.0_,SCALAR_TYPE_KIND))
    SCALAR_TYPE_FULL, parameter :: ipi_over_180 = CAT(180_,SCALAR_TYPE_KIND) / pi

    deg%data = rad%data * ipi_over_180
end function

elemental function CAT(sin_,VECTOR_TYPE_FULL)(x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    res%data = sin(x%data)
end function

elemental function CAT(cos_,VECTOR_TYPE_FULL)(x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    res%data = cos(x%data)
end function

elemental function CAT(tan_,VECTOR_TYPE_FULL)(x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    res%data = tan(x%data)
end function

elemental function CAT(asin_,VECTOR_TYPE_FULL)(x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    res%data = asin(x%data)
end function

elemental function CAT(acos_,VECTOR_TYPE_FULL)(x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    res%data = acos(x%data)
end function

elemental function CAT(atan_,VECTOR_TYPE_FULL)(x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    res%data = atan(x%data)
end function

elemental function CAT(atan2_,VECTOR_TYPE_FULL)(x, y) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x, y
    type(VECTOR_TYPE_FULL) :: res

    res%data = atan2(x%data, y%data)
end function

elemental function CAT(sinh_,VECTOR_TYPE_FULL)(x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    res%data = sinh(x%data)
end function

elemental function CAT(cosh_,VECTOR_TYPE_FULL)(x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    res%data = cosh(x%data)
end function

elemental function CAT(tanh_,VECTOR_TYPE_FULL)(x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    res%data = tanh(x%data)
end function

elemental function CAT(asinh_,VECTOR_TYPE_FULL)(x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    res%data = asinh(x%data)
end function

elemental function CAT(acosh_,VECTOR_TYPE_FULL)(x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    res%data = acosh(x%data)
end function

elemental function CAT(atanh_,VECTOR_TYPE_FULL)(x) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: x
    type(VECTOR_TYPE_FULL) :: res

    res%data = atanh(x%data)
end function

#endif
