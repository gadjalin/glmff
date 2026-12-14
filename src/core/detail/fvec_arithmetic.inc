#ifndef GLMFF_IMPLEMENTATION
    interface operator(+)
        module procedure CAT3(add_,VECTOR_TYPE_FULL,_int)
        module procedure CAT(add_int_,VECTOR_TYPE_FULL)
    end interface operator(+)
    interface operator(-)
        module procedure CAT3(sub_,VECTOR_TYPE_FULL,_int)
        module procedure CAT(sub_int_,VECTOR_TYPE_FULL)
    end interface operator(-)
    interface operator(*)
        module procedure CAT3(mul_,VECTOR_TYPE_FULL,_int)
        module procedure CAT(mul_int_,VECTOR_TYPE_FULL)
    end interface operator(*)
    interface operator(/)
        module procedure CAT3(div_,VECTOR_TYPE_FULL,_int)
        module procedure CAT(div_int_,VECTOR_TYPE_FULL)
    end interface operator(/)
#else

elemental function CAT3(add_,VECTOR_TYPE_FULL,_int)(a, b) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: a
    integer, intent(in) :: b
    type(VECTOR_TYPE_FULL) :: res

    res%data = a%data + real(b, kind=SCALAR_TYPE_KIND)
end function

elemental function CAT(add_int_,VECTOR_TYPE_FULL)(a, b) result(res)
    implicit none
    integer, intent(in) :: a
    type(VECTOR_TYPE_FULL), intent(in) :: b
    type(VECTOR_TYPE_FULL) :: res

    res%data = real(a, kind=SCALAR_TYPE_KIND) + b%data
end function

elemental function CAT3(sub_,VECTOR_TYPE_FULL,_int)(a, b) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: a
    integer, intent(in) :: b
    type(VECTOR_TYPE_FULL) :: res

    res%data = a%data - real(b, kind=SCALAR_TYPE_KIND)
end function

elemental function CAT(sub_int_,VECTOR_TYPE_FULL)(a, b) result(res)
    implicit none
    integer, intent(in) :: a
    type(VECTOR_TYPE_FULL), intent(in) :: b
    type(VECTOR_TYPE_FULL) :: res

    res%data = real(a, kind=SCALAR_TYPE_KIND) - b%data
end function

elemental function CAT3(mul_,VECTOR_TYPE_FULL,_int)(a, b) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: a
    integer, intent(in) :: b
    type(VECTOR_TYPE_FULL) :: res

    res%data = a%data * real(b, kind=SCALAR_TYPE_KIND)
end function

elemental function CAT(mul_int_,VECTOR_TYPE_FULL)(a, b) result(res)
    implicit none
    integer, intent(in) :: a
    type(VECTOR_TYPE_FULL), intent(in) :: b
    type(VECTOR_TYPE_FULL) :: res

    res%data = real(a, kind=SCALAR_TYPE_KIND) * b%data
end function

elemental function CAT3(div_,VECTOR_TYPE_FULL,_int)(a, b) result(res)
    implicit none
    type(VECTOR_TYPE_FULL), intent(in) :: a
    integer, intent(in) :: b
    type(VECTOR_TYPE_FULL) :: res

    res%data = a%data / real(b, kind=SCALAR_TYPE_KIND)
end function

elemental function CAT(div_int_,VECTOR_TYPE_FULL)(a, b) result(res)
    implicit none
    integer, intent(in) :: a
    type(VECTOR_TYPE_FULL), intent(in) :: b
    type(VECTOR_TYPE_FULL) :: res

    res%data = real(a, kind=SCALAR_TYPE_KIND) / b%data
end function

#endif
