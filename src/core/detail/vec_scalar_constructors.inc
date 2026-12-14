pure function CAT(VECTOR_TYPE_FULL,_int)(s) result(vec)
    implicit none
    integer, intent(in) :: s
    type(VECTOR_TYPE_FULL) :: vec

    vec%data = SCALAR_CONVERT(s, kind=SCALAR_TYPE_KIND)
end function

pure function CAT(VECTOR_TYPE_FULL,_real32)(s) result(vec)
    implicit none
    real(kind=real32), intent(in) :: s
    type(VECTOR_TYPE_FULL) :: vec

    vec%data = SCALAR_CONVERT(s, kind=SCALAR_TYPE_KIND)
end function

pure function CAT(VECTOR_TYPE_FULL,_real64)(s) result(vec)
    implicit none
    real(kind=real64), intent(in) :: s
    type(VECTOR_TYPE_FULL) :: vec

    vec%data = SCALAR_CONVERT(s, kind=SCALAR_TYPE_KIND)
end function

