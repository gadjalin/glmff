#if SOURCE_TYPE_NCOL != MATRIX_TYPE_NCOL || SOURCE_TYPE_NROW != MATRIX_TYPE_NROW || SOURCE_TYPE_ID != MATRIX_TYPE_ID
#undef SOURCE_TYPE_FULL
#define SOURCE_TYPE_FULL CAT4(SOURCE_TYPE_NAME,SOURCE_TYPE_NCOL,x,SOURCE_TYPE_NROW)
#ifndef GLMFF_IMPLEMENTATION
    interface MATRIX_TYPE_FULL
        module procedure CAT3(MATRIX_TYPE_FULL,_from_,SOURCE_TYPE_FULL)
    end interface MATRIX_TYPE_FULL
#else

elemental function CAT3(MATRIX_TYPE_FULL,_from_,SOURCE_TYPE_FULL)(m) result(res)
    implicit none
    type(SOURCE_TYPE_FULL), intent(in) :: m
    type(MATRIX_TYPE_FULL) :: res

    integer, parameter :: nr = min(MATRIX_TYPE_NROW, SOURCE_TYPE_NROW)
    integer, parameter :: nc = min(MATRIX_TYPE_NCOL, SOURCE_TYPE_NCOL)
    integer :: k

    res%data = 0
    do k = 1, min(MATRIX_TYPE_NCOL, MATRIX_TYPE_NROW)
        res%data(k,k) = 1
    end do
    res%data(1:nr,1:nc) = real(m%data(1:nr,1:nc), kind=SCALAR_TYPE_KIND)
end function

#endif
#endif
