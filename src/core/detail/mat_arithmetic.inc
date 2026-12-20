#ifndef GLMFF_IMPLEMENTATION
    interface operator(+)
        module procedure CAT(pos_,MATRIX_TYPE_FULL)
        module procedure CAT(add_,MATRIX_TYPE_FULL)
        module procedure CAT3(add_,MATRIX_TYPE_FULL,_scalar)
    end interface operator(+)
    interface operator(-)
        module procedure CAT(neg_,MATRIX_TYPE_FULL)
        module procedure CAT(sub_,MATRIX_TYPE_FULL)
        module procedure CAT3(sub_,MATRIX_TYPE_FULL,_scalar)
    end interface operator(-)
    interface operator(*)
        module procedure CAT3(mul_,MATRIX_TYPE_FULL,_mat2)
        module procedure CAT3(mul_,MATRIX_TYPE_FULL,_mat3)
        module procedure CAT3(mul_,MATRIX_TYPE_FULL,_mat4)
        module procedure CAT3(mul_,MATRIX_TYPE_FULL,_scalar)
        module procedure CAT(mul_scalar_,MATRIX_TYPE_FULL)
        module procedure CAT3(mul_,MATRIX_TYPE_FULL,_vec)
        module procedure CAT(mul_vec_,MATRIX_TYPE_FULL)
    end interface operator(*)
    interface operator(/)
        module procedure CAT3(div_,MATRIX_TYPE_FULL,_scalar)
        module procedure CAT(div_scalar_,MATRIX_TYPE_FULL)
    end interface operator(/)
    interface operator(+)
        module procedure CAT(add_scalar_,MATRIX_TYPE_FULL)
    end interface operator(+)
    interface operator(-)
        module procedure CAT(sub_scalar_,MATRIX_TYPE_FULL)
    end interface operator(-)
    interface operator(+)
        module procedure CAT3(add_,MATRIX_TYPE_FULL,_int)
        module procedure CAT(add_int_,MATRIX_TYPE_FULL)
    end interface operator(+)
    interface operator(-)
        module procedure CAT3(sub_,MATRIX_TYPE_FULL,_int)
        module procedure CAT(sub_int_,MATRIX_TYPE_FULL)
    end interface operator(-)
    interface operator(*)
        module procedure CAT3(mul_,MATRIX_TYPE_FULL,_int)
        module procedure CAT(mul_int_,MATRIX_TYPE_FULL)
    end interface operator(*)
    interface operator(/)
        module procedure CAT3(div_,MATRIX_TYPE_FULL,_int)
        module procedure CAT(div_int_,MATRIX_TYPE_FULL)
    end interface operator(/)
#else

#undef MAT_COLUMN
#if MATRIX_TYPE_NCOL == 2
#define MAT_COLUMN(A,X,J) A(:,1)*X(1,J) + A(:,2)*X(2,J)
#elif MATRIX_TYPE_NCOL == 3
#define MAT_COLUMN(A,X,J) A(:,1)*X(1,J) + A(:,2)*X(2,J) + A(:,3)*X(3,J)
#else
#define MAT_COLUMN(A,X,J) A(:,1)*X(1,J) + A(:,2)*X(2,J) + A(:,3)*X(3,J) + A(:,4)*X(4,J)
#endif

elemental function CAT(pos_,MATRIX_TYPE_FULL)(x) result(res)
    implicit none
    type(MATRIX_TYPE_FULL), intent(in) :: x
    type(MATRIX_TYPE_FULL) :: res

    res = x
end function

elemental function CAT(add_,MATRIX_TYPE_FULL)(a, b) result(res)
    implicit none
    type(MATRIX_TYPE_FULL), intent(in) :: a, b
    type(MATRIX_TYPE_FULL) :: res

    res%data = a%data + b%data
end function

elemental function CAT3(add_,MATRIX_TYPE_FULL,_scalar)(a, s) result(res)
    implicit none
    type(MATRIX_TYPE_FULL), intent(in) :: a
    SCALAR_TYPE_FULL, intent(in) :: s
    type(MATRIX_TYPE_FULL) :: res

    res%data = a%data + s
end function

elemental function CAT(neg_,MATRIX_TYPE_FULL)(x) result(res)
    implicit none
    type(MATRIX_TYPE_FULL), intent(in) :: x
    type(MATRIX_TYPE_FULL) :: res

    res%data = -x%data
end function

elemental function CAT(sub_,MATRIX_TYPE_FULL)(a, b) result(res)
    implicit none
    type(MATRIX_TYPE_FULL), intent(in) :: a, b
    type(MATRIX_TYPE_FULL) :: res

    res%data = a%data - b%data
end function

elemental function CAT3(sub_,MATRIX_TYPE_FULL,_scalar)(a, s) result(res)
    implicit none
    type(MATRIX_TYPE_FULL), intent(in) :: a
    SCALAR_TYPE_FULL, intent(in) :: s
    type(MATRIX_TYPE_FULL) :: res

    res%data = a%data - s
end function

elemental function CAT3(mul_,MATRIX_TYPE_FULL,_mat2)(a, b) result(res)
    implicit none
    type(MATRIX_TYPE_FULL), intent(in) :: a
    type(CAT3(MATRIX_TYPE_NAME,2x,MATRIX_TYPE_NCOL)), intent(in) :: b
    type(CAT3(MATRIX_TYPE_NAME,2x,MATRIX_TYPE_NROW)) :: res

    res%data(:,1) = MAT_COLUMN(a%data, b%data, 1)
    res%data(:,2) = MAT_COLUMN(a%data, b%data, 2)
end function

elemental function CAT3(mul_,MATRIX_TYPE_FULL,_mat3)(a, b) result(res)
    implicit none
    type(MATRIX_TYPE_FULL), intent(in) :: a
    type(CAT3(MATRIX_TYPE_NAME,3x,MATRIX_TYPE_NCOL)), intent(in) :: b
    type(CAT3(MATRIX_TYPE_NAME,3x,MATRIX_TYPE_NROW)) :: res

    res%data(:,1) = MAT_COLUMN(a%data, b%data, 1)
    res%data(:,2) = MAT_COLUMN(a%data, b%data, 2)
    res%data(:,3) = MAT_COLUMN(a%data, b%data, 3)
end function

elemental function CAT3(mul_,MATRIX_TYPE_FULL,_mat4)(a, b) result(res)
    implicit none
    type(MATRIX_TYPE_FULL), intent(in) :: a
    type(CAT3(MATRIX_TYPE_NAME,4x,MATRIX_TYPE_NCOL)), intent(in) :: b
    type(CAT3(MATRIX_TYPE_NAME,4x,MATRIX_TYPE_NROW)) :: res

    res%data(:,1) = MAT_COLUMN(a%data, b%data, 1)
    res%data(:,2) = MAT_COLUMN(a%data, b%data, 2)
    res%data(:,3) = MAT_COLUMN(a%data, b%data, 3)
    res%data(:,4) = MAT_COLUMN(a%data, b%data, 4)
end function

elemental function CAT3(mul_,MATRIX_TYPE_FULL,_scalar)(a, s) result(res)
    implicit none
    type(MATRIX_TYPE_FULL), intent(in) :: a
    SCALAR_TYPE_FULL, intent(in) :: s
    type(MATRIX_TYPE_FULL) :: res

    res%data = a%data * s
end function

elemental function CAT(mul_scalar_,MATRIX_TYPE_FULL)(s, a) result(res)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: s
    type(MATRIX_TYPE_FULL), intent(in) :: a
    type(MATRIX_TYPE_FULL) :: res

    res%data = s * a%data
end function

elemental function CAT3(mul_,MATRIX_TYPE_FULL,_vec)(a, v) result(res)
    implicit none
    type(MATRIX_TYPE_FULL), intent(in) :: a
    type(ROW_TYPE_FULL), intent(in) :: v
    type(COL_TYPE_FULL) :: res

    res%data = matmul(a%data, v%data)
end function

elemental function CAT(mul_vec_,MATRIX_TYPE_FULL)(v, a) result(res)
    implicit none
    type(COL_TYPE_FULL), intent(in) :: v
    type(MATRIX_TYPE_FULL), intent(in) :: a
    type(ROW_TYPE_FULL) :: res

    res%data = matmul(v%data, a%data)
end function

elemental function CAT3(div_,MATRIX_TYPE_FULL,_scalar)(a, s) result(res)
    implicit none
    type(MATRIX_TYPE_FULL), intent(in) :: a
    SCALAR_TYPE_FULL, intent(in) :: s
    type(MATRIX_TYPE_FULL) :: res

    res%data = a%data / s
end function

elemental function CAT(div_scalar_,MATRIX_TYPE_FULL)(s, a) result(res)
    implicit none
    type(MATRIX_TYPE_FULL), intent(in) :: a
    SCALAR_TYPE_FULL, intent(in) :: s
    type(MATRIX_TYPE_FULL) :: res

    res%data = s / a%data
end function

elemental function CAT(add_scalar_,MATRIX_TYPE_FULL)(a, b) result(res)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: a
    type(MATRIX_TYPE_FULL), intent(in) :: b
    type(MATRIX_TYPE_FULL) :: res

    res%data = a + b%data
end function

elemental function CAT(sub_scalar_,MATRIX_TYPE_FULL)(a, b) result(res)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: a
    type(MATRIX_TYPE_FULL), intent(in) :: b
    type(MATRIX_TYPE_FULL) :: res

    res%data = a - b%data
end function

elemental function CAT3(add_,MATRIX_TYPE_FULL,_int)(a, b) result(res)
    implicit none
    type(MATRIX_TYPE_FULL), intent(in) :: a
    integer, intent(in) :: b
    type(MATRIX_TYPE_FULL) :: res

    res%data = a%data + real(b, kind=SCALAR_TYPE_KIND)
end function

elemental function CAT(add_int_,MATRIX_TYPE_FULL)(a, b) result(res)
    implicit none
    integer, intent(in) :: a
    type(MATRIX_TYPE_FULL), intent(in) :: b
    type(MATRIX_TYPE_FULL) :: res

    res%data = real(a, kind=SCALAR_TYPE_KIND) + b%data
end function

elemental function CAT3(sub_,MATRIX_TYPE_FULL,_int)(a, b) result(res)
    implicit none
    type(MATRIX_TYPE_FULL), intent(in) :: a
    integer, intent(in) :: b
    type(MATRIX_TYPE_FULL) :: res

    res%data = a%data - real(b, kind=SCALAR_TYPE_KIND)
end function

elemental function CAT(sub_int_,MATRIX_TYPE_FULL)(a, b) result(res)
    implicit none
    integer, intent(in) :: a
    type(MATRIX_TYPE_FULL), intent(in) :: b
    type(MATRIX_TYPE_FULL) :: res

    res%data = real(a, kind=SCALAR_TYPE_KIND) - b%data
end function

elemental function CAT3(mul_,MATRIX_TYPE_FULL,_int)(a, b) result(res)
    implicit none
    type(MATRIX_TYPE_FULL), intent(in) :: a
    integer, intent(in) :: b
    type(MATRIX_TYPE_FULL) :: res

    res%data = a%data * real(b, kind=SCALAR_TYPE_KIND)
end function

elemental function CAT(mul_int_,MATRIX_TYPE_FULL)(a, b) result(res)
    implicit none
    integer, intent(in) :: a
    type(MATRIX_TYPE_FULL), intent(in) :: b
    type(MATRIX_TYPE_FULL) :: res

    res%data = real(a, kind=SCALAR_TYPE_KIND) * b%data
end function

elemental function CAT3(div_,MATRIX_TYPE_FULL,_int)(a, b) result(res)
    implicit none
    type(MATRIX_TYPE_FULL), intent(in) :: a
    integer, intent(in) :: b
    type(MATRIX_TYPE_FULL) :: res

    res%data = a%data / real(b, kind=SCALAR_TYPE_KIND)
end function

elemental function CAT(div_int_,MATRIX_TYPE_FULL)(a, b) result(res)
    implicit none
    integer, intent(in) :: a
    type(MATRIX_TYPE_FULL), intent(in) :: b
    type(MATRIX_TYPE_FULL) :: res

    res%data = real(a, kind=SCALAR_TYPE_KIND) / b%data
end function

#endif
