#if VECTOR_TYPE_SIZE == 3
#ifndef GLMFF_IMPLEMENTATION
    interface VECTOR_TYPE_FULL
        module procedure CAT(VECTOR_TYPE_FULL,_xy_z)
        module procedure CAT(VECTOR_TYPE_FULL,_x_yz)
    end interface VECTOR_TYPE_FULL
#else

elemental function CAT(VECTOR_TYPE_FULL,_xy_z)(xy, z) result(vec)
    implicit none
    type(CAT(VECTOR_TYPE_NAME,2)), intent(in) :: xy
    SCALAR_TYPE_FULL, intent(in) :: z
    type(VECTOR_TYPE_FULL) :: vec

    vec%data = [xy%data, z]
end function

elemental function CAT(VECTOR_TYPE_FULL,_x_yz)(x, yz) result(vec)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: x
    type(CAT(VECTOR_TYPE_NAME,2)), intent(in) :: yz
    type(VECTOR_TYPE_FULL) :: vec

    vec%data = [x, yz%data]
end function

#endif
#elif VECTOR_TYPE_SIZE == 4
#ifndef GLMFF_IMPLEMENTATION
    interface VECTOR_TYPE_FULL
        module procedure CAT(VECTOR_TYPE_FULL,_xyz_w)
        module procedure CAT(VECTOR_TYPE_FULL,_x_yzw)
        module procedure CAT(VECTOR_TYPE_FULL,_xy_zw)
        module procedure CAT(VECTOR_TYPE_FULL,_xy_z_w)
        module procedure CAT(VECTOR_TYPE_FULL,_x_yz_w)
        module procedure CAT(VECTOR_TYPE_FULL,_x_y_zw)
    end interface VECTOR_TYPE_FULL
#else

elemental function CAT(VECTOR_TYPE_FULL,_xyz_w)(xyz, w) result(vec)
    implicit none
    type(CAT(VECTOR_TYPE_NAME,3)), intent(in) :: xyz
    SCALAR_TYPE_FULL, intent(in) :: w
    type(VECTOR_TYPE_FULL) :: vec

    vec%data = [xyz%data, w]
end function

elemental function CAT(VECTOR_TYPE_FULL,_x_yzw)(x, yzw) result(vec)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: x
    type(CAT(VECTOR_TYPE_NAME,3)), intent(in) :: yzw
    type(VECTOR_TYPE_FULL) :: vec

    vec%data = [x, yzw%data]
end function

elemental function CAT(VECTOR_TYPE_FULL,_xy_zw)(xy, zw) result(vec)
    implicit none
    type(CAT(VECTOR_TYPE_NAME,2)), intent(in) :: xy
    type(CAT(VECTOR_TYPE_NAME,2)), intent(in) :: zw
    type(VECTOR_TYPE_FULL) :: vec

    vec%data = [xy%data, zw%data]
end function

elemental function CAT(VECTOR_TYPE_FULL,_xy_z_w)(xy, z, w) result(vec)
    implicit none
    type(CAT(VECTOR_TYPE_NAME,2)), intent(in) :: xy
    SCALAR_TYPE_FULL, intent(in) :: z
    SCALAR_TYPE_FULL, intent(in) :: w
    type(VECTOR_TYPE_FULL) :: vec

    vec%data = [xy%data, z, w]
end function

elemental function CAT(VECTOR_TYPE_FULL,_x_yz_w)(x, yz, w) result(vec)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: x
    type(CAT(VECTOR_TYPE_NAME,2)), intent(in) :: yz
    SCALAR_TYPE_FULL, intent(in) :: w
    type(VECTOR_TYPE_FULL) :: vec

    vec%data = [x, yz%data, w]
end function

elemental function CAT(VECTOR_TYPE_FULL,_x_y_zw)(x, y, zw) result(vec)
    implicit none
    SCALAR_TYPE_FULL, intent(in) :: x
    SCALAR_TYPE_FULL, intent(in) :: y
    type(CAT(VECTOR_TYPE_NAME,2)), intent(in) :: zw
    type(VECTOR_TYPE_FULL) :: vec

    vec%data = [x, y, zw%data]
end function

#endif
#endif

#undef SOURCE_TYPE_NAME
#undef SOURCE_TYPE_ID
#define SOURCE_TYPE_NAME bvec
#define SOURCE_TYPE_ID 0
#include "vec_from_vectors.inc"

#undef SOURCE_TYPE_NAME
#undef SOURCE_TYPE_ID
#define SOURCE_TYPE_NAME ivec
#define SOURCE_TYPE_ID 1
#include "vec_from_vectors.inc"

#undef SOURCE_TYPE_NAME
#undef SOURCE_TYPE_ID
#define SOURCE_TYPE_NAME vec
#define SOURCE_TYPE_ID 2
#include "vec_from_vectors.inc"

#undef SOURCE_TYPE_NAME
#undef SOURCE_TYPE_ID
#define SOURCE_TYPE_NAME dvec
#define SOURCE_TYPE_ID 3
#include "vec_from_vectors.inc"
