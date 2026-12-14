#ifndef GLMFF_IMPLEMENTATION
    interface ortho
        module procedure CAT(ortho_,MATRIX_TYPE_NAME)
        module procedure CAT(ortho_full_,MATRIX_TYPE_NAME)
    end interface ortho
    interface orthoZO
        module procedure CAT(orthoZO_,MATRIX_TYPE_NAME)
    end interface orthoZO
    interface orthoNO
        module procedure CAT(orthoNO_,MATRIX_TYPE_NAME)
    end interface orthoNO
    interface orthoLH
        module procedure CAT(orthoLH_,MATRIX_TYPE_NAME)
    end interface orthoLH
    interface orthoRH
        module procedure CAT(orthoRH_,MATRIX_TYPE_NAME)
    end interface orthoRH
    interface orthoLH_ZO
        module procedure CAT(orthoLH_ZO_,MATRIX_TYPE_NAME)
    end interface orthoLH_ZO
    interface orthoLH_NO
        module procedure CAT(orthoLH_NO_,MATRIX_TYPE_NAME)
    end interface orthoLH_NO
    interface orthoRH_ZO
        module procedure CAT(orthoRH_ZO_,MATRIX_TYPE_NAME)
    end interface orthoRH_ZO
    interface orthoRH_NO
        module procedure CAT(orthoRH_NO_,MATRIX_TYPE_NAME)
    end interface orthoRH_NO
    interface frustumZO
        module procedure CAT(frustumZO_,MATRIX_TYPE_NAME)
    end interface frustumZO
    interface frustumNO
        module procedure CAT(frustumNO_,MATRIX_TYPE_NAME)
    end interface frustumNO
    interface frustumLH
        module procedure CAT(frustumLH_,MATRIX_TYPE_NAME)
    end interface frustumLH
    interface frustumRH
        module procedure CAT(frustumRH_,MATRIX_TYPE_NAME)
    end interface frustumRH
    interface frustumLH_ZO
        module procedure CAT(frustumLH_ZO_,MATRIX_TYPE_NAME)
    end interface frustumLH_ZO
    interface frustumLH_NO
        module procedure CAT(frustumLH_NO_,MATRIX_TYPE_NAME)
    end interface frustumLH_NO
    interface frustumRH_ZO
        module procedure CAT(frustumRH_ZO_,MATRIX_TYPE_NAME)
    end interface frustumRH_ZO
    interface frustumRH_NO
        module procedure CAT(frustumRH_NO_,MATRIX_TYPE_NAME)
    end interface frustumRH_NO
    interface frustum
        module procedure CAT(frustum_,MATRIX_TYPE_NAME)
    end interface frustum
    interface perspective
        module procedure CAT(perspective_,MATRIX_TYPE_NAME)
        module procedure CAT(perspectiveFov_,MATRIX_TYPE_NAME)
    end interface perspective
    interface perspectiveZO
        module procedure CAT(perspectiveZO_,MATRIX_TYPE_NAME)
        module procedure CAT(perspectiveFovZO_,MATRIX_TYPE_NAME)
    end interface perspectiveZO
    interface perspectiveNO
        module procedure CAT(perspectiveNO_,MATRIX_TYPE_NAME)
        module procedure CAT(perspectiveFovNO_,MATRIX_TYPE_NAME)
    end interface perspectiveNO
    interface perspectiveLH
        module procedure CAT(perspectiveLH_,MATRIX_TYPE_NAME)
        module procedure CAT(perspectiveFovLH_,MATRIX_TYPE_NAME)
    end interface perspectiveLH
    interface perspectiveRH
        module procedure CAT(perspectiveRH_,MATRIX_TYPE_NAME)
        module procedure CAT(perspectiveFovRH_,MATRIX_TYPE_NAME)
    end interface perspectiveRH
    interface perspectiveLH_ZO
        module procedure CAT(perspectiveLH_ZO_,MATRIX_TYPE_NAME)
        module procedure CAT(perspectiveFovLH_ZO_,MATRIX_TYPE_NAME)
    end interface perspectiveLH_ZO
    interface perspectiveLH_NO
        module procedure CAT(perspectiveLH_NO_,MATRIX_TYPE_NAME)
        module procedure CAT(perspectiveFovLH_NO_,MATRIX_TYPE_NAME)
    end interface perspectiveLH_NO
    interface perspectiveRH_ZO
        module procedure CAT(perspectiveRH_ZO_,MATRIX_TYPE_NAME)
        module procedure CAT(perspectiveFovRH_ZO_,MATRIX_TYPE_NAME)
    end interface perspectiveRH_ZO
    interface perspectiveRH_NO
        module procedure CAT(perspectiveRH_NO_,MATRIX_TYPE_NAME)
        module procedure CAT(perspectiveFovRH_NO_,MATRIX_TYPE_NAME)
    end interface perspectiveRH_NO
    interface infinitePerspective
        module procedure CAT(infinitePerspective_,MATRIX_TYPE_NAME)
    end interface infinitePerspective
    interface infinitePerspectiveLH
        module procedure CAT(infinitePerspectiveLH_,MATRIX_TYPE_NAME)
    end interface infinitePerspectiveLH
    interface infinitePerspectiveRH
        module procedure CAT(infinitePerspectiveRH_,MATRIX_TYPE_NAME)
    end interface infinitePerspectiveRH
    interface infinitePerspectiveLH_ZO
        module procedure CAT(infinitePerspectiveLH_ZO_,MATRIX_TYPE_NAME)
    end interface infinitePerspectiveLH_ZO
    interface infinitePerspectiveLH_NO
        module procedure CAT(infinitePerspectiveLH_NO_,MATRIX_TYPE_NAME)
    end interface infinitePerspectiveLH_NO
    interface infinitePerspectiveRH_ZO
        module procedure CAT(infinitePerspectiveRH_ZO_,MATRIX_TYPE_NAME)
    end interface infinitePerspectiveRH_ZO
    interface infinitePerspectiveRH_NO
        module procedure CAT(infinitePerspectiveRH_NO_,MATRIX_TYPE_NAME)
    end interface infinitePerspectiveRH_NO
    interface tweakedInfinitePerspective
        module procedure CAT(tweakedInfinitePerspective_,MATRIX_TYPE_NAME)
        module procedure CAT(tweakedInfinitePerspective_eps_,MATRIX_TYPE_NAME)
    end interface tweakedInfinitePerspective
#else

elemental function CAT(ortho_,MATRIX_TYPE_NAME)(left, right, bottom, top) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    res%data(1,1) = two / (right - left)
    res%data(2,2) = two / (top - bottom)
    res%data(3,3) = -one
    res%data(1,4) = - (right + left) / (right - left)
    res%data(2,4) = - (top + bottom) / (top - bottom)
end function

elemental function CAT(orthoLH_ZO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    res%data(1,1) = two / (right - left)
    res%data(2,2) = two / (top - bottom)
    res%data(3,3) = one / (far - near)
    res%data(1,4) = - (right + left) / (right - left)
    res%data(2,4) = - (top + bottom) / (top - bottom)
    res%data(3,4) = - near / (far - near)
end function

elemental function CAT(orthoLH_NO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND), parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    res%data(1,1) = two / (right - left)
    res%data(2,2) = two / (top - bottom)
    res%data(3,3) = two / (far - near)
    res%data(1,4) = - (right + left) / (right - left)
    res%data(2,4) = - (top + bottom) / (top - bottom)
    res%data(3,4) = - (far + near) / (far - near)
end function

elemental function CAT(orthoRH_ZO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    res%data(1,1) = two / (right - left)
    res%data(2,2) = two / (top - bottom)
    res%data(3,3) = -one / (far - near)
    res%data(1,4) = - (right + left) / (right - left)
    res%data(2,4) = - (top + bottom) / (top - bottom)
    res%data(3,4) = - near / (far - near)
end function

elemental function CAT(orthoRH_NO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND), parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    res%data(1,1) = two / (right - left)
    res%data(2,2) = two / (top - bottom)
    res%data(3,3) = - two / (far - near)
    res%data(1,4) = - (right + left) / (right - left)
    res%data(2,4) = - (top + bottom) / (top - bottom)
    res%data(3,4) = - (far + near) / (far - near)
end function

elemental function CAT(orthoZO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL & GLMFF_CLIP_CONTROL_LH_BIT
    res = CAT(orthoLH_ZO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#else
    res = CAT(orthoRH_ZO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#endif
end function

elemental function CAT(orthoNO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL & GLMFF_CLIP_CONTROL_LH_BIT
    res = CAT(orthoLH_NO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#else
    res = CAT(orthoRH_NO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#endif
end function

elemental function CAT(orthoLH_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL & GLMFF_CLIP_CONTROL_ZO_BIT
    res = CAT(orthoLH_ZO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#else
    res = CAT(orthoLH_NO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#endif
end function

elemental function CAT(orthoRH_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL & GLMFF_CLIP_CONTROL_ZO_BIT
    res = CAT(orthoRH_ZO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#else
    res = CAT(orthoRH_NO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#endif
end function

elemental function CAT(ortho_full_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_LH_ZO
    res = CAT(orthoLH_ZO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#elif GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_LH_NO
    res = CAT(orthoLH_NO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#elif GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_RH_ZO
    res = CAT(orthoRH_ZO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#elif GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_RH_NO
    res = CAT(orthoRH_NO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#endif
end function

elemental function CAT(frustumLH_ZO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND), parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    res%data = zero
    res%data(1,1) = (two * near) / (right - left)
    res%data(2,2) = (two * near) / (top - bottom)
    res%data(1,3) = -(right + left) / (right - left)
    res%data(2,3) = -(top + bottom) / (top - bottom)
    res%data(3,3) = far / (far - near)
    res%data(4,3) = one
    res%data(3,4) = -(far * near) / (far - near)
end function

elemental function CAT(frustumLH_NO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND), parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    res%data = zero
    res%data(1,1) = (two * near) / (right - left)
    res%data(2,2) = (two * near) / (top - bottom)
    res%data(1,3) = -(right + left) / (right - left)
    res%data(2,3) = -(top + bottom) / (top - bottom)
    res%data(3,3) = (far + near) / (far - near)
    res%data(4,3) = one
    res%data(3,4) = -(two * far * near) / (far - near)
end function

elemental function CAT(frustumRH_ZO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND), parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    res%data = zero
    res%data(1,1) = (two * near) / (right - left)
    res%data(2,2) = (two * near) / (top - bottom)
    res%data(1,3) = (right + left) / (right - left)
    res%data(2,3) = (top + bottom) / (top - bottom)
    res%data(3,3) = far / (near - far)
    res%data(4,3) = -one
    res%data(3,4) = -(far * near) / (far - near)
end function

elemental function CAT(frustumRH_NO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND), parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    res%data = zero
    res%data(1,1) = (two * near) / (right - left)
    res%data(2,2) = (two * near) / (top - bottom)
    res%data(1,3) = (right + left) / (right - left)
    res%data(2,3) = (top + bottom) / (top - bottom)
    res%data(3,3) = - (far + near) / (far - near)
    res%data(4,3) = -one
    res%data(3,4) = -(two * far * near) / (far - near)
end function

elemental function CAT(frustumZO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL & GLMFF_CLIP_CONTROL_LH_BIT
    res = CAT(frustumLH_ZO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#else
    res = CAT(frustumRH_ZO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#endif
end function

elemental function CAT(frustumNO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL & GLMFF_CLIP_CONTROL_LH_BIT
    res = CAT(frustumLH_NO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#else
    res = CAT(frustumRH_NO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#endif
end function

elemental function CAT(frustumLH_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL & GLMFF_CLIP_CONTROL_ZO_BIT
    res = CAT(frustumLH_ZO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#else
    res = CAT(frustumLH_NO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#endif
end function

elemental function CAT(frustumRH_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL & GLMFF_CLIP_CONTROL_ZO_BIT
    res = CAT(frustumRH_ZO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#else
    res = CAT(frustumRH_NO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#endif
end function

elemental function CAT(frustum_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: left, right, bottom, top, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_LH_ZO
    res = CAT(frustumLH_ZO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#elif GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_LH_NO
    res = CAT(frustumLH_NO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#elif GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_RH_ZO
    res = CAT(frustumRH_ZO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#elif GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_RH_NO
    res = CAT(frustumRH_NO_,MATRIX_TYPE_NAME)(left, right, bottom, top, near, far)
#endif
end function

elemental function CAT(perspectiveRH_ZO_,MATRIX_TYPE_NAME)(fovy, aspect, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fovy, aspect, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND) :: tan_half_fovy
    real(kind=SCALAR_TYPE_KIND), parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: half = CAT(0.5_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)

    tan_half_fovy = tan(fovy * half)

    res%data = zero
    res%data(1,1) = one / (aspect * tan_half_fovy)
    res%data(2,2) = one / (tan_half_fovy)
    res%data(3,3) = far / (near - far)
    res%data(4,3) = - one
    res%data(3,4) = - (far * near) / (far - near)
end function

elemental function CAT(perspectiveRH_NO_,MATRIX_TYPE_NAME)(fovy, aspect, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fovy, aspect, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND) :: tan_half_fovy
    real(kind=SCALAR_TYPE_KIND), parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: half = CAT(0.5_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    tan_half_fovy = tan(fovy * half)

    res%data = zero
    res%data(1,1) = one / (aspect * tan_half_fovy)
    res%data(2,2) = one / (tan_half_fovy)
    res%data(3,3) = - (far + near) / (far - near)
    res%data(4,3) = - one
    res%data(3,4) = - (two * far * near) / (far - near)
end function

elemental function CAT(perspectiveLH_ZO_,MATRIX_TYPE_NAME)(fovy, aspect, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fovy, aspect, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND) :: tan_half_fovy
    real(kind=SCALAR_TYPE_KIND), parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: half = CAT(0.5_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)

    tan_half_fovy = tan(fovy * half)

    res%data = zero
    res%data(1,1) = one / (aspect * tan_half_fovy)
    res%data(2,2) = one / (tan_half_fovy)
    res%data(3,3) = far / (far - near)
    res%data(4,3) = one
    res%data(3,4) = - (far * near) / (far - near)
end function

elemental function CAT(perspectiveLH_NO_,MATRIX_TYPE_NAME)(fovy, aspect, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fovy, aspect, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND) :: tan_half_fovy
    real(kind=SCALAR_TYPE_KIND), parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: half = CAT(0.5_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    tan_half_fovy = tan(fovy * half)

    res%data = zero
    res%data(1,1) = one / (aspect * tan_half_fovy)
    res%data(2,2) = one / (tan_half_fovy)
    res%data(3,3) = (far + near) / (far - near)
    res%data(4,3) = one
    res%data(3,4) = - (two * far * near) / (far - near)
end function

elemental function CAT(perspectiveZO_,MATRIX_TYPE_NAME)(fovy, aspect, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fovy, aspect, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL & GLMFF_CLIP_CONTROL_LH_BIT
    res = CAT(perspectiveLH_ZO_,MATRIX_TYPE_NAME)(fovy, aspect, near, far)
#else
    res = CAT(perspectiveRH_ZO_,MATRIX_TYPE_NAME)(fovy, aspect, near, far)
#endif
end function

elemental function CAT(perspectiveNO_,MATRIX_TYPE_NAME)(fovy, aspect, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fovy, aspect, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL & GLMFF_CLIP_CONTROL_LH_BIT
    res = CAT(perspectiveLH_NO_,MATRIX_TYPE_NAME)(fovy, aspect, near, far)
#else
    res = CAT(perspectiveRH_NO_,MATRIX_TYPE_NAME)(fovy, aspect, near, far)
#endif
end function

elemental function CAT(perspectiveLH_,MATRIX_TYPE_NAME)(fovy, aspect, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fovy, aspect, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL & GLMFF_CLIP_CONTROL_ZO_BIT
    res = CAT(perspectiveLH_ZO_,MATRIX_TYPE_NAME)(fovy, aspect, near, far)
#else
    res = CAT(perspectiveLH_NO_,MATRIX_TYPE_NAME)(fovy, aspect, near, far)
#endif
end function

elemental function CAT(perspectiveRH_,MATRIX_TYPE_NAME)(fovy, aspect, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fovy, aspect, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL & GLMFF_CLIP_CONTROL_ZO_BIT
    res = CAT(perspectiveRH_ZO_,MATRIX_TYPE_NAME)(fovy, aspect, near, far)
#else
    res = CAT(perspectiveRH_NO_,MATRIX_TYPE_NAME)(fovy, aspect, near, far)
#endif
end function

elemental function CAT(perspective_,MATRIX_TYPE_NAME)(fovy, aspect, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fovy, aspect, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_LH_ZO
    res = CAT(perspectiveLH_ZO_,MATRIX_TYPE_NAME)(fovy, aspect, near, far)
#elif GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_LH_NO
    res = CAT(perspectiveLH_NO_,MATRIX_TYPE_NAME)(fovy, aspect, near, far)
#elif GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_RH_ZO
    res = CAT(perspectiveRH_ZO_,MATRIX_TYPE_NAME)(fovy, aspect, near, far)
#elif GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_RH_NO
    res = CAT(perspectiveRH_NO_,MATRIX_TYPE_NAME)(fovy, aspect, near, far)
#endif
end function

elemental function CAT(perspectiveFovRH_ZO_,MATRIX_TYPE_NAME)(fov, width, height, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fov, width, height, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND) :: h, w
    real(kind=SCALAR_TYPE_KIND), parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: half = CAT(0.5_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)

    h = cos(half * fov) / sin(half * fov)
    w = h * height / width

    res%data = zero
    res%data(1,1) = w
    res%data(2,2) = h
    res%data(3,3) = far / (near - far)
    res%data(4,3) = - one
    res%data(3,4) = - (far * near) / (far - near)
end function

elemental function CAT(perspectiveFovRH_NO_,MATRIX_TYPE_NAME)(fov, width, height, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fov, width, height, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND) :: h, w
    real(kind=SCALAR_TYPE_KIND), parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: half = CAT(0.5_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    h = cos(half * fov) / sin(half * fov)
    w = h * height / width

    res%data = zero
    res%data(1,1) = w
    res%data(2,2) = h
    res%data(3,3) = - (far + near) / (far - near)
    res%data(4,3) = - one
    res%data(3,4) = - (two * far * near) / (far - near)
end function

elemental function CAT(perspectiveFovLH_ZO_,MATRIX_TYPE_NAME)(fov, width, height, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fov, width, height, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND) :: h, w
    real(kind=SCALAR_TYPE_KIND), parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: half = CAT(0.5_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)

    h = cos(half * fov) / sin(half * fov)
    w = h * height / width

    res%data = zero
    res%data(1,1) = w
    res%data(2,2) = h
    res%data(3,3) = far / (far - near)
    res%data(4,3) = one
    res%data(3,4) = - (far * near) / (far - near)
end function

elemental function CAT(perspectiveFovLH_NO_,MATRIX_TYPE_NAME)(fov, width, height, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fov, width, height, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND) :: h, w
    real(kind=SCALAR_TYPE_KIND), parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: half = CAT(0.5_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    h = cos(half * fov) / sin(half * fov)
    w = h * height / width

    res%data = zero
    res%data(1,1) = w
    res%data(2,2) = h
    res%data(3,3) = (far + near) / (far - near)
    res%data(4,3) = one
    res%data(3,4) = - (two * far * near) / (far - near)
end function

elemental function CAT(perspectiveFovZO_,MATRIX_TYPE_NAME)(fov, width, height, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fov, width, height, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL & GLMFF_CLIP_CONTROL_LH_BIT
    res = CAT(perspectiveFovLH_ZO_,MATRIX_TYPE_NAME)(fov, width, height, near, far)
#else
    res = CAT(perspectiveFovRH_ZO_,MATRIX_TYPE_NAME)(fov, width, height, near, far)
#endif
end function

elemental function CAT(perspectiveFovNO_,MATRIX_TYPE_NAME)(fov, width, height, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fov, width, height, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL & GLMFF_CLIP_CONTROL_LH_BIT
    res = CAT(perspectiveFovLH_NO_,MATRIX_TYPE_NAME)(fov, width, height, near, far)
#else
    res = CAT(perspectiveFovRH_NO_,MATRIX_TYPE_NAME)(fov, width, height, near, far)
#endif
end function

elemental function CAT(perspectiveFovLH_,MATRIX_TYPE_NAME)(fov, width, height, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fov, width, height, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL & GLMFF_CLIP_CONTROL_ZO_BIT
    res = CAT(perspectiveFovLH_ZO_,MATRIX_TYPE_NAME)(fov, width, height, near, far)
#else
    res = CAT(perspectiveFovLH_NO_,MATRIX_TYPE_NAME)(fov, width, height, near, far)
#endif
end function

elemental function CAT(perspectiveFovRH_,MATRIX_TYPE_NAME)(fov, width, height, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fov, width, height, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL & GLMFF_CLIP_CONTROL_ZO_BIT
    res = CAT(perspectiveFovRH_ZO_,MATRIX_TYPE_NAME)(fov, width, height, near, far)
#else
    res = CAT(perspectiveFovRH_NO_,MATRIX_TYPE_NAME)(fov, width, height, near, far)
#endif
end function

elemental function CAT(perspectiveFov_,MATRIX_TYPE_NAME)(fov, width, height, near, far) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fov, width, height, near, far
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_LH_ZO
    res = CAT(perspectiveFovLH_ZO_,MATRIX_TYPE_NAME)(fov, width, height, near, far)
#elif GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_LH_NO
    res = CAT(perspectiveFovLH_NO_,MATRIX_TYPE_NAME)(fov, width, height, near, far)
#elif GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_RH_ZO
    res = CAT(perspectiveFovRH_ZO_,MATRIX_TYPE_NAME)(fov, width , height, near, far)
#elif GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_RH_NO
    res = CAT(perspectiveFovRH_NO_,MATRIX_TYPE_NAME)(fov, width, height, near, far)
#endif
end function

elemental function CAT(infinitePerspectiveRH_ZO_,MATRIX_TYPE_NAME)(fovy, aspect, near) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fovy, aspect, near
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND) :: rnge, left, right, bottom, top
    real(kind=SCALAR_TYPE_KIND), parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: half = CAT(0.5_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    rnge = tan(fovy * half) * near
    left = -rnge * aspect
    right = rnge * aspect
    bottom = -rnge
    top = rnge

    res%data = zero
    res%data(1,1) = (two * near) / (right - left)
    res%data(2,2) = (two * near) / (top - bottom)
    res%data(3,3) = - one
    res%data(4,3) = - one
    res%data(3,4) = - near
end function

elemental function CAT(infinitePerspectiveRH_NO_,MATRIX_TYPE_NAME)(fovy, aspect, near) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fovy, aspect, near
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND) :: rnge, left, right, bottom, top
    real(kind=SCALAR_TYPE_KIND), parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: half = CAT(0.5_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    rnge = tan(fovy * half) * near
    left = -rnge * aspect
    right = rnge * aspect
    bottom = -rnge
    top = rnge

    res%data = zero
    res%data(1,1) = (two * near) / (right - left)
    res%data(2,2) = (two * near) / (top - bottom)
    res%data(3,3) = - one
    res%data(4,3) = - one
    res%data(3,4) = - two * near
end function

elemental function CAT(infinitePerspectiveLH_ZO_,MATRIX_TYPE_NAME)(fovy, aspect, near) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fovy, aspect, near
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND) :: rnge, left, right, bottom, top
    real(kind=SCALAR_TYPE_KIND), parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: half = CAT(0.5_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    rnge = tan(fovy * half) * near
    left = -rnge * aspect
    right = rnge * aspect
    bottom = -rnge
    top = rnge

    res%data = zero
    res%data(1,1) = (two * near) / (right - left)
    res%data(2,2) = (two * near) / (top - bottom)
    res%data(3,3) = one
    res%data(4,3) = one
    res%data(3,4) = - near
end function

elemental function CAT(infinitePerspectiveLH_NO_,MATRIX_TYPE_NAME)(fovy, aspect, near) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fovy, aspect, near
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND) :: rnge, left, right, bottom, top
    real(kind=SCALAR_TYPE_KIND), parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: half = CAT(0.5_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    rnge = tan(fovy * half) * near
    left = -rnge * aspect
    right = rnge * aspect
    bottom = -rnge
    top = rnge

    res%data = zero
    res%data(1,1) = (two * near) / (right - left)
    res%data(2,2) = (two * near) / (top - bottom)
    res%data(3,3) = one
    res%data(4,3) = one
    res%data(3,4) = - two * near
end function

elemental function CAT(infinitePerspectiveLH_,MATRIX_TYPE_NAME)(fovy, aspect, near) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fovy, aspect, near
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL & GLMFF_CLIP_CONTROL_ZO_BIT
    res = CAT(infinitePerspectiveLH_ZO_,MATRIX_TYPE_NAME)(fovy, aspect, near)
#else
    res = CAT(infinitePerspectiveLH_NO_,MATRIX_TYPE_NAME)(fovy, aspect, near)
#endif
end function

elemental function CAT(infinitePerspectiveRH_,MATRIX_TYPE_NAME)(fovy, aspect, near) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fovy, aspect, near
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL & GLMFF_CLIP_CONTROL_ZO_BIT
    res = CAT(infinitePerspectiveRH_ZO_,MATRIX_TYPE_NAME)(fovy, aspect, near)
#else
    res = CAT(infinitePerspectiveRH_NO_,MATRIX_TYPE_NAME)(fovy, aspect, near)
#endif
end function

elemental function CAT(infinitePerspective_,MATRIX_TYPE_NAME)(fovy, aspect, near) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fovy, aspect, near
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

#if GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_LH_ZO
    res = CAT(infinitePerspectiveLH_ZO_,MATRIX_TYPE_NAME)(fovy, aspect, near)
#elif GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_LH_NO
    res = CAT(infinitePerspectiveLH_NO_,MATRIX_TYPE_NAME)(fovy, aspect, near)
#elif GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_RH_ZO
    res = CAT(infinitePerspectiveRH_ZO_,MATRIX_TYPE_NAME)(fovy, aspect, near)
#elif GLMFF_CONFIG_CLIP_CONTROL == GLMFF_CLIP_CONTROL_RH_NO
    res = CAT(infinitePerspectiveRH_NO_,MATRIX_TYPE_NAME)(fovy, aspect, near)
#endif
end function

elemental function CAT(tweakedInfinitePerspective_eps_,MATRIX_TYPE_NAME)(fovy, aspect, near, eps) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fovy, aspect, near, eps
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    real(kind=SCALAR_TYPE_KIND) :: rnge, left, right, bottom, top
    real(kind=SCALAR_TYPE_KIND), parameter :: zero = CAT(0_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: half = CAT(0.5_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: one = CAT(1_,SCALAR_TYPE_KIND)
    real(kind=SCALAR_TYPE_KIND), parameter :: two = CAT(2_,SCALAR_TYPE_KIND)

    rnge = tan(fovy * half) * near
    left = -rnge * aspect
    right = rnge * aspect
    bottom = -rnge
    top = rnge

    res%data = zero
    res%data(1,1) = (two * near) / (right - left)
    res%data(2,2) = (two * near) / (top - bottom)
    res%data(3,3) = eps - one
    res%data(4,3) = - one
    res%data(3,4) = (eps - two) * near
end function

elemental function CAT(tweakedInfinitePerspective_,MATRIX_TYPE_NAME)(fovy, aspect, near) result(res)
    implicit none
    real(kind=SCALAR_TYPE_KIND), intent(in) :: fovy, aspect, near
    type(CAT(MATRIX_TYPE_NAME,4x4)) :: res

    res = CAT(tweakedInfinitePerspective_eps_,MATRIX_TYPE_NAME)(fovy, aspect, near, epsilon(near))
end function

#endif
