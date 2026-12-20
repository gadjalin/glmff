#if SOURCE_TYPE_SIZE >= VECTOR_TYPE_SIZE && (SOURCE_TYPE_SIZE != VECTOR_TYPE_SIZE || SOURCE_TYPE_ID != VECTOR_TYPE_ID)
#undef SOURCE_TYPE_FULL
#define SOURCE_TYPE_FULL CAT(SOURCE_TYPE_NAME,SOURCE_TYPE_SIZE)
#ifndef GLMFF_IMPLEMENTATION
    interface VECTOR_TYPE_FULL
        module procedure CAT3(VECTOR_TYPE_FULL,_from_,SOURCE_TYPE_FULL)
    end interface VECTOR_TYPE_FULL
#else

elemental function CAT3(VECTOR_TYPE_FULL,_from_,SOURCE_TYPE_FULL)(v) result(vec)
    implicit none
    type(SOURCE_TYPE_FULL), intent(in) :: v
    type(VECTOR_TYPE_FULL) :: vec

#if VECTOR_TYPE_ID == 0 && SOURCE_TYPE_ID == 0
    vec%data = v%data(1:VECTOR_TYPE_SIZE)
#elif VECTOR_TYPE_ID == 0
    vec%data = v%data(1:VECTOR_TYPE_SIZE) /= 0
#elif SOURCE_TYPE_ID == 0
    vec%data = merge(SCALAR_CONVERT(1, kind=SCALAR_TYPE_KIND), SCALAR_CONVERT(0, kind=SCALAR_TYPE_KIND), &
                     v%data(1:VECTOR_TYPE_SIZE))
#else
    vec%data = SCALAR_CONVERT(v%data(1:VECTOR_TYPE_SIZE), kind=SCALAR_TYPE_KIND)
#endif
end function

#endif
#endif
