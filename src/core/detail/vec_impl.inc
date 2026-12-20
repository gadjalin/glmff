#undef VECTOR_TYPE_ID
#undef SCALAR_CONVERT
#undef SCALAR_TYPE_FULL
#undef SCALAR_TYPE_BIT_SIZE
#undef VECTOR_TYPE_NAME
#undef VECTOR_TYPE_FULL
#define SCALAR_TYPE_FULL logical
#define VECTOR_TYPE_NAME bvec
#define VECTOR_TYPE_FULL CAT(VECTOR_TYPE_NAME,VECTOR_TYPE_SIZE)
#define VECTOR_TYPE_ID 0
#include "vec_conversion.inc"
#include "bvec_comparison.inc"
#include "bvec_common.inc"
#include "vec_vector_constructors.inc"

#undef VECTOR_TYPE_ID
#undef SCALAR_CONVERT
#undef SCALAR_TYPE_FULL
#undef SCALAR_TYPE_KIND
#undef SCALAR_TYPE_BIT_SIZE
#undef VECTOR_TYPE_NAME
#undef VECTOR_TYPE_FULL
#define SCALAR_TYPE_FULL integer(kind=int32)
#define SCALAR_TYPE_KIND int32
#define SCALAR_TYPE_BIT_SIZE 32
#define VECTOR_TYPE_NAME ivec
#define VECTOR_TYPE_FULL CAT(VECTOR_TYPE_NAME,VECTOR_TYPE_SIZE)
#define VECTOR_TYPE_ID 1
#define SCALAR_CONVERT int
#include "vec_conversion.inc"
#include "vec_arithmetic.inc"
#include "vec_comparison.inc"
#include "vec_common.inc"
#include "vec_vector_constructors.inc"

#undef VECTOR_TYPE_ID
#undef SCALAR_CONVERT
#undef SCALAR_TYPE_FULL
#undef SCALAR_TYPE_KIND
#undef SCALAR_TYPE_BIT_SIZE
#undef VECTOR_TYPE_NAME
#undef VECTOR_TYPE_FULL
#define SCALAR_TYPE_FULL real(kind=real32)
#define SCALAR_TYPE_KIND real32
#define SCALAR_TYPE_BIT_SIZE 32
#define VECTOR_TYPE_NAME vec
#define VECTOR_TYPE_FULL CAT(VECTOR_TYPE_NAME,VECTOR_TYPE_SIZE)
#define VECTOR_TYPE_ID 2
#define SCALAR_CONVERT real
#include "vec_conversion.inc"
#include "vec_arithmetic.inc"
#include "vec_comparison.inc"
#include "vec_common.inc"
#include "fvec_arithmetic.inc"
#include "fvec_common.inc"
#include "fvec_geometric.inc"
#include "fvec_trigonometric.inc"
#include "fvec_reciprocal.inc"
#include "vec_vector_constructors.inc"

#undef VECTOR_TYPE_ID
#undef SCALAR_CONVERT
#undef SCALAR_TYPE_FULL
#undef SCALAR_TYPE_KIND
#undef SCALAR_TYPE_BIT_SIZE
#undef VECTOR_TYPE_NAME
#undef VECTOR_TYPE_FULL
#define SCALAR_TYPE_FULL real(kind=real64)
#define SCALAR_TYPE_KIND real64
#define SCALAR_TYPE_BIT_SIZE 64
#define VECTOR_TYPE_NAME dvec
#define VECTOR_TYPE_FULL CAT(VECTOR_TYPE_NAME,VECTOR_TYPE_SIZE)
#define VECTOR_TYPE_ID 3
#define SCALAR_CONVERT real
#include "vec_conversion.inc"
#include "vec_arithmetic.inc"
#include "vec_comparison.inc"
#include "vec_common.inc"
#include "fvec_arithmetic.inc"
#include "fvec_common.inc"
#include "fvec_geometric.inc"
#include "fvec_trigonometric.inc"
#include "fvec_reciprocal.inc"
#include "vec_vector_constructors.inc"
