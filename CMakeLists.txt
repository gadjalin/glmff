CMAKE_MINIMUM_REQUIRED(VERSION 3.20 FATAL_ERROR)

# --- Project configuration
SET(GLMFF_SRC_DIR "${CMAKE_CURRENT_SOURCE_DIR}/src")

PROJECT(GLMFF
    VERSION 0.1.0
    DESCRIPTION "OpenGL Mathematics For Fortran"
    HOMEPAGE_URL https://github.com/gadjalin/glmff.git
    LANGUAGES C Fortran
)

SET_PROPERTY(GLOBAL PROPERTY USE_FOLDER ON)
SET(CMAKE_EXPORT_COMPILE_COMMANDS ON)

OPTION(GLMFF_FORCE_LEFT_HANDED "Use a left-handed coordinate system by default" OFF)
OPTION(GLMFF_FORCE_DEPTH_ZERO_TO_ONE "Use a [0, 1] clip space depth range by default" OFF)

IF(CMAKE_INTERPROCEDURAL_OPTIMIZATION)
    INCLUDE(CheckIPOSupported)
    CHECK_IPO_SUPPORTED(RESULT GLMFF_IPO_SUPPORTED OUTPUT GLMFF_IPO_OUTPUT LANGUAGES Fortran)
    IF(NOT GLMFF_IPO_SUPPORTED)
        MESSAGE(WARNING "Interprocedural optimisation is not supported: ${GLMFF_IPO_OUTPUT}")
    ENDIF()
ENDIF()

IF(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
    # Language Standard
    ADD_COMPILE_OPTIONS("$<$<COMPILE_LANGUAGE:Fortran>:-std=f2008>")
    # Debug
    ADD_COMPILE_OPTIONS("$<$<AND:$<COMPILE_LANGUAGE:Fortran>,$<CONFIG:Debug>>:-fbacktrace>")
    ADD_COMPILE_OPTIONS("$<$<COMPILE_LANGUAGE:Fortran>:-Wall;-Wextra;-Wimplicit-interface;-Wimplicit-procedure>")
    ADD_COMPILE_OPTIONS("$<$<COMPILE_LANGUAGE:Fortran>:-Wno-intrinsics-std;-Wno-compare-reals>")
    #ADD_COMPILE_OPTIONS("-save-temps")
    # Optimisation
    ADD_COMPILE_OPTIONS("$<$<AND:$<COMPILE_LANGUAGE:Fortran>,$<CONFIG:Debug>>:-fcheck=all;-Og;-g>")
    ADD_COMPILE_OPTIONS("$<$<AND:$<COMPILE_LANGUAGE:Fortran>,$<CONFIG:Release>>:-O3>")
    # Enforce no implicit typing
    ADD_COMPILE_OPTIONS("$<$<COMPILE_LANGUAGE:Fortran>:-fimplicit-none>")
ELSEIF(CMAKE_Fortran_COMPILER_ID STREQUAL "Intel" OR CMAKE_Fortran_COMPILER_ID STREQUAL "IntelLLVM")
    # Language Standard
    ADD_COMPILE_OPTIONS("$<$<COMPILE_LANGUAGE:Fortran>:-stand;f2008>")
    # Debug
    ADD_COMPILE_OPTIONS("$<$<AND:$<COMPILE_LANGUAGE:Fortran>,$<CONFIG:Debug>>:-traceback>")
    ADD_COMPILE_OPTIONS("$<$<COMPILE_LANGUAGE:Fortran>:-warn;all>")
    # Optimisation
    ADD_COMPILE_OPTIONS("$<$<AND:$<COMPILE_LANGUAGE:Fortran>,$<CONFIG:Debug>>:-check;all;-debug;all;-g>")
    ADD_COMPILE_OPTIONS("$<$<AND:$<COMPILE_LANGUAGE:Fortran>,$<CONFIG:Release>>:-O3;-vec>")
ELSE()
    MESSAGE(WARNING
        "Unsupported Fortran compiler: ${CMAKE_Fortran_COMPILER_ID}."
        "Please use \"-DCMAKE_Fortran_FLAGS=...\" in the meantime and report the issue to the project maintainer."
    )
ENDIF()

ADD_SUBDIRECTORY(${GLMFF_SRC_DIR})

