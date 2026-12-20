# glmff

OpenGL Mathematics For Fortran (GLMFF).

---

This is a Fortran adaptation of the [glm](https://github.com/g-truc/glm)
library.

It contains most of the core features and works the same way as the
well-known [glm](https://github.com/g-truc/glm) C++ library.

You only need to use the `glmff` module to access all the core functionalities:
```fortran
program glmff_example
    use glmff

    implicit none
    type(mat4) :: mat, proj
    type(vec3) :: pos

    mat = mat4(1.0) ! Identity matrix
    pos = vec3(0.5, 1.0, 0.0)
    mat = translate(mat, pos) ! Build a translation matrix
    proj = perspective(radians(60.0), 0.25, 0.1, 100.0) ! Build a projection matrix
    ! ...
end program
```

Extensions have not been implemented yet.

It must be noted that the Fortran data types are not as fancy as the C++
ones. Instead of using unions and individual variables for each components (x,
y, z / r, g, b, ...), the components of matrix and vector types are stored in arrays.
This is both because Fortran does not have any real `union` equivalent, and
because Fortran inherently takes advantage of array structures to optimise
calculations.
Setting/accessing the components of a vector, for example, looks a little raw:
```fortran
my_vec%data(1) = ... ! Set the X component
my_vec%data(2) = ... ! Set the Y component
my_vec%data = ... ! Set all components at once
```

But that's what gives Fortran its charm.
The `data` component can then be passed directly to OpenGL functions.

Quaternions components are stored as a scalar part `w` and a vector part `v(3)`, in that
order (w, x, y, z), and are constructed as `quat(w, x, y, z)`.
Note that glm stores them as (x, y, z, w) by default.
Use `to_vec4(q)` to get a `vec4` in (x, y, z, w) order, e.g. to pass a quaternion to a shader.

## Compilation

Unfortunately, Fortran is not an ABI-compatible language. This means that a precompiled binary
of the library is not guaranteed to work unless it is used in the same
environment with the same compiler.
For this reason, glmff is not built as a standalone library. It is a CMake
`OBJECT` library, compiled together with the project that uses it, with the
same compiler and options.

This only requires
 - A Fortran compiler supporting the Fortran 2008 standard (GNU or Intel are most common)
 - CMake

Add glmff as a dependency in your CMake script:
```cmake
ADD_SUBDIRECTORY(path_to_glmff)
...
TARGET_LINK_LIBRARIES(my_target PRIVATE glmff)
```

The object files of glmff are linked directly into `my_target`, so only link
glmff to the final executable (or a single library).
Linking it to several targets that end up in the same executable will result in duplicate symbols.

### Clip space

By default, `perspective`, `ortho`, `frustum`, `lookAt`, ... use OpenGL's
conventions: right-handed coordinates and a [-1, 1] depth range.
These defaults can be changed before adding glmff:
```cmake
SET(GLMFF_FORCE_LEFT_HANDED ON)
SET(GLMFF_FORCE_DEPTH_ZERO_TO_ONE ON) # e.g. Vulkan, or glClipControl
ADD_SUBDIRECTORY(path_to_glmff)
```
The explicit variants (`perspectiveRH_NO`, `orthoLH_ZO`, ...) are always available.

### Performance

Many procedures of glmff are small, and calling them costs more than the
calculations they do.
To fix this, let the compiler inline them by enabling interprocedural
optimisation (link-time optimisation):
```cmake
SET(CMAKE_INTERPROCEDURAL_OPTIMIZATION ON)
ADD_SUBDIRECTORY(path_to_glmff)
```
together with an optimised build (e.g. `-DCMAKE_BUILD_TYPE=Release`).
This makes common vector and matrix operations several times faster (sometimes even slightly faster than C++ glm).
Larger procedures such as `rotate` may still not be inlined.
Compiling with a higher limit (e.g. `--param=max-inline-insns-auto=200` on GCC) can make these calls faster as well.

## Fortran Multimedia Application Environment (FORMULAE)

 - GLFW bindings: [glf90w](https://github.com/gadjalin/glf90w)
 - OpenGL bindings: [glad-fortran](https://github.com/gadjalin/glad-fortran)
 - OpenGL Mathematics: [glmff](https://github.com/gadjalin/glmff)

## License

See [LICENSE](/LICENSE).

