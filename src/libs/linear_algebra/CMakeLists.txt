# ==========================================================
# LINEAR ALGEBRA
# ==========================================================

set(LIBRARY_NAME "linear_algebra")

set(SRC_FILES
  src/matrix_base.f90
  src/imp/matrix_base_impl.f90
  src/matrix.f90
  src/imp/matrix_impl.f90
  src/vector.f90
  src/imp/vector_impl.f90
  src/linear_system.f90
  src/imp/linear_system_impl.f90
)

include(../../../cmake/for_libraries/generate_library_with_namespace.cmake)

target_link_libraries(${LIBRARY_NAME} PRIVATE system)
target_link_libraries(${LIBRARY_NAME} PRIVATE fortran-stdlib)


if (ENABLE_TESTS)
  add_subdirectory(tests)
endif ()
