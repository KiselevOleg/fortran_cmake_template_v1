# ==========================================================
# MAIN EXECUTABLE
# ==========================================================

add_executable(main
  main.f90
)
set_target_properties(main PROPERTIES
  Fortran_MODULE_DIRECTORY ${CMAKE_BINARY_DIR}/include/main
)

target_link_libraries(main PRIVATE system)
target_link_libraries(main
  PUBLIC
    flags_features
  PRIVATE
    flags_warnings
    flags_build_type
)

set_target_properties(main PROPERTIES
  RUNTIME_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}
)
