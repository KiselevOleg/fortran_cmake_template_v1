# ==========================================================
# TESTS
# ==========================================================

add_pfunit_ctest(matrix_base
  TEST_SOURCES matrix_base_test.pf
  LINK_LIBRARIES
    ${LIBRARY_NAME} system
)
add_pfunit_ctest(matrix
  TEST_SOURCES matrix_test.pf
  LINK_LIBRARIES
    ${LIBRARY_NAME} system
)
add_pfunit_ctest(vector
  TEST_SOURCES vector_test.pf
  LINK_LIBRARIES
    ${LIBRARY_NAME} system
)
add_pfunit_ctest(solve_linear_system
  TEST_SOURCES linear_system_test.pf
  LINK_LIBRARIES
    ${LIBRARY_NAME} system
)
