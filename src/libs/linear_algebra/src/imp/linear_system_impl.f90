submodule (linear_system) linear_system_impl
use stdlib_linalg, only: solve_ => solve
use system_exception___assert, only: error_assert, error_assert_not, &
  warning_assert, warning_assert_not, &
  equals
implicit none (type, external)

  contains

  module procedure solve
  use linear_algebra___matrix, only: trace, norm_matrix, det, inverse, &
    pseudo_inverse_moor_penrose_matrix, eigen_numbers, eigen_numbers_and_vectors, &

    matrix_norm_type_1, matrix_norm_type_2, matrix_norm_type_Frobenius, matrix_norm_type_Infinity, &

    matrix_type_common, matrix_type_hermitian

    character(len = *), parameter :: procedure_name = "solve"

    validation: block
      if (error%has_thrown()) return

      block
        complex(dp) :: d

        call det(A, d, error)

        call error%throw_if_not ( &
          where = module_name // "." // procedure_name, &
          kind_type = EXCEPTION_KIND_TYPE_ERROR, &
          message = "det A /aprox 0", &
          condition = abs(d) >= this%min_abs_A_det &
        )
      end block
    end block validation

    block
      x = solve_(A, b)
    end block
  end procedure solve

  module procedure get_min_abs_A_det
    character(len = *), parameter :: procedure_name = "get_min_abs_A_det"

    ! validation: block
    !   if (error%has_thrown()) return
    ! end block validation

    block
      res = this%min_abs_A_det
    end block
  end procedure get_min_abs_A_det
  module procedure set_min_abs_A_det
    character(len = *), parameter :: procedure_name = "set_min_abs_A_det"

    validation: block
      if (error%has_thrown()) return

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "min_abs_A_det must be > 0", &
        condition = value > 0.0_dp &
      )

      if (error%has_thrown()) return
    end block validation

    block
      this%min_abs_A_det = value
    end block
  end procedure set_min_abs_A_det
end submodule linear_system_impl
