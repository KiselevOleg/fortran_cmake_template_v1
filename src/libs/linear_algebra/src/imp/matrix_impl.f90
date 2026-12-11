submodule (matrix) matrix_impl
use stdlib_linalg, only: trace_ => trace, mnorm_ => mnorm, det_ => det, &
  inverse_ => inv, preudo_inverse_ => pinv, &
  eigen_values_ => eigvals, eigen_values_ermit => eigvalsh, &
  eigen_values_and_vectors_ => eig, eigen_values_and_vectors_ermit_ => eigh
use system_exception___assert, only: error_assert, error_assert_not, &
  warning_assert, warning_assert_not, &
  equals
implicit none (type, external)

  contains

  module procedure trace
    character(len = *), parameter :: procedure_name = "trace"

    validation: block
      if (error%has_thrown()) return

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a matrix must be not empty", &
        condition = size(matrix, 1_i4) > 0_i4 &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a matrix must be square", &
        condition = size(matrix, 1_i4) == size(matrix, 2_i4) &
      )

      if (error%has_thrown()) return
    end block validation

    block
      res = trace_(matrix)
    end block
  end procedure trace

  module procedure norm_matrix
    character(len = *), parameter :: procedure_name = "norm_matrix"

    validation: block
      ! call error_assert( &
      !   location = module_name // "." // procedure_name, &
      !   message = "a matrix must be not empty", &
      !   condition = size(matrix, 1_i4) > 0_i4 &
      ! )
      ! call error_assert( &
      !   location = module_name // "." // procedure_name, &
      !   message = "a matrix must be square", &
      !   condition = size(matrix, 1_i4) == size(matrix, 2_i4) &
      ! )

      if (error%has_thrown()) return

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a matrix must be not empty", &
        condition = size(matrix, 1_i4) > 0_i4 &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a matrix must be not empty", &
        condition = size(matrix, 2_i4) > 0_i4 &
      )

      if (error%has_thrown()) return
    end block validation

    block
      select case (matrix_norm_type)
      case (matrix_norm_type_1)
        res = mnorm_(matrix, 1_i4)
      case (matrix_norm_type_2)
        res = mnorm_(matrix, 2_i4)
      case (matrix_norm_type_Frobenius)
        res = mnorm_(matrix, "Frobenius")
      case (matrix_norm_type_Infinity)
        res = mnorm_(matrix, "inf")
      case default
        call error%throw( &
          where = module_name // "." // procedure_name, &
          kind_type = EXCEPTION_KIND_TYPE_ERROR, &
          message = "incorrect matrix_norm_type" &
        )
        return
      end select
    end block
  end procedure norm_matrix

  module procedure cond
    character(len = *), parameter :: procedure_name = "cond"

    validation: block
      if (error%has_thrown()) return

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a matrix must be not empty", &
        condition = size(matrix, 1_i4) > 0_i4 &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a matrix must be square", &
        condition = size(matrix, 1_i4) == size(matrix, 2_i4) &
      )

      if (error%has_thrown()) return
    end block validation

    block
      complex(dp) :: matrix_inv(size(matrix, 1_i4), size(matrix, 1_i4))

      call inverse(matrix, matrix_inv, error)
      if (error%has_thrown()) then
        res = huge(1.0_dp)
        call error%clear()
        return
      end if

      select case (matrix_norm_type)
      case (matrix_norm_type_1)
        res = mnorm_(matrix, 1_i4) * mnorm_(matrix_inv, 1_i4)
      case (matrix_norm_type_2)
        res = mnorm_(matrix, 2_i4) * mnorm_(matrix_inv, 2_i4)
      case (matrix_norm_type_Frobenius)
        res = mnorm_(matrix, "Frobenius") * mnorm_(matrix_inv, "Frobenius")
      case (matrix_norm_type_Infinity)
        res = mnorm_(matrix, "inf") * mnorm_(matrix_inv, "inf")
      case default
        call error%throw( &
          where = module_name // "." // procedure_name, &
          kind_type = EXCEPTION_KIND_TYPE_ERROR, &
          message = "incorrect matrix_norm_type" &
        )
        return
      end select
    end block
  end procedure cond

  module procedure det
    character(len = *), parameter :: procedure_name = "det"

    validation: block
      if (error%has_thrown()) return

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a matrix must be not empty", &
        condition = size(matrix, 1_i4) > 0_i4 &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a matrix must be square", &
        condition = size(matrix, 1_i4) == size(matrix, 2_i4) &
      )

      if (error%has_thrown()) return
    end block validation

    block
      res = det_(matrix)
    end block
  end procedure det

  module procedure inverse
    character(len = *), parameter :: procedure_name = "inverse"

    validation: block
      if (error%has_thrown()) return

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a matrix must be not empty", &
        condition = size(matrix, 1_i4) > 0_i4 &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a matrix must be square", &
        condition = size(matrix, 1_i4) == size(matrix, 2_i4) &
      )

      ! call error%throw_if_not ( &
      !   where = module_name // "." // procedure_name, &
      !   kind_type = EXCEPTION_KIND_TYPE_ERROR, &
      !   message = "a result matrix must be the same shape as the inner matrix", &
      !   condition = maxval(abs(shape(matrix) - shape(res))) == 0_i4 &
      ! )

      if (error%has_thrown()) return
    end block validation

    block
      res = inverse_(matrix)
    end block
  end procedure inverse

  module procedure pseudo_inverse_moor_penrose_matrix
    character(len = *), parameter :: procedure_name = "pseudo_inverse_moor_penrose_matrix"

    validation: block
      if (error%has_thrown()) return

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a matrix must be not empty", &
        condition = size(matrix, 1_i4) > 0_i4 &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a matrix must be not empty", &
        condition = size(matrix, 2_i4) > 0_i4 &
      )
      ! call error%throw_if_not ( &
      !   where = module_name // "." // procedure_name, &
      !   kind_type = EXCEPTION_KIND_TYPE_ERROR, &
      !   message = "incorrect res shape", &
      !   condition = size(matrix, 1_i4) - size(res, 2_i4) == 0_i4 &
      ! )
      ! call error%throw_if_not ( &
      !   where = module_name // "." // procedure_name, &
      !   kind_type = EXCEPTION_KIND_TYPE_ERROR, &
      !   message = "incorrect res shape", &
      !   condition = size(matrix, 2_i4) - size(res, 1_i4) == 0_i4 &
      ! )

      if (error%has_thrown()) return
    end block validation

    block
      res = preudo_inverse_(matrix)
    end block
  end procedure pseudo_inverse_moor_penrose_matrix

  module procedure eigen_numbers
  use linear_algebra___matrix_base, only: eye, diag, &
    is_square, is_symmetric, is_hermitian, is_diagonal, is_skew_symmetric

    character(len = *), parameter :: procedure_name = "eigen_numbers"

    validation: block
      if (error%has_thrown()) return

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a matrix must be not empty", &
        condition = size(matrix, 1_i4) > 0_i4 &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a matrix must be square", &
        condition = size(matrix, 1_i4) == size(matrix, 2_i4) &
      )
      ! call error%throw_if_not ( &
      !   where = module_name // "." // procedure_name, &
      !   kind_type = EXCEPTION_KIND_TYPE_ERROR, &
      !   message = "values has incorrect size", &
      !   condition = size(values, 1_i4) == size(matrix, 1_i4) &
      ! )

      if (matrix_type == matrix_type_hermitian) call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "the matrix is not hermitian as its type has been declared", &
        condition = is_hermitian(matrix) &
      )

      if (error%has_thrown()) return
    end block validation

    block
      select case (matrix_type)
      case (matrix_type_common)
        values = eigen_values_(matrix)
      case (matrix_type_hermitian)
        block
          real(dp), allocatable :: values_(:)
          values_ = eigen_values_ermit(matrix)
          values = cmplx(values_, 0.0_dp, dp)
          deallocate(values_)
        end block
      case default
        call error%throw( &
          where = module_name // "." // procedure_name, &
          kind_type = EXCEPTION_KIND_TYPE_ERROR, &
          message = "incorrect matrix_type" &
        )
        return
      end select
    end block
  end procedure eigen_numbers

  module procedure eigen_numbers_and_vectors
  use linear_algebra___matrix_base, only: eye, diag, &
    is_square, is_symmetric, is_hermitian, is_diagonal, is_skew_symmetric
    character(len = *), parameter :: procedure_name = "eigen_numbers_and_vectors"

    validation: block
      if (error%has_thrown()) return

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a matrix must be not empty", &
        condition = size(matrix, 1_i4) > 0_i4 &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a matrix must be square", &
        condition = size(matrix, 1_i4) == size(matrix, 2_i4) &
      )
      ! call error%throw_if_not ( &
      !   where = module_name // "." // procedure_name, &
      !   kind_type = EXCEPTION_KIND_TYPE_ERROR, &
      !   message = "values has incorrect size", &
      !   condition = size(values, 1_i4) == size(matrix, 1_i4) &
      ! )
      ! call error%throw_if_not ( &
      !   where = module_name // "." // procedure_name, &
      !   kind_type = EXCEPTION_KIND_TYPE_ERROR, &
      !   message = "vectors has incorrect size", &
      !   condition = size(vectors, 1_i4) == size(matrix, 1_i4) &
      ! )
      ! call error%throw_if_not ( &
      !   where = module_name // "." // procedure_name, &
      !   kind_type = EXCEPTION_KIND_TYPE_ERROR, &
      !   message = "vectors has incorrect size", &
      !   condition = size(vectors, 2_i4) == size(matrix, 1_i4) &
      ! )

      if (matrix_type == matrix_type_hermitian) call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "the matrix is not hermitian as its type has been declared", &
        condition = is_hermitian(matrix) &
      )

      if (error%has_thrown()) return
    end block validation

    block
      select case (matrix_type)
      case (matrix_type_common)
        call eigen_values_and_vectors_(matrix, values, right = vectors)
      case (matrix_type_hermitian)
        block
          real(dp), allocatable :: values_(:)
          allocate(values_(size(values, 1_i4)))
          call eigen_values_and_vectors_ermit_(matrix, values_, vectors = vectors)
          values = values_
          deallocate(values_)
        end block
      case default
        call error%throw( &
          where = module_name // "." // procedure_name, &
          kind_type = EXCEPTION_KIND_TYPE_ERROR, &
          message = "incorrect matrix_type" &
        )
        return
      end select

      vectors = transpose(vectors)
    end block
  end procedure eigen_numbers_and_vectors

end submodule matrix_impl
