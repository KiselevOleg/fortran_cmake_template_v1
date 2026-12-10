submodule (matrix_base) matrix_base_impl
use stdlib_linalg, only: eye_ => eye, diag_ => diag, &
  is_square_ => is_square, is_symmetric_ => is_symmetric, is_hermitian_ => is_hermitian, &
  is_diagonal_ => is_diagonal, is_skew_symmetric_ => is_skew_symmetric
use system_exception___assert, only: error_assert, error_assert_not, &
  warning_assert, warning_assert_not, &
  equals
implicit none (type, external)

  contains

  module procedure eye
    character(len = *), parameter :: procedure_name = "eye"

    validation: block
      if (error%has_thrown()) return

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "n must be not negative", &
        condition = n >= 0_i4 &
      )

      if (error%has_thrown()) return
    end block validation


    ! block
    !   if (.not. allocated(res)) then
    !     allocate(res(n, n))
    !   else if (.not. all(shape(res) /= [n, n])) then
    !     deallocate(res)
    !     allocate(res(n, n))
    !   end if
    ! end block
    block
      integer(i4) :: i

      res = (0.0_dp, 0.0_dp)
      do i = 1_i4, n
        res(i, i) = 1.0_dp
      end do
    end block
  end procedure eye
  module procedure diag
    character(len = *), parameter :: procedure_name = "diag"

    validation: block
      if (error%has_thrown()) return
    end block validation

    ! block
    !   if (.not. allocated(res)) then
    !     allocate(res(size(d), size(d)))
    !   else if (.not. all(shape(res) /= [size(d), size(d)])) then
    !     deallocate(res)
    !     allocate(res(size(d), size(d)))
    !   end if
    ! end block

    block
      integer(i4) :: i

      res = (0.0_dp, 0.0_dp)
      do i = 1_i4, size(d)
        res(i, i) = d(i)
      end do
    end block
  end procedure diag

  module procedure is_square
    ! validation: block
    !   if (error%has_thrown()) return
    ! end block validation

    block
      res = is_square_(a)
    end block
  end procedure is_square
  module procedure is_symmetric
    ! validation: block
    !   if (error%has_thrown()) return
    ! end block validation

    block
      res = is_symmetric_(a)
    end block
  end procedure is_symmetric
  module procedure is_hermitian
    ! validation: block
    !   if (error%has_thrown()) return
    ! end block validation

    block
      res = is_hermitian_(a)
    end block
  end procedure is_hermitian
  module procedure is_diagonal
    ! validation: block
    !   if (error%has_thrown()) return
    ! end block validation

    block
      res = is_diagonal_(a)
    end block
  end procedure is_diagonal
  module procedure is_skew_symmetric
    ! validation: block
    !   if (error%has_thrown()) return
    ! end block validation

    block
      res = is_skew_symmetric_(a)
    end block
  end procedure is_skew_symmetric
end submodule matrix_base_impl
