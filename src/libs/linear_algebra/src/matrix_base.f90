!> @author Haart
!>
!> for creating and checking simple matrixes
module matrix_base
use system_exception___exception, only: exception_type, assignment(=), &
  EXCEPTION_KIND_TYPE_ERROR, EXCEPTION_KIND_TYPE_WARNING, EXCEPTION_KIND_TYPE_INFO, print_exception
use, intrinsic :: iso_fortran_env, only: sp => real32, dp => real64, qp => real128, &
  i1 => int8, i2 => int16, i4 => int32, i8 => int64
implicit none (type, external)
private
  character(len = *), parameter :: module_name = &
    "linear_algebra___matrix_base"

  public :: eye, diag
  public :: is_square, is_symmetric, is_hermitian, is_diagonal, is_skew_symmetric

  interface
    !> create an identity matrix
    pure module subroutine eye(n, res, error)
    implicit none (type, external)
      integer(i4), intent(in) :: n
      complex(dp), intent(out) :: res(n, n)
      type(exception_type), intent(inout) :: error
    end subroutine eye
    !> create a matrix with aii = di and aij = 0 if i /= j
    pure module subroutine diag(d, res, error)
    implicit none (type, external)
      complex(dp), intent(in) :: d(:)
      complex(dp), intent(out) :: res(size(d), size(d))
      type(exception_type), intent(inout) :: error
    end subroutine diag

    pure logical module function is_square(a) result(res)
    implicit none (type, external)
      complex(dp), intent(in) :: a(:, :)
    end function is_square
    pure logical module function is_symmetric(a) result(res)
    implicit none (type, external)
      complex(dp), intent(in) :: a(:, :)
    end function is_symmetric
    pure logical module function is_hermitian(a) result(res)
    implicit none (type, external)
      complex(dp), intent(in) :: a(:, :)
    end function is_hermitian
    pure logical module function is_diagonal(a) result(res)
    implicit none (type, external)
      complex(dp), intent(in) :: a(:, :)
    end function is_diagonal
    pure logical module function is_skew_symmetric(a) result(res)
    implicit none (type, external)
      complex(dp), intent(in) :: a(:, :)
    end function is_skew_symmetric
  end interface
end module matrix_base
