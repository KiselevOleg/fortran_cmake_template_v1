!> @author Haart
!>
!> for standard algorithms for matrixes
module vector
use system_exception___exception, only: exception_type, assignment(=), &
  EXCEPTION_KIND_TYPE_ERROR, EXCEPTION_KIND_TYPE_WARNING, EXCEPTION_KIND_TYPE_INFO, print_exception
use, intrinsic :: iso_fortran_env, only: sp => real32, dp => real64, qp => real128, &
  i1 => int8, i2 => int16, i4 => int32, i8 => int64
implicit none (type, external)
private
  character(len = *), parameter :: module_name = &
    "linear_algebra___vector"

  public :: cross_product, scalar_product, norm_vector

  !> ||v||_1 = sum_i(|v_i|)
  integer(i4), parameter, public :: vector_norm_type_1 = 1_i4 ! nrm = norm(a, 1)
  !> ||v||_2 = sqrt(sum_i(|v_i|^2))
  integer(i4), parameter, public :: vector_norm_type_2 = 2_i4 ! nrm = norm(a, 2)
  !> ||v||_p = (sum_i(|v_i|^p))^{1/p}
  integer(i4), parameter, public :: vector_norm_type_p = 3_i4 ! nrm = norm(A, p)
  !> ||v||_inf = max_i (|v_i|)
  integer(i4), parameter, public :: vector_norm_type_Infinity = 4_i4 ! nrm = norm(a, 'inf')

  interface
    !> calculate cross production for vectors
    impure module subroutine cross_product(vector_a, vector_b, res, error)
    implicit none (type, external)
      complex(dp), intent(in) :: vector_a(3_i4)
      complex(dp), intent(in) :: vector_b(size(vector_a))
      complex(dp), intent(out) :: res(size(vector_a))
      type(exception_type), intent(inout) :: error
    end subroutine cross_product
    !> calculate Physics / engineering convention dot production for vectors
    impure module subroutine scalar_product(vector_a, vector_b, res, error)
    implicit none (type, external)
      complex(dp), intent(in) :: vector_a(:)
      complex(dp), intent(in) :: vector_b(size(vector_a))
      complex(dp), intent(out) :: res
      type(exception_type), intent(inout) :: error
    end subroutine scalar_product

    !> calculate vector norm
    impure module subroutine norm_vector(vector, vector_norm_type, res, error, p)
    implicit none (type, external)
      complex(dp), intent(in) :: vector(:)
      !> enum (see public contrants in this module)
      integer(i4), intent(in) :: vector_norm_type
      real(dp), intent(out) :: res
      type(exception_type), intent(inout) :: error
      !> parameter for vector_norm_type_p
      integer(i4), optional, intent(in) :: p
    end subroutine norm_vector
  end interface
end module vector
