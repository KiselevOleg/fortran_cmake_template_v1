!> @author Haart
!>
!> for standard algorithms for matrixes
module matrix
use system_exception___exception, only: exception_type, assignment(=), &
  EXCEPTION_KIND_TYPE_ERROR, EXCEPTION_KIND_TYPE_WARNING, EXCEPTION_KIND_TYPE_INFO, print_exception
use, intrinsic :: iso_fortran_env, only: sp => real32, dp => real64, qp => real128, &
  i1 => int8, i2 => int16, i4 => int32, i8 => int64
implicit none (type, external)
private
  character(len = *), parameter :: module_name = &
    "linear_algebra___matrix"

  public :: trace, norm_matrix, cond, det, inverse, &
    pseudo_inverse_moor_penrose_matrix, eigen_numbers, eigen_numbers_and_vectors

  !> ||A||_1 = max_j sum_i(|a_ij|)
  integer(i4), parameter, public :: matrix_norm_type_1 = 1_i4 ! nrm = mnorm(A, 1)
  !> ||A||_2 = max_{x/=0} ||Ax||_2 / ||x||_2
  !>
  !> ||A||_2 = sqrt(lambda_max(A^* A)), lambda - an eigen vector
  integer(i4), parameter, public :: matrix_norm_type_2 = 2_i4 ! nrm = mnorm(A, 2)
  !> ||A||_For = sqrt(sum_i sum_j |a_ij| ^ 2)
  integer(i4), parameter, public :: matrix_norm_type_Frobenius = 3_i4 ! nrm = mnorm(A, 'Frobenius')
  !> ||A||_inf = max_i sum_j(|a_ij|)
  integer(i4), parameter, public :: matrix_norm_type_Infinity = 4_i4 ! nrm = mnorm(A, 'inf')


  integer(i4), parameter, public :: matrix_type_common = 1_i4
  integer(i4), parameter, public :: matrix_type_hermitian = 2_i4 ! ~ symmetric

  interface
    !> calculate a trace of a square matrix
    impure module subroutine trace(matrix, res, error)
    implicit none (type, external)
      complex(dp), intent(in) :: matrix(:, :)
      complex(dp), intent(out) :: res
      type(exception_type), intent(inout) :: error
    end subroutine trace

    !> calculate a norm of a matrix
    impure module subroutine norm_matrix(matrix, res, matrix_norm_type, error)
    implicit none (type, external)
      complex(dp), intent(in) :: matrix(:, :)
      real(dp), intent(out) :: res
      !> enum (see public contrants in this module)
      integer(i4), intent(in) :: matrix_norm_type
      type(exception_type), intent(inout) :: error
    end subroutine norm_matrix
    !> calculate a condition number of a matrix
    !>
    !> cond(A) = ||A|| * ||A^{-1}||
    impure module subroutine cond(matrix, res, matrix_norm_type, error)
    implicit none (type, external)
      complex(dp), intent(in) :: matrix(:, :)
      real(dp), intent(out) :: res
      !> enum (see public contrants in this module)
      integer(i4), intent(in) :: matrix_norm_type
      type(exception_type), intent(inout) :: error
    end subroutine cond
    !> calculate matrix determinant
    impure module subroutine det(matrix, res, error)
    implicit none (type, external)
      complex(dp), intent(in) :: matrix(:, :)
      complex(dp), intent(out) :: res
      type(exception_type), intent(inout) :: error
    end subroutine det

    !> get an inverse matrix for a given square matrix
    impure module subroutine inverse(matrix, res, error)
    implicit none (type, external)
      complex(dp), intent(in) :: matrix(:, :)
      complex(dp), intent(out) :: res(size(matrix, 1_i4), size(matrix, 1_i4))
      type(exception_type), intent(inout) :: error
    end subroutine inverse
    !> get pseudo inverse moor penrose matrix for a common size matrix
    impure module subroutine pseudo_inverse_moor_penrose_matrix(matrix, res, error)
    implicit none (type, external)
      complex(dp), intent(in) :: matrix(:, :)
      complex(dp), intent(out) :: res(size(matrix, 2_i4), size(matrix, 1_i4))
      type(exception_type), intent(inout) :: error
    end subroutine pseudo_inverse_moor_penrose_matrix

    !> get eigen numbers for a given square matrix
    impure module subroutine eigen_numbers(matrix, values, matrix_type, error)
    implicit none (type, external)
      complex(dp), intent(in) :: matrix(:, :)
      complex(dp), intent(out) :: values(size(matrix, 1_i4))
      type(exception_type), intent(inout) :: error
      !> enum (see public contrants in this module)
      !>
      !> common as default
      integer(i4), optional, intent(in) :: matrix_type
    end subroutine eigen_numbers
    !> get eigen numbers and corresponding eigen vectors for a given square matrix
    impure module subroutine eigen_numbers_and_vectors(matrix, values, vectors, matrix_type, error)
    implicit none (type, external)
      complex(dp), intent(inout) :: matrix(:, :)
      complex(dp), intent(out) :: values(size(matrix, 1_i4))
      !> vector(i, j) - j-th component of i-th vector (vector that coresponds values(i))
      complex(dp), intent(out) :: vectors(size(matrix, 1_i4), size(matrix, 2_i4))
      !> enum (see public contrants in this module)
      !>
      !> common as default
      integer(i4), optional, intent(in) :: matrix_type
      type(exception_type), intent(inout) :: error
    end subroutine eigen_numbers_and_vectors
  end interface
end module matrix
