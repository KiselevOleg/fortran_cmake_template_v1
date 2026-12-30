!> @author Haart
!>
!> for solving system of linear algebraic equations
module linear_system
use system_exception___exception, only: exception_type, assignment(=), &
  EXCEPTION_KIND_TYPE_ERROR, EXCEPTION_KIND_TYPE_WARNING, EXCEPTION_KIND_TYPE_INFO, print_exception
use, intrinsic :: iso_fortran_env, only: sp => real32, dp => real64, qp => real128, &
  i1 => int8, i2 => int16, i4 => int32, i8 => int64
implicit none (type, external)
private
  character(len = *), parameter :: module_name = &
    "linear_algebra___linear_system"

  type, public :: linear_system_solver
  private
    real(dp) :: min_abs_A_det = 1.0e-4_dp
    real(dp) :: max_A_cond = 1.0e3_dp
    logical :: use_cond_check = .false.
    logical :: use_det_check = .true.
  contains
    procedure, public, pass(this) :: solve

    procedure, public, pass(this) :: get_min_abs_A_det
    procedure, public, pass(this) :: set_min_abs_A_det

    procedure, public, pass(this) :: get_max_A_cond
    procedure, public, pass(this) :: set_max_A_cond

    procedure, public, pass(this) :: get_use_cond_check
    procedure, public, pass(this) :: set_use_cond_check

    procedure, public, pass(this) :: get_use_det_check
    procedure, public, pass(this) :: set_use_det_check
  end type linear_system_solver

  interface
    !> Ax = b
    impure module subroutine solve(this, A, b, x, error)
    implicit none (type, external)
      class(linear_system_solver), intent(in) :: this
      complex(dp), intent(in) :: A(:, :)
      complex(dp), intent(in) :: b(:)
      complex(dp), intent(out) :: x(:)
      type(exception_type), intent(inout) :: error
    end subroutine solve

    !> If det A < this value then an exception will be thrown
    pure real(dp) module function get_min_abs_A_det(this) result(res)
    implicit none (type, external)
      class(linear_system_solver), intent(in) :: this
    end function get_min_abs_A_det
    pure module subroutine set_min_abs_A_det(this, value, error)
    implicit none (type, external)
      class(linear_system_solver), intent(inout) :: this
      !> new value for min acceptable det A. If det A < this value then an exception will be thrown
      real(dp), intent(in) :: value
      type(exception_type), intent(inout) :: error
    end subroutine set_min_abs_A_det

    !> If cond A > this value then an exception will be thrown
    pure real(dp) module function get_max_A_cond(this) result(res)
    implicit none (type, external)
      class(linear_system_solver), intent(in) :: this
    end function get_max_A_cond
    pure module subroutine set_max_A_cond(this, value, error)
    implicit none (type, external)
      class(linear_system_solver), intent(inout) :: this
      !> new value for max acceptable cond A.
      !> If cond A > this value then an exception will be thrown
      real(dp), intent(in) :: value
      type(exception_type), intent(inout) :: error
    end subroutine set_max_A_cond

    !> If true then cond value check is performed
    !> (consider it is heavy operation for more satisfy
    !> that can increase performance time several times)
    pure logical module function get_use_cond_check(this) result(res)
    implicit none (type, external)
      class(linear_system_solver), intent(in) :: this
    end function get_use_cond_check
    !> If true then cond value check is performed
    !> (consider it is heavy operation for more satisfy
    !> that can increase performance time several times)
    pure module subroutine set_use_cond_check(this, value, error)
    implicit none (type, external)
      class(linear_system_solver), intent(inout) :: this
      logical, intent(in) :: value
      type(exception_type), intent(inout) :: error
    end subroutine set_use_cond_check

    !> If true then det value check is performed
    pure logical module function get_use_det_check(this) result(res)
    implicit none (type, external)
      class(linear_system_solver), intent(in) :: this
    end function get_use_det_check
    !> If true then det value check is performed
    pure module subroutine set_use_det_check(this, value, error)
    implicit none (type, external)
      class(linear_system_solver), intent(inout) :: this
      logical, intent(in) :: value
      type(exception_type), intent(inout) :: error
    end subroutine set_use_det_check
  end interface
end module linear_system
