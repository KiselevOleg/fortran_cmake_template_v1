program main
use system_exception___exception, only: exception_type, assignment(=), &
  EXCEPTION_KIND_TYPE_ERROR, EXCEPTION_KIND_TYPE_WARNING, EXCEPTION_KIND_TYPE_INFO, print_exception
use system_exception___assert, only: error_assert, error_assert_not, &
  warning_assert, warning_assert_not, &
  equals
use, intrinsic :: iso_fortran_env, only: sp => real32, dp => real64, qp => real128, &
  i1 => int8, i2 => int16, i4 => int32, i8 => int64
implicit none (type, external)
  block
    type(exception_type) :: exception

    call exception%init()
    call exception%throw_if ( &
      where = "main", &
      kind_type = EXCEPTION_KIND_TYPE_ERROR, &
      message = "test exception", &
      condition = .true., &
      code = 10_i4 &
    )

    call error_assert(location = "program" // ".main", &
      message = "incorrect exception behaviour", &
      condition = exception%has_thrown() &
    )

    print *, "test exception print"
    call print_exception(exception)

    print *
    print *, "text empty exception print"
    call exception%clear()

    call print_exception(exception)
  end block

  ! print *
  ! print *
  ! print *
  ! pause "print Enter to continue..."
end program main
