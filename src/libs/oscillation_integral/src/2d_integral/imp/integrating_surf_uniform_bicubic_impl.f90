submodule (integrating_surf_uniform_bicubic) integrating_surf_uniform_bicubic_impl
use system_io___hdf5_api, only: hdf5_api_type, &
  OPEN_FILE_TYPE_WRITE, OPEN_FILE_TYPE_READ, OPEN_FILE_TYPE_WRITE_READ, string_type
use system_exception___assert, only: error_assert, error_assert_not, &
  warning_assert, warning_assert_not, &
  equals
implicit none (type, external)

  contains

  module procedure init_from_function
    character(len = *), parameter :: procedure_name = "init_from_function"

    interface
      complex(dp) function f(x, y) result(res)
      import :: dp
      implicit none (type, external)
        real(dp), intent(in) :: x
        real(dp), intent(in) :: y
      end function f
      complex(dp) function f_x(x, y) result(res)
      import :: dp
      implicit none (type, external)
        real(dp), intent(in) :: x
        real(dp), intent(in) :: y
      end function f_x
      complex(dp) function f_y(x, y) result(res)
      import :: dp
      implicit none (type, external)
        real(dp), intent(in) :: x
        real(dp), intent(in) :: y
      end function f_y
      complex(dp) function f_xy(x, y) result(res)
      import :: dp
      implicit none (type, external)
        real(dp), intent(in) :: x
        real(dp), intent(in) :: y
      end function f_xy
      logical function mask_f(x, y) result(res)
      import :: dp
      implicit none (type, external)
        real(dp), intent(in) :: x
        real(dp), intent(in) :: y
      end function mask_f
    end interface

    validation: block
      if (error%has_thrown()) return

      if (present(symmetric_four_quadrants)) call error%throw_if ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "symmetric_four_quadrants is not support", &
        ! code = 0_i4, &
        condition = symmetric_four_quadrants &
      )

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a_x < b_x is required", &
        ! code = 0_i4, &
        condition = a_x < b_x .and. .not. equals(a_x, b_x, 1.0e-5_dp) &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a_y < b_y is required", &
        ! code = 0_i4, &
        condition = a_y < b_y .and. .not. equals(a_y, b_y, 1.0e-5_dp) &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "N_x > 1 is required", &
        ! code = 0_i4, &
        condition = N_x > 1_i4 &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "N_y > 1 is required", &
        ! code = 0_i4, &
        condition = N_y > 1_i4 &
      )

      if (error%has_thrown()) return
    end block validation

    block
      call clear(this)
    end block

    block
      integer(i4) :: N_x_actual, N_y_actual

      real(dp) :: x, y
      integer(i4) :: i, j

      N_x_actual = N_x
      N_y_actual = N_y

      allocate(this%x(N_x_actual))
      allocate(this%y(N_y_actual))
      allocate(this%f(N_x_actual, N_y_actual))
      allocate(this%f_x(N_x_actual, N_y_actual))
      allocate(this%f_y(N_x_actual, N_y_actual))
      allocate(this%f_xy(N_x_actual, N_y_actual))
      allocate(this%considering_mask(N_x_actual, N_y_actual))
      this%a_x = a_x
      this%b_x = b_x
      this%a_y = a_y
      this%b_y = b_y

      do i = 1_i4, N_x_actual
        x = a_x + (b_x - a_x) / (N_x_actual - 1_i4) * (i - 1_i4)

        this%x(i) = x
      end do
      do j = 1_i4, N_y_actual
        y = a_y + (b_y - a_y) / (N_y_actual - 1_i4) * (j - 1_i4)

        this%y(j) = y
      end do
      this%f = 0.0_dp
      this%f_x = 0.0_dp
      this%f_y = 0.0_dp
      this%f_xy = 0.0_dp
      do i = 1_i4, N_x_actual
        do j = 1_i4, N_y_actual
          if (present(mask_f)) then
            this%considering_mask(i, j) = mask_f(this%x(i), this%y(j))
          else
            this%considering_mask(i, j) = .true.
          end if
          if (this%considering_mask(i, j)) this%f(i, j) = f(this%x(i), this%y(j))
          if (this%considering_mask(i, j)) this%f_x(i, j) = f_x(this%x(i), this%y(j))
          if (this%considering_mask(i, j)) this%f_y(i, j) = f_y(this%x(i), this%y(j))
          if (this%considering_mask(i, j)) this%f_xy(i, j) = f_xy(this%x(i), this%y(j))
        end do
      end do
    end block

    this%symmetric_four_quadrants = .false.
    if (present(symmetric_four_quadrants)) this%symmetric_four_quadrants = symmetric_four_quadrants
  end procedure init_from_function
  module procedure init_from_file
    character(len = *), parameter :: procedure_name = "init_from_file"

    type(hdf5_api_type) :: h

    validation: block
      if (error%has_thrown()) return

      call h%init(error)
      call h%open_file(file, OPEN_FILE_TYPE_READ, error)

      if (error%has_thrown()) return
    end block validation

    block
      call clear(this)
    end block

    block
      real(dp), allocatable :: real_f(:, :), imag_f(:, :)
      real(dp), allocatable :: real_f_x(:, :), imag_f_x(:, :)
      real(dp), allocatable :: real_f_y(:, :), imag_f_y(:, :)
      real(dp), allocatable :: real_f_xy(:, :), imag_f_xy(:, :)
      integer(i4), allocatable :: mask(:, :)

      integer(i4) :: symmetric_four_quadrants_i

      real(dp) :: x, y
      integer(i4) :: i, j

      call h%dataset_get(path = "f_data.real", value = real_f, error = error)
      call h%dataset_get(path = "f_data.imag", value = imag_f, error = error)
      call h%dataset_get(path = "f_data.real_x", value = real_f_x, error = error)
      call h%dataset_get(path = "f_data.imag_x", value = imag_f_x, error = error)
      call h%dataset_get(path = "f_data.real_y", value = real_f_y, error = error)
      call h%dataset_get(path = "f_data.imag_y", value = imag_f_y, error = error)
      call h%dataset_get(path = "f_data.real_xy", value = real_f_xy, error = error)
      call h%dataset_get(path = "f_data.imag_xy", value = imag_f_xy, error = error)
      call h%dataset_get(path = "f_data.considering_mask", &
        value = mask, error = error)
      call h%attribute_get(path = "f_data", attribute_name = "a_x", &
        value = this%a_x, error = error)
      call h%attribute_get(path = "f_data", attribute_name = "b_x", &
        value = this%b_x, error = error)
      call h%attribute_get(path = "f_data", attribute_name = "a_y", &
        value = this%a_y, error = error)
      call h%attribute_get(path = "f_data", attribute_name = "b_y", &
        value = this%b_y, error = error)
      call h%attribute_get(path = "f_data", attribute_name = "symmetric_four_quadrants", &
        value = symmetric_four_quadrants_i, error = error)
      this%symmetric_four_quadrants = .not. (symmetric_four_quadrants_i == 0_i4)
      if (error%has_thrown()) return
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a_x < b_x is required", &
        ! code = 0_i4, &
        condition = this%a_x < this%b_x .and. .not. equals(this%a_x, this%b_x, 1.0e-5_dp) &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "a_y < b_y is required", &
        ! code = 0_i4, &
        condition = this%a_y < this%b_y .and. .not. equals(this%a_y, this%b_y, 1.0e-5_dp) &
      )

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = size(real_f) == size(imag_f) &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = all(shape(real_f) == shape(imag_f)) &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = size(shape(real_f)) == size(shape(imag_f)) &
      )

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = size(real_f_x) == size(imag_f_x) &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = all(shape(real_f_x) == shape(imag_f_x)) &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = size(shape(real_f_x)) == size(shape(imag_f_x)) &
      )

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = size(real_f_y) == size(imag_f_y) &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = all(shape(real_f_y) == shape(imag_f_y)) &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = size(shape(real_f_y)) == size(shape(imag_f_y)) &
      )

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = size(real_f_xy) == size(imag_f_xy) &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = all(shape(real_f_xy) == shape(imag_f_xy)) &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = size(shape(real_f_xy)) == size(shape(imag_f_xy)) &
      )

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = size(real_f) == size(imag_f_x) &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = all(shape(real_f) == shape(imag_f_x)) &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = size(shape(real_f)) == size(shape(imag_f_x)) &
      )

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = size(real_f_x) == size(imag_f_y) &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = all(shape(real_f_x) == shape(imag_f_y)) &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = size(shape(real_f_x)) == size(shape(imag_f_y)) &
      )

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = size(real_f_y) == size(imag_f_xy) &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = all(shape(real_f_y) == shape(imag_f_xy)) &
      )
      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "incorrect file structure", &
        ! code = 0_i4, &
        condition = size(shape(real_f_y)) == size(shape(imag_f_xy)) &
      )

      if (error%has_thrown()) return

      this%f = cmplx(real_f, imag_f, dp)
      this%f_x = cmplx(real_f_x, imag_f_x, dp)
      this%f_y = cmplx(real_f_y, imag_f_y, dp)
      this%f_xy = cmplx(real_f_xy, imag_f_xy, dp)
      this%considering_mask = .not. (mask == 0_i4)

      allocate(this%x(size(this%f(:, 1))))
      do i = 1_i4, size(this%f(:, 1))
        x = this%a_x + (this%b_x - this%a_x) / (size(this%f(:, 1)) - 1_i4) * (i - 1_i4)

        this%x(i) = x
      end do
      allocate(this%y(size(this%f(1, :))))
      do j = 1_i4, size(this%f(1, :))
        y = this%a_y + (this%b_y - this%a_y) / (size(this%f(1, :)) - 1_i4) * (j - 1_i4)

        this%y(j) = y
      end do

      call h%close_file(error)
      if (error%has_thrown()) return
    end block
  end procedure init_from_file

  ! module procedure integrate
  ! end procedure integrate

  module procedure save_to_file
    character(len = *), parameter :: procedure_name = "save_to_file"

    type(hdf5_api_type) :: h

    validation: block
      if (error%has_thrown()) return

      call h%init(error)
      call h%open_file(file, OPEN_FILE_TYPE_WRITE, error)

      if (error%has_thrown()) return
    end block validation

    block
      call h%dataset_put(path = "f_data.real", value = real(this%f), error = error)
      call h%dataset_put(path = "f_data.imag", value = aimag(this%f), error = error)
      call h%dataset_put(path = "f_data.real_x", value = real(this%f_x), error = error)
      call h%dataset_put(path = "f_data.imag_x", value = aimag(this%f_x), error = error)
      call h%dataset_put(path = "f_data.real_y", value = real(this%f_y), error = error)
      call h%dataset_put(path = "f_data.imag_y", value = aimag(this%f_y), error = error)
      call h%dataset_put(path = "f_data.real_xy", value = real(this%f_xy), error = error)
      call h%dataset_put(path = "f_data.imag_xy", value = aimag(this%f_xy), error = error)
      call h%dataset_put(path = "f_data.considering_mask", &
        value = merge(1_i4, 0_i4, this%considering_mask), error = error)
      call h%attribute_put(path = "f_data", attribute_name = "a_x", &
        value = this%a_x, error = error)
      call h%attribute_put(path = "f_data", attribute_name = "b_x", &
        value = this%b_x, error = error)
      call h%attribute_put(path = "f_data", attribute_name = "a_y", &
        value = this%a_y, error = error)
      call h%attribute_put(path = "f_data", attribute_name = "b_y", &
        value = this%b_y, error = error)
      call h%attribute_put(path = "f_data", attribute_name = "symmetric_four_quadrants", &
        value = merge(1_i4, 0_i4, this%symmetric_four_quadrants), error = error)

      call h%dataset_put(path = "f_data.x", value = this%x, error = error)
      call h%dataset_put(path = "f_data.y", value = this%y, error = error)

      call h%close_file(error)

      if (error%has_thrown()) return
    end block
  end procedure save_to_file




  subroutine clear(this)
  implicit none (type, external)
    type(filon_like_integrating_uniform_bicubic_type), intent(inout) :: this

    if (allocated(this%f)) deallocate(this%f)
    if (allocated(this%f_x)) deallocate(this%f_x)
    if (allocated(this%f_y)) deallocate(this%f_y)
    if (allocated(this%f_xy)) deallocate(this%f_xy)
    if (allocated(this%considering_mask)) deallocate(this%considering_mask)
    if (allocated(this%x)) deallocate(this%x)
    if (allocated(this%y)) deallocate(this%y)
  end subroutine clear
end submodule integrating_surf_uniform_bicubic_impl
