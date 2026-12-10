submodule (integrating_surf_uniform_bicubic) integrating_surf_uniform_bicubic2_impl
use system_io___hdf5_api, only: hdf5_api_type, &
  OPEN_FILE_TYPE_WRITE, OPEN_FILE_TYPE_READ, OPEN_FILE_TYPE_WRITE_READ, string_type
use system_exception___assert, only: error_assert, error_assert_not, &
  warning_assert, warning_assert_not, &
  equals
implicit none (type, external)

  type :: q_parameters
    complex(dp) :: q00, q01, q10, q11
    complex(dp) :: qx00, qx01, qx10, qx11
    complex(dp) :: qy00, qy01, qy10, qy11
    complex(dp) :: qxy00, qxy01, qxy10, qxy11
  end type q_parameters

  contains

  module procedure integrate
    character(len = *), parameter :: procedure_name = "integrate"

    validation: block
      call error_assert( &
        location = module_name // "." // procedure_name, &
        message = "incorrect initialization", &
        condition = allocated(this%f) &
      )
    end block validation

    block
      type(q_parameters) :: p
      real(dp) :: x1, x2, y1, y2

      integer(i4) :: i, j, k

      complex(dp), parameter :: ci = (0.0_dp, 1.0_dp)

      if (this%symmetric_four_quadrants) then
        res = 0.0_dp
        do i = 1_i4, size(this%x) - 1_i4
          do j = 1_i4, size(this%y) - 1_i4
            if (.not. this%considering_mask(i, j)) cycle
            if (.not. this%considering_mask(i + 1_i4, j)) cycle
            if (.not. this%considering_mask(i, j + 1_i4)) cycle
            if (.not. this%considering_mask(i + 1_i4, j + 1_i4)) cycle

            do k = 1_i4, 4_i4, 1_i4
              select case (k)
              case (1_i4)
                x1 = this%x(i)
                x2 = this%x(i + 1_i4)
                y1 = this%y(j)
                y2 = this%y(j + 1_i4)

                p%q00 = this%f(i, j)
                p%q01 = this%f(i, j + 1_i4)
                p%q10 = this%f(i + 1_i4, j)
                p%q11 = this%f(i + 1_i4, j + 1_i4)
                p%qx00 = this%f_x(i, j)                         * (x2 - x1)
                p%qx01 = this%f_x(i, j + 1_i4)                  * (x2 - x1)
                p%qx10 = this%f_x(i + 1_i4, j)                  * (x2 - x1)
                p%qx11 = this%f_x(i + 1_i4, j + 1_i4)           * (x2 - x1)
                p%qy00 = this%f_y(i, j)                         * (y2 - y1)
                p%qy01 = this%f_y(i, j + 1_i4)                  * (y2 - y1)
                p%qy10 = this%f_y(i + 1_i4, j)                  * (y2 - y1)
                p%qy11 = this%f_y(i + 1_i4, j + 1_i4)           * (y2 - y1)
                p%qxy00 = this%f_xy(i, j)                       * (x2 - x1) * (y2 - y1)
                p%qxy01 = this%f_xy(i, j + 1_i4)                * (x2 - x1) * (y2 - y1)
                p%qxy10 = this%f_xy(i + 1_i4, j)                * (x2 - x1) * (y2 - y1)
                p%qxy11 = this%f_xy(i + 1_i4, j + 1_i4)         * (x2 - x1) * (y2 - y1)
              case (2_i4)
                x1 = - this%x(i + 1_i4)
                x2 = - this%x(i)
                y1 = this%y(j)
                y2 = this%y(j + 1_i4)

                p%q00 = this%f(i + 1_i4, j)
                p%q01 = this%f(i + 1_i4, j + 1_i4)
                p%q10 = this%f(i, j)
                p%q11 = this%f(i, j + 1_i4)
                p%qx00 = - this%f_x(i + 1_i4, j)                 * (x2 - x1)
                p%qx01 = - this%f_x(i + 1_i4, j + 1_i4)          * (x2 - x1)
                p%qx10 = - this%f_x(i, j)                        * (x2 - x1)
                p%qx11 = - this%f_x(i, j + 1_i4)                 * (x2 - x1)
                p%qy00 = this%f_y(i + 1_i4, j)                 * (y2 - y1)
                p%qy01 = this%f_y(i + 1_i4, j + 1_i4)          * (y2 - y1)
                p%qy10 = this%f_y(i, j)                        * (y2 - y1)
                p%qy11 = this%f_y(i, j + 1_i4)                 * (y2 - y1)
                p%qxy00 = - this%f_xy(i + 1_i4, j)               * (x2 - x1) * (y2 - y1)
                p%qxy01 = - this%f_xy(i + 1_i4, j + 1_i4)        * (x2 - x1) * (y2 - y1)
                p%qxy10 = - this%f_xy(i, j)                      * (x2 - x1) * (y2 - y1)
                p%qxy11 = - this%f_xy(i, j + 1_i4)               * (x2 - x1) * (y2 - y1)
              case (3_i4)
                x1 = - this%x(i + 1_i4)
                x2 = - this%x(i)
                y1 = - this%y(j + 1_i4)
                y2 = - this%y(j)

                p%q00 = this%f(i + 1_i4, j + 1_i4)
                p%q01 = this%f(i + 1_i4, j)
                p%q10 = this%f(i, j + 1_i4)
                p%q11 = this%f(i, j)
                p%qx00 = - this%f_x(i + 1_i4, j + 1_i4)          * (x2 - x1)
                p%qx01 = - this%f_x(i + 1_i4, j)                 * (x2 - x1)
                p%qx10 = - this%f_x(i, j + 1_i4)                 * (x2 - x1)
                p%qx11 = - this%f_x(i, j)                        * (x2 - x1)
                p%qy00 = - this%f_y(i + 1_i4, j + 1_i4)          * (y2 - y1)
                p%qy01 = - this%f_y(i + 1_i4, j)                 * (y2 - y1)
                p%qy10 = - this%f_y(i, j + 1_i4)                 * (y2 - y1)
                p%qy11 = - this%f_y(i, j)                        * (y2 - y1)
                p%qxy00 = this%f_xy(i + 1_i4, j + 1_i4)        * (x2 - x1) * (y2 - y1)
                p%qxy01 = this%f_xy(i + 1_i4, j)               * (x2 - x1) * (y2 - y1)
                p%qxy10 = this%f_xy(i, j + 1_i4)               * (x2 - x1) * (y2 - y1)
                p%qxy11 = this%f_xy(i, j)                      * (x2 - x1) * (y2 - y1)
              case (4_i4)
                x1 = this%x(i)
                x2 = this%x(i + 1_i4)
                y1 = - this%y(j + 1_i4)
                y2 = - this%y(j)

                p%q00 = this%f(i, j + 1_i4)
                p%q01 = this%f(i, j)
                p%q10 = this%f(i + 1_i4, j + 1_i4)
                p%q11 = this%f(i + 1_i4, j)
                p%qx00 = this%f_x(i, j + 1_i4)                * (x2 - x1)
                p%qx01 = this%f_x(i, j)                       * (x2 - x1)
                p%qx10 = this%f_x(i + 1_i4, j + 1_i4)         * (x2 - x1)
                p%qx11 = this%f_x(i + 1_i4, j)                * (x2 - x1)
                p%qy00 = - this%f_y(i, j + 1_i4)                * (y2 - y1)
                p%qy01 = - this%f_y(i, j)                       * (y2 - y1)
                p%qy10 = - this%f_y(i + 1_i4, j + 1_i4)         * (y2 - y1)
                p%qy11 = - this%f_y(i + 1_i4, j)                * (y2 - y1)
                p%qxy00 = - this%f_xy(i, j + 1_i4)              * (x2 - x1) * (y2 - y1)
                p%qxy01 = - this%f_xy(i, j)                     * (x2 - x1) * (y2 - y1)
                p%qxy10 = - this%f_xy(i + 1_i4, j + 1_i4)       * (x2 - x1) * (y2 - y1)
                p%qxy11 = - this%f_xy(i + 1_i4, j)              * (x2 - x1) * (y2 - y1)
              case default
                call error_assert( &
                  location = module_name // "." // procedure_name, &
                  message = "unexpected error", &
                  condition = .true. &
                )
              end select

              block
                integer(i4) :: i, j
                complex(dp) :: res_

                res_ = 0.0_dp
                do i = 0_i4, 3_i4
                  do j = 0_i4, 3_i4
                    res_ = res_ + &
                      get_aij(i = i, j = j, p = p) &
                      * integral_delta_exp(dalpha = x2 - x1, x = - omega_x, n = i) &
                      * integral_delta_exp(dalpha = y2 - y1, x = - omega_y, n = j)
                  end do
                end do
                res_ = res_ * exp(ci * (x1 * omega_x + y1 * omega_y))
                res = res + res_
              end block
            end do
          end do
        end do
        res = res / (this%x(2) - this%x(1)) / (this%y(2) - this%y(1))
      else
        res = 0.0_dp
        do i = 1_i4, size(this%x) - 1_i4
          do j = 1_i4, size(this%y) - 1_i4
            if (.not. this%considering_mask(i, j)) cycle
            if (.not. this%considering_mask(i + 1_i4, j)) cycle
            if (.not. this%considering_mask(i, j + 1_i4)) cycle
            if (.not. this%considering_mask(i + 1_i4, j + 1_i4)) cycle

            x1 = this%x(i)
            x2 = this%x(i + 1_i4)
            y1 = this%y(j)
            y2 = this%y(j + 1_i4)

            p%q00 = this%f(i, j)
            p%q01 = this%f(i, j + 1_i4)
            p%q10 = this%f(i + 1_i4, j)
            p%q11 = this%f(i + 1_i4, j + 1_i4)
            p%qx00 = this%f_x(i, j)                       * (x2 - x1)
            p%qx01 = this%f_x(i, j + 1_i4)                * (x2 - x1)
            p%qx10 = this%f_x(i + 1_i4, j)                * (x2 - x1)
            p%qx11 = this%f_x(i + 1_i4, j + 1_i4)         * (x2 - x1)
            p%qy00 = this%f_y(i, j)                       * (y2 - y1)
            p%qy01 = this%f_y(i, j + 1_i4)                * (y2 - y1)
            p%qy10 = this%f_y(i + 1_i4, j)                * (y2 - y1)
            p%qy11 = this%f_y(i + 1_i4, j + 1_i4)         * (y2 - y1)
            p%qxy00 = this%f_xy(i, j)                     * (x2 - x1) * (y2 - y1)
            p%qxy01 = this%f_xy(i, j + 1_i4)              * (x2 - x1) * (y2 - y1)
            p%qxy10 = this%f_xy(i + 1_i4, j)              * (x2 - x1) * (y2 - y1)
            p%qxy11 = this%f_xy(i + 1_i4, j + 1_i4)       * (x2 - x1) * (y2 - y1)

            block
              integer(i4) :: i, j
              complex(dp) :: res_

              res_ = 0.0_dp
              do i = 0_i4, 3_i4
                do j = 0_i4, 3_i4
                  res_ = res_ + &
                    get_aij(i = i, j = j, p = p) &
                    * integral_delta_exp(dalpha = x2 - x1, x = - omega_x, n = i) &
                    * integral_delta_exp(dalpha = y2 - y1, x = - omega_y, n = j)
                end do
              end do
              res_ = res_ * exp(ci * (x1 * omega_x + y1 * omega_y))
              res = res + res_

              ! do i = 0_i4, 3_i4
              !   do j = 0_i4, 3_i4
              !     res = res + &
              !       get_aij(i = i, j= j, p = p) &
              !       * ( &
              !         integral_delta_exp(dalpha = x2, x = - omega_x, n = i) &
              !         - integral_delta_exp(dalpha = x1, x = - omega_x, n = i) &
              !       ) &
              !       * ( &
              !         integral_delta_exp(dalpha = y2, x = - omega_y, n = j) &
              !         - integral_delta_exp(dalpha = y1, x = - omega_y, n = j) &
              !       )
              !   end do
              ! end do
            end block
          end do
        end do
      end if
    end block
  end procedure integrate





  !> \int_{0}^{d\alpha} (\alpha / d\alpha) ^ n e^{-i\alpha x} d\alpha
  pure elemental complex(dp) function integral_delta_exp(dalpha, x, n) result(res)
  implicit none (external, type)
    real(dp), intent(in) :: dalpha
    real(dp), intent(in) :: x
    integer(i4), intent(in) :: n

    character(len = *), parameter :: procedure_name = "integral_delta_exp"

    res = 0.0_dp

    associate(ci => (0.0_dp, 1.0_dp))
      select case (n)
      case (0_i4)
        if (abs(dalpha * x) > 0.5_dp) then
          res = ci / x * exp(- ci * x * dalpha) - ci / x
        else
          block
            real(dp) :: k, dk
            complex(dp) :: m(0_i4:8_i4)
            integer(i4) :: i

            k = dalpha
            dk = dalpha * x

            m = [ &
              cmplx(  1.0_dp               ,   0.0_dp              , dp), &
              cmplx(  0.0_dp               , - 0.5_dp              , dp), &
              cmplx(- 1.0_dp / 6.0_dp      ,   0.0_dp              , dp), &
              cmplx(  0.0_dp               ,   1.0_dp / 24.0_dp    , dp), &
              cmplx(  1.0_dp / 120.0_dp    ,   0.0_dp              , dp), &
              cmplx(  0.0_dp               , - 1.0_dp / 720.0_dp   , dp), &
              cmplx(- 1.0_dp / 5040.0_dp   ,   0.0_dp              , dp), &
              cmplx(  0.0_dp               ,   1.0_dp / 40320.0_dp , dp), &
              cmplx(  1.0_dp / 362880.0_dp ,   0.0_dp              , dp) &
            ]

            res = 0.0_dp
            do i = 0_i4, 8_i4
              res = res + m(i) * k

              k = k * dk
            end do
          end block
        end if
      case (1_i4)
        if (abs(dalpha * x) > 0.5_dp) then
          res = &
            (ci * dalpha * x + 1.0_dp) &
            / (x ** 2_i4 * dalpha) &
            * exp(- ci * x * dalpha) &
            - 1.0_dp / x / x / dalpha
        else
          block
            real(dp) :: k, dk
            complex(dp) :: m(0_i4:8_i4)
            integer(i4) :: i

            k = dalpha
            dk = dalpha * x

            m = [ &
              cmplx(  0.5_dp               ,   0.0_dp              , dp), &
              cmplx(  0.0_dp               , - 1.0_dp / 3.0_dp     , dp), &
              cmplx(- 1.0_dp / 8.0_dp      ,   0.0_dp              , dp), &
              cmplx(  0.0_dp               ,   1.0_dp / 30.0_dp    , dp), &
              cmplx(  1.0_dp / 144.0_dp    ,   0.0_dp              , dp), &
              cmplx(  0.0_dp               , - 1.0_dp / 840.0_dp   , dp), &
              cmplx(- 1.0_dp / 5760.0_dp   ,   0.0_dp              , dp), &
              cmplx(  0.0_dp               ,   1.0_dp / 45360.0_dp , dp), &
              cmplx(  1.0_dp / 362880.0_dp ,   0.0_dp              , dp) &
            ]

            res = 0.0_dp
            do i = 0_i4, 8_i4
              res = res + m(i) * k

              k = k * dk
            end do
          end block
        end if
      case (2_i4)
        if (abs(dalpha * x) > 0.5_dp) then
          res = &
            (ci * (dalpha * x) ** 2_i4 + 2.0_dp * x * dalpha - 2.0_dp * ci) &
            / (x ** 3_i4 * dalpha ** 2_i4) &
            * exp(- ci * x * dalpha) &
            + 2.0_dp * ci / (x ** 3_i4) / (dalpha ** 2_i4)
        else
          block
            real(dp) :: k, dk
            complex(dp) :: m(0_i4:8_i4)
            integer(i4) :: i

            k = dalpha
            dk = dalpha * x

            m = [ &
              cmplx(  1.0_dp / 3.0_dp      ,   0.0_dp              , dp), &
              cmplx(  0.0_dp               , - 1.0_dp / 4.0_dp     , dp), &
              cmplx(- 1.0_dp / 10.0_dp     ,   0.0_dp              , dp), &
              cmplx(  0.0_dp               ,   1.0_dp / 36.0_dp    , dp), &
              cmplx(  1.0_dp / 168.0_dp    ,   0.0_dp              , dp), &
              cmplx(  0.0_dp               , - 1.0_dp / 960.0_dp   , dp), &
              cmplx(- 1.0_dp / 6480.0_dp   ,   0.0_dp              , dp), &
              cmplx(  0.0_dp               ,   1.0_dp / 51840.0_dp , dp), &
              cmplx(  1.0_dp / 362880.0_dp ,   0.0_dp              , dp) &
            ]

            res = 0.0_dp
            do i = 0_i4, 8_i4
              res = res + m(i) * k

              k = k * dk
            end do
          end block
        end if
      case (3_i4)
        if (abs(dalpha * x) > 0.5_dp) then
          res = &
            ( &
              ci * (dalpha * x) ** 3_i4 &
              + 3.0_dp * (x * dalpha) ** 2_i4 &
              - 6.0_dp * ci * x * dalpha &
              - 6.0_dp &
            ) &
            / (x ** 4_i4 * dalpha ** 3_i4) &
            * exp(- ci * x * dalpha) &
            + 6.0_dp / (x ** 4_i4) / (dalpha ** 3_i4)
        else
          block
            real(dp) :: k, dk
            complex(dp) :: m(0_i4:8_i4)
            integer(i4) :: i

            k = dalpha
            dk = dalpha * x

            m = [ &
              cmplx(  1.0_dp / 4.0_dp       ,   0.0_dp              , dp), &
              cmplx(  0.0_dp                , - 1.0_dp / 5.0_dp     , dp), &
              cmplx(- 1.0_dp / 12.0_dp      ,   0.0_dp              , dp), &
              cmplx(  0.0_dp                ,   1.0_dp / 42.0_dp    , dp), &
              cmplx(  1.0_dp / 192.0_dp     ,   0.0_dp              , dp), &
              cmplx(  0.0_dp                , - 1.0_dp / 1080.0_dp  , dp), &
              cmplx(- 17.0_dp / 120960.0_dp ,   0.0_dp              , dp), &
              cmplx(  0.0_dp                ,   1.0_dp / 60480.0_dp , dp), &
              cmplx(  1.0_dp / 362880.0_dp  ,   0.0_dp              , dp) &
            ]

            res = 0.0_dp
            do i = 0_i4, 8_i4
              res = res + m(i) * k

              k = k * dk
            end do
          end block
        end if
      case default
        call error_assert( &
          location = module_name // "." // procedure_name, &
          message = "unexpected error", &
          condition = .true. &
        )
      end select
    end associate
  end function integral_delta_exp





  pure elemental complex(dp) function interpolation(p, x0, x1, y0, y1, x, y) result(res)
  implicit none (external, type)
      type(q_parameters), intent(in) :: p
      real(dp), intent(in) :: x0
      real(dp), intent(in) :: x1
      real(dp), intent(in) :: y0
      real(dp), intent(in) :: y1
      real(dp), intent(in) :: x
      real(dp), intent(in) :: y

      real(dp) :: x_, y_
      type(q_parameters) :: p_

      integer(i4) :: i, j

      x_ = (x - x0) / (x1 - x0)
      y_ = (y - y0) / (y1 - y0)

      p_%q00 = p%q00
      p_%q01 = p%q01
      p_%q10 = p%q10
      p_%q11 = p%q11
      p_%qx00 = p%qx00 * (x1 - x0)
      p_%qx01 = p%qx01 * (x1 - x0)
      p_%qx10 = p%qx10 * (x1 - x0)
      p_%qx11 = p%qx11 * (x1 - x0)
      p_%qy00 = p%qy00 * (y1 - y0)
      p_%qy01 = p%qy01 * (y1 - y0)
      p_%qy10 = p%qy10 * (y1 - y0)
      p_%qy11 = p%qy11 * (y1 - y0)
      p_%qxy00 = p%qxy00 * (x1 - x0) * (y1 - y0)
      p_%qxy01 = p%qxy01 * (x1 - x0) * (y1 - y0)
      p_%qxy10 = p%qxy10 * (x1 - x0) * (y1 - y0)
      p_%qxy11 = p%qxy11 * (x1 - x0) * (y1 - y0)

      res = 0.0_dp
      do i = 0_i4, 3_i4
        do j = 0_i4, 3_i4
          res = res + get_aij(i, j, p_) * x_ ** i * y_ ** j
        end do
      end do
  end function interpolation
  pure elemental complex(dp) function get_aij(i, j, p) result(res)
  implicit none (external, type)
      integer(i4), intent(in) :: i
      integer(i4), intent(in) :: j
      type(q_parameters), intent(in) :: p

      character(len = *), parameter :: procedure_name = "get_aij"

      select case (i)
      case (0_i4)
        select case (j)
        case (0_i4)
          res = p%q00
        case (1_i4)
          res = p%qy00
        case (2_i4)
          res = - 3.0_dp * p%q00 - 2.0_dp * p%qy00 + 3.0_dp * p%q01 - p%qy01
        case (3_i4)
          res = 2.0_dp * p%q00 + p%qy00 - 2.0_dp * p%q01 + p%qy01
        case default
          call error_assert( &
            location = module_name // "." // procedure_name, &
            message = "unexpected error", &
            condition = .true. &
          )
        end select
      case (1_i4)
        select case (j)
        case (0_i4)
          res = p%qx00
        case (1_i4)
          res = p%qxy00
        case (2_i4)
          res = - 3.0_dp * p%qx00 - 2.0_dp * p%qxy00 + 3.0_dp * p%qx01 - p%qxy01
        case (3_i4)
          res = 2.0_dp * p%qx00 + p%qxy00 - 2.0_dp * p%qx01 + p%qxy01
        case default
          call error_assert( &
            location = module_name // "." // procedure_name, &
            message = "unexpected error", &
            condition = .true. &
          )
        end select
      case (2_i4)
        select case (j)
        case (0_i4)
          res = - 3.0_dp * p%q00 - 2.0_dp * p%qx00 + 3.0_dp * p%q10 - p%qx10
        case (1_i4)
          res = - 3.0_dp * p%qy00 - 2.0_dp * p%qxy00 + 3.0_dp * p%qy10 - p%qxy10
        case (2_i4)
          res = &
            + 9.0_dp * p%q00 + 6.0_dp * p%qx00 + 6.0_dp * p%qy00 + 4.0_dp * p%qxy00 &
            - 9.0_dp * p%q01 - 6.0_dp * p%qx01 + 3.0_dp * p%qy01 + 2.0_dp * p%qxy01 &
            - 9.0_dp * p%q10 + 3.0_dp * p%qx10 - 6.0_dp * p%qy10 + 2.0_dp * p%qxy10 &
            + 9.0_dp * p%q11 - 3.0_dp * p%qx11 - 3.0_dp * p%qy11 + 1.0_dp * p%qxy11
        case (3_i4)
          res = &
            - 6.0_dp * p%q00 - 4.0_dp * p%qx00 - 3.0_dp * p%qy00 - 2.0_dp * p%qxy00 &
            + 6.0_dp * p%q01 + 4.0_dp * p%qx01 - 3.0_dp * p%qy01 - 2.0_dp * p%qxy01 &
            + 6.0_dp * p%q10 - 2.0_dp * p%qx10 + 3.0_dp * p%qy10 - 1.0_dp * p%qxy10 &
            - 6.0_dp * p%q11 + 2.0_dp * p%qx11 + 3.0_dp * p%qy11 - 1.0_dp * p%qxy11
        case default
          call error_assert( &
            location = module_name // "." // procedure_name, &
            message = "unexpected error", &
            condition = .true. &
          )
        end select
      case (3_i4)
        select case (j)
        case (0_i4)
          res = 2.0_dp * p%q00 + p%qx00 - 2.0_dp * p%q10 + p%qx10
        case (1_i4)
          res = 2.0_dp * p%qy00 + p%qxy00 - 2.0_dp * p%qy10 + p%qxy10
        case (2_i4)
          res = &
            - 6.0_dp * p%q00 - 3.0_dp * p%qx00 - 4.0_dp * p%qy00 - 2.0_dp * p%qxy00 &
            + 6.0_dp * p%q01 + 3.0_dp * p%qx01 - 2.0_dp * p%qy01 - 1.0_dp * p%qxy01 &
            + 6.0_dp * p%q10 - 3.0_dp * p%qx10 + 4.0_dp * p%qy10 - 2.0_dp * p%qxy10 &
            - 6.0_dp * p%q11 + 3.0_dp * p%qx11 + 2.0_dp * p%qy11 - 1.0_dp * p%qxy11
        case (3_i4)
          res = &
            + 4.0_dp * p%q00 + 2.0_dp * p%qx00 + 2.0_dp * p%qy00 + 1.0_dp * p%qxy00 &
            - 4.0_dp * p%q01 - 2.0_dp * p%qx01 + 2.0_dp * p%qy01 + 1.0_dp * p%qxy01 &
            - 4.0_dp * p%q10 + 2.0_dp * p%qx10 - 2.0_dp * p%qy10 + 1.0_dp * p%qxy10 &
            + 4.0_dp * p%q11 - 2.0_dp * p%qx11 - 2.0_dp * p%qy11 + 1.0_dp * p%qxy11
        case default
          call error_assert( &
            location = module_name // "." // procedure_name, &
            message = "unexpected error", &
            condition = .true. &
          )
        end select
      case default
        call error_assert( &
          location = module_name // "." // procedure_name, &
          message = "unexpected error", &
          condition = .true. &
        )
      end select
  end function get_aij
end submodule integrating_surf_uniform_bicubic2_impl
