submodule (vector) vector_impl
use stdlib_linalg, only: cross_product_ => cross_product, vector_norm_ => norm
use system_exception___assert, only: error_assert, error_assert_not, &
  warning_assert, warning_assert_not, &
  equals
implicit none (type, external)

  contains

  module procedure cross_product
    character(len = *), parameter :: procedure_name = "cross_product"

    validation: block
      if (error%has_thrown()) return

      ! call error%throw_if_not ( &
      !   where = module_name // "." // procedure_name, &
      !   kind_type = EXCEPTION_KIND_TYPE_ERROR, &
      !   message = "vectors must be not empty", &
      !   condition = size(vector_a) >= 0_i4 &
      ! )

      if (error%has_thrown()) return
    end block validation

    block
      res = cross_product_(vector_a, vector_b)
    end block
  end procedure cross_product
  module procedure scalar_product
    character(len = *), parameter :: procedure_name = "scalar_product"

    validation: block
      if (error%has_thrown()) return

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "vectors must be not empty", &
        condition = size(vector_a) > 0_i4 &
      )

      if (error%has_thrown()) return
    end block validation

    block
      res = conjg(dot_product(vector_a, vector_b))
      !res = sum(vector_a*conjg(vector_b))
    end block
  end procedure scalar_product

  module procedure norm_vector
    character(len = *), parameter :: procedure_name = "norm_vector"

    validation: block
      if (error%has_thrown()) return

      call error%throw_if_not ( &
        where = module_name // "." // procedure_name, &
        kind_type = EXCEPTION_KIND_TYPE_ERROR, &
        message = "vector must be not empty", &
        condition = size(vector) > 0_i4 &
      )

      if (vector_norm_type == vector_norm_type_p) then
        call error%throw_if_not ( &
          where = module_name // "." // procedure_name, &
          kind_type = EXCEPTION_KIND_TYPE_ERROR, &
          message = "p must be present for vector_norm_type_p", &
          condition = present(p) &
        )
        if (error%has_thrown()) return
        call error%throw_if_not ( &
          where = module_name // "." // procedure_name, &
          kind_type = EXCEPTION_KIND_TYPE_ERROR, &
          message = "p must be positive", &
          condition = p > 0_i4 &
        )
      else
        call error%throw_if ( &
          where = module_name // "." // procedure_name, &
          kind_type = EXCEPTION_KIND_TYPE_ERROR, &
          message = "p must be present only for vector_norm_type_p", &
          condition = present(p) &
        )
      end if

      if (error%has_thrown()) return
    end block validation

    block
      select case (vector_norm_type)
      case (vector_norm_type_1)
        ! res = vector_norm_(vector, 1_i4)
        res = sum(abs(vector))
      case (vector_norm_type_2)
        res = vector_norm_(vector, 2_i4)
      case (vector_norm_type_p)
        res = vector_norm_(vector, p)
      case (vector_norm_type_Infinity)
        res = vector_norm_(vector, "inf")
      case default
        call error%throw( &
          where = module_name // "." // procedure_name, &
          kind_type = EXCEPTION_KIND_TYPE_ERROR, &
          message = "incorrect vector_norm_type" &
        )
      end select
    end block
  end procedure norm_vector
end submodule vector_impl
