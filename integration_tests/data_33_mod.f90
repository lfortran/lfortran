module data_33_mod
  implicit none

  integer, parameter :: var_type_surface = 0
  integer, parameter :: var_type_soil = 1
  integer, parameter :: n_vars = 4
  integer, parameter :: n_rep = 2

  type :: var_metadata
    character(len=32) :: identifier
    integer :: var_type
    character(len=64) :: long_name
    character(len=64) :: units
  end type var_metadata

  type :: inner_t
    integer :: code
    real :: scale
    character(len=8) :: tag
    logical :: active
  end type inner_t

  type :: outer_t
    type(inner_t) :: info
    integer :: dims(3)
    character(len=6) :: labels(2)
  end type outer_t

  ! Derived-type array initialized element-by-element (JULES pattern),
  ! including keyword arguments, parameter expressions, short strings
  ! (padded to component length), and long strings (truncated to length).
  type(var_metadata) :: metadata(n_vars)
  data metadata(1) / var_metadata('latitude', var_type_surface, &
      "Gridbox latitude", "degrees") /
  data metadata(2) / var_metadata(units="degrees_east", &
      long_name="Gridbox longitude", var_type=var_type_surface + 0, &
      identifier='longitude') /
  data metadata(4) / var_metadata('soil_temp_identifier_that_exceeds_32_chars', &
      var_type_soil, "Soil temperature", "K") /
  data metadata(3) / var_metadata('land_frac', var_type_surface, &
      "Land fraction", "1") /

  ! Module scalar derived type with nested struct and fixed-size arrays
  type(outer_t) :: mod_scalar
  data mod_scalar / outer_t(inner_t(7, 2, 'ok', .true.), [10, 20, 30], &
      ['ab', 'cd']) /

  ! Whole derived-type array with explicit elements
  type(inner_t) :: mod_arr(2)
  data mod_arr / inner_t(1, 1.5, 'one', .true.), &
                 inner_t(2, 2.5, 'two', .false.) /

  ! Derived-type array with repeat count (literal and parameter)
  type(inner_t) :: mod_rep(3)
  data mod_rep / 2*inner_t(5, 0.25, 'rep', .true.), &
                 inner_t(6, 0.5, 'end', .false.) /

  ! Derived-type array with implied-do and repeat count
  type(inner_t) :: mod_idl(4)
  integer :: idl_i
  data (mod_idl(idl_i), idl_i = 1, 2) / n_rep*inner_t(9, 1.25, 'idl', .true.) /
  data (mod_idl(idl_i), idl_i = 3, 4) / inner_t(10, 2.25, 'three', .false.), &
                                        inner_t(11, 3.25, 'four', .true.) /

  ! Partial initialization and array section DATA
  type(inner_t) :: mod_partial(4)
  data mod_partial(2) / inner_t(42, 4.5, 'two', .true.) /
  data mod_partial(3:4) / inner_t(3, 3.5, 'three', .true.), &
                          inner_t(4, 4.25, 'four', .false.) /

  ! 1-element derived-type array (exercises equal-value broadcast path)
  type(inner_t) :: mod_single(1)
  data mod_single / inner_t(99, 9.5, 'solo', .true.) /

  ! Scalar broadcast to fixed-size array component inside structure constructor
  type(outer_t) :: mod_bcast
  data mod_bcast / outer_t(inner_t(3, 4.0, 'bc', .false.), 8, 'xy') /

  ! Derived-type PARAMETER as a DATA value
  type(inner_t), parameter :: p_inner = inner_t(77, 7.5, 'param', .true.)
  type(inner_t) :: mod_from_param
  data mod_from_param / p_inner /

  ! Multi-dimensional derived-type arrays (whole-array and element DATA)
  type :: plain_t
    integer :: a
  end type plain_t
  type(plain_t) :: mod_mat(2, 2)
  data mod_mat / plain_t(11), plain_t(21), plain_t(12), plain_t(22) /
  type(plain_t) :: mod_mat_elem(2, 2)
  data mod_mat_elem(1, 2) / plain_t(99) /
  data mod_mat_elem(2, 1) / plain_t(88) /

  ! Nested derived-type component initialized with a structure constructor
  type(outer_t) :: mod_comp_arr(2)
  data mod_comp_arr(1)%info / inner_t(31, 3.25, 'c1', .true.) /
  data mod_comp_arr(2)%info / inner_t(32, 4.25, 'c2', .false.) /

end module data_33_mod
