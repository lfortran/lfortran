program data_33
  use data_33_mod
  implicit none

  type :: simple_t
    integer :: a
  end type simple_t

  type(simple_t) :: prog_x, prog_arr(2)
  data prog_x / simple_t(1) /
  data prog_arr / simple_t(2), simple_t(3) /

  type(var_metadata) :: prog_meta(2)
  data prog_meta(1) / var_metadata('lat', var_type_surface, 'Latitude', 'deg') /
  data prog_meta(2) / var_metadata('lon', var_type_surface, 'Longitude', 'deg') /

  integer :: s_code, a1_code, a2_code, p1, b1
  character(len=8) :: s_tag

  ! Check module element-by-element metadata array (padding & truncation)
  if (metadata(1)%identifier /= 'latitude' // repeat(' ', 24)) error stop 1
  if (metadata(1)%var_type /= var_type_surface) error stop 2
  if (trim(metadata(1)%long_name) /= 'Gridbox latitude') error stop 3
  if (trim(metadata(1)%units) /= 'degrees') error stop 4

  if (trim(metadata(2)%identifier) /= 'longitude') error stop 5
  if (metadata(2)%var_type /= var_type_surface) error stop 6
  if (trim(metadata(2)%long_name) /= 'Gridbox longitude') error stop 7
  if (trim(metadata(2)%units) /= 'degrees_east') error stop 8

  if (trim(metadata(3)%identifier) /= 'land_frac') error stop 9
  if (metadata(3)%var_type /= var_type_surface) error stop 10
  if (trim(metadata(3)%long_name) /= 'Land fraction') error stop 11
  if (trim(metadata(3)%units) /= '1') error stop 12

  if (metadata(4)%identifier /= 'soil_temp_identifier_that_exceed') error stop 13
  if (metadata(4)%var_type /= var_type_soil) error stop 14
  if (trim(metadata(4)%long_name) /= 'Soil temperature') error stop 15
  if (trim(metadata(4)%units) /= 'K') error stop 16

  ! Check module scalar with nested struct & fixed-size arrays
  if (mod_scalar%info%code /= 7) error stop 17
  if (abs(mod_scalar%info%scale - 2.0) > 1.0e-6) error stop 18
  if (mod_scalar%info%tag /= 'ok      ') error stop 19
  if (.not. mod_scalar%info%active) error stop 20
  if (any(mod_scalar%dims /= [10, 20, 30])) error stop 21
  if (mod_scalar%labels(1) /= 'ab    ') error stop 22
  if (mod_scalar%labels(2) /= 'cd    ') error stop 23

  ! Check whole-array DATA
  if (mod_arr(1)%code /= 1 .or. abs(mod_arr(1)%scale - 1.5) > 1.0e-6) error stop 24
  if (trim(mod_arr(1)%tag) /= 'one' .or. .not. mod_arr(1)%active) error stop 25
  if (mod_arr(2)%code /= 2 .or. abs(mod_arr(2)%scale - 2.5) > 1.0e-6) error stop 26
  if (trim(mod_arr(2)%tag) /= 'two' .or. mod_arr(2)%active) error stop 27

  ! Check repeat counts
  if (mod_rep(1)%code /= 5 .or. mod_rep(2)%code /= 5 .or. mod_rep(3)%code /= 6) error stop 28
  if (trim(mod_rep(1)%tag) /= 'rep' .or. trim(mod_rep(2)%tag) /= 'rep') error stop 29
  if (trim(mod_rep(3)%tag) /= 'end') error stop 30

  ! Check implied-do DATA
  if (mod_idl(1)%code /= 9 .or. mod_idl(2)%code /= 9) error stop 31
  if (trim(mod_idl(1)%tag) /= 'idl' .or. trim(mod_idl(2)%tag) /= 'idl') error stop 32
  if (mod_idl(3)%code /= 10 .or. trim(mod_idl(3)%tag) /= 'three') error stop 33
  if (mod_idl(4)%code /= 11 .or. trim(mod_idl(4)%tag) /= 'four') error stop 34

  ! Check partial initialization and array section DATA
  if (mod_partial(2)%code /= 42 .or. abs(mod_partial(2)%scale - 4.5) > 1.0e-6 &
      .or. trim(mod_partial(2)%tag) /= 'two' .or. .not. mod_partial(2)%active) error stop 36
  if (mod_partial(3)%code /= 3 .or. abs(mod_partial(3)%scale - 3.5) > 1.0e-6 &
      .or. trim(mod_partial(3)%tag) /= 'three' .or. .not. mod_partial(3)%active) error stop 37
  if (mod_partial(4)%code /= 4 .or. abs(mod_partial(4)%scale - 4.25) > 1.0e-6 &
      .or. trim(mod_partial(4)%tag) /= 'four' .or. mod_partial(4)%active) error stop 38

  ! Check 1-element array and scalar-to-array-component broadcast
  if (mod_single(1)%code /= 99 .or. trim(mod_single(1)%tag) /= 'solo') error stop 39
  if (any(mod_bcast%dims /= [8, 8, 8])) error stop 40
  if (mod_bcast%labels(1) /= 'xy    ' .or. mod_bcast%labels(2) /= 'xy    ') error stop 41

  ! Check local SAVE semantics implied by DATA across two calls
  call bump_local_saved(s_code, s_tag, a1_code, a2_code)
  if (s_code /= 100 .or. s_tag /= 'init    ' .or. a1_code /= 200 .or. a2_code /= 200) error stop 42
  call bump_local_saved(s_code, s_tag, a1_code, a2_code)
  if (s_code /= 101 .or. s_tag /= 'mutated ' .or. a1_code /= 210 .or. a2_code /= 220) error stop 43

  ! Check program-level DATA
  if (prog_x%a /= 1 .or. prog_arr(1)%a /= 2 .or. prog_arr(2)%a /= 3) error stop 44
  if (trim(prog_meta(1)%identifier) /= 'lat' .or. trim(prog_meta(2)%identifier) /= 'lon') error stop 45

  ! Check PARAMETER value, mutating repeated string member without aliasing,
  ! 2D derived-type arrays, nested component DATA, and plain SAVE arrays
  if (mod_from_param%code /= 77 .or. mod_from_param%tag /= 'param   ') error stop 46
  mod_rep(1)%tag = 'changed'
  if (mod_rep(1)%tag /= 'changed ' .or. mod_rep(2)%tag /= 'rep     ') error stop 47
  if (mod_mat(1, 1)%a /= 11 .or. mod_mat(2, 1)%a /= 21 &
      .or. mod_mat(1, 2)%a /= 12 .or. mod_mat(2, 2)%a /= 22) error stop 48
  if (mod_mat_elem(1, 2)%a /= 99 .or. mod_mat_elem(2, 1)%a /= 88) error stop 49
  if (mod_comp_arr(1)%info%code /= 31 .or. mod_comp_arr(1)%info%tag /= 'c1      ') error stop 50
  if (mod_comp_arr(2)%info%code /= 32 .or. mod_comp_arr(2)%info%tag /= 'c2      ') error stop 51

  call bump_local_saved_plain(p1, b1)
  if (p1 /= 10 .or. b1 /= 50) error stop 52
  call bump_local_saved_plain(p1, b1)
  if (p1 /= 11 .or. b1 /= 55) error stop 53

  print *, "ok"

contains

  ! Local scalar and array derived types with SAVE implied by DATA
  subroutine bump_local_saved(s_code, s_tag, a1_code, a2_code)
    integer, intent(out) :: s_code, a1_code, a2_code
    character(len=8), intent(out) :: s_tag
    type(inner_t) :: loc_s
    type(inner_t) :: loc_a(2)
    integer :: k
    data loc_s / inner_t(100, 1.0, 'init', .true.) /
    data (loc_a(k), k = 1, 2) / 2*inner_t(200, 2.0, 'arr', .false.) /

    s_code = loc_s%code
    s_tag = loc_s%tag
    a1_code = loc_a(1)%code
    a2_code = loc_a(2)%code

    loc_s%code = loc_s%code + 1
    loc_s%tag = 'mutated'
    loc_a(1)%code = loc_a(1)%code + 10
    loc_a(2)%code = loc_a(2)%code + 20
  end subroutine bump_local_saved

  ! Local SAVE plain (no-string) derived-type array in subroutine and BLOCK
  subroutine bump_local_saved_plain(p1, b1)
    integer, intent(out) :: p1, b1
    type(plain_t) :: loc_p(2)
    data loc_p / plain_t(10), plain_t(20) /
    p1 = loc_p(1)%a
    loc_p(1)%a = loc_p(1)%a + 1
    block
      type(plain_t) :: blk_p(2)
      data blk_p / plain_t(50), plain_t(60) /
      b1 = blk_p(1)%a
      blk_p(1)%a = blk_p(1)%a + 5
    end block
  end subroutine bump_local_saved_plain

end program data_33
