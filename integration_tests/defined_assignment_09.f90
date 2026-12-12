! A defined assignment `x1 = x2` passes `(x2)`, a value, as the second
! argument (F2023 15.4.3.4.3), so `b = b` must not see the first argument
! change through the second one (#16095). Not labelled gfortran: GFortran
! passes `x2` itself when it may share storage with `x1`.
module defined_assignment_09_m
  implicit none
  type :: base
    integer :: k = 0
  end type

  type :: box
    integer, allocatable :: v(:)
    integer :: n = 0
  contains
    procedure :: assign_box
    procedure :: assign_int
    generic :: assignment(=) => assign_box, assign_int
  end type

  type :: poly_box
    class(base), allocatable :: v
  contains
    procedure :: assign_poly
    generic :: assignment(=) => assign_poly
  end type
contains
  subroutine assign_box(lhs, rhs)
    class(box), intent(inout) :: lhs
    class(box), intent(in) :: rhs
    if (allocated(lhs%v)) deallocate(lhs%v)
    lhs%n = -1
    allocate(lhs%v, source=rhs%v)
    lhs%n = rhs%n
  end subroutine

  subroutine assign_int(lhs, n)
    class(box), intent(inout) :: lhs
    integer, intent(in) :: n
    lhs%n = 0
    lhs%n = n + 1
  end subroutine

  subroutine assign_poly(lhs, rhs)
    class(poly_box), intent(inout) :: lhs
    class(poly_box), intent(in) :: rhs
    if (allocated(lhs%v)) deallocate(lhs%v)
    allocate(lhs%v, source=rhs%v)
  end subroutine

  subroutine self_assign(x)
    class(box), intent(inout) :: x
    x = x
  end subroutine
end module

module defined_assignment_09_plain_m
  implicit none
  type :: plain
    integer, allocatable :: v(:)
  end type

  interface assignment(=)
    module procedure assign_plain
  end interface
contains
  subroutine assign_plain(lhs, rhs)
    type(plain), intent(inout) :: lhs
    type(plain), intent(in) :: rhs
    if (allocated(lhs%v)) deallocate(lhs%v)
    allocate(lhs%v, source=rhs%v)
  end subroutine

  subroutine check_plain()
    type(plain) :: q
    allocate(q%v, source=[4, 5])
    q = q
    if (.not. allocated(q%v)) error stop 13
    if (any(q%v /= [4, 5])) error stop 14
  end subroutine
end module

! A substring or a complex part of the target is a part of it too.
module defined_assignment_09_part_m
  implicit none
  type :: text
    character(:), allocatable :: s
  contains
    procedure :: from_str
    generic :: assignment(=) => from_str
  end type

  type :: number
    complex :: c = (0.0, 0.0)
  contains
    procedure :: from_real
    generic :: assignment(=) => from_real
  end type
contains
  subroutine from_str(lhs, s)
    class(text), intent(inout) :: lhs
    character(*), intent(in) :: s
    if (allocated(lhs%s)) deallocate(lhs%s)
    lhs%s = s // "!"
  end subroutine

  subroutine from_real(lhs, r)
    class(number), intent(inout) :: lhs
    real, intent(in) :: r
    lhs%c = (0.0, 0.0)
    lhs%c = cmplx(r, 2 * r)
  end subroutine

  subroutine check_parts()
    type(text) :: t
    type(number) :: z
    t%s = "hi"
    t = t%s(1:2)
    if (t%s /= "hi!") error stop 15
    t = t%s(2:3)
    if (t%s /= "i!!") error stop 16
    z%c = (3.0, 5.0)
    z = z%c%re
    if (abs(z%c - (3.0, 6.0)) > 1e-6) error stop 17
    z = z%c%im
    if (abs(z%c - (6.0, 12.0)) > 1e-6) error stop 18
  end subroutine
end module

! The value of a defined assignment is not finalized: a reference counted
! handle keeps the right count when it is assigned to itself or from a
! pointer or a TARGET, and the final subroutine is called only for the
! variables that go out of scope.
module defined_assignment_09_final_m
  implicit none
  integer :: nfinal = 0
  type :: handle
    integer, pointer :: cnt => null()
  contains
    procedure :: assign_handle
    generic :: assignment(=) => assign_handle
    final :: release
  end type

  type :: counted
    integer, allocatable :: v(:)
  contains
    procedure :: assign_counted
    generic :: assignment(=) => assign_counted
    final :: count_final
  end type

  type(handle), save :: keep
contains
  subroutine assign_handle(lhs, rhs)
    class(handle), intent(inout) :: lhs
    class(handle), intent(in) :: rhs
    integer, pointer :: old
    old => lhs%cnt
    if (associated(rhs%cnt)) rhs%cnt = rhs%cnt + 1
    lhs%cnt => rhs%cnt
    if (associated(old)) then
      old = old - 1
      if (old == 0) deallocate(old)
    end if
  end subroutine

  subroutine release(x)
    type(handle), intent(inout) :: x
    if (associated(x%cnt)) then
      x%cnt = x%cnt - 1
      if (x%cnt == 0) deallocate(x%cnt)
      nullify(x%cnt)
    end if
  end subroutine

  subroutine assign_counted(lhs, rhs)
    class(counted), intent(inout) :: lhs
    class(counted), intent(in) :: rhs
    if (allocated(lhs%v)) deallocate(lhs%v)
    if (allocated(rhs%v)) allocate(lhs%v, source=rhs%v)
  end subroutine

  subroutine count_final(x)
    type(counted), intent(inout) :: x
    nfinal = nfinal + 1
  end subroutine

  subroutine use_handles()
    type(handle) :: h
    type(handle), pointer :: hp
    type(handle), target :: t
    h = keep
    if (keep%cnt /= 2) error stop 19
    h = h
    if (keep%cnt /= 2) error stop 20
    t = keep
    if (keep%cnt /= 3) error stop 21
    hp => t
    h = hp
    if (keep%cnt /= 3) error stop 22
    h = t
    if (keep%cnt /= 3) error stop 23
  end subroutine

  subroutine use_counted()
    type(counted) :: b, c
    integer :: i
    allocate(b%v, source=[1, 2, 3])
    nfinal = 0
    c = b
    b = b
    do i = 1, 3
      b = b
    end do
    if (nfinal /= 0) error stop 24
    if (any(b%v /= [1, 2, 3])) error stop 25
    if (any(c%v /= [1, 2, 3])) error stop 26
  end subroutine

  subroutine check_final()
    integer :: i
    allocate(keep%cnt)
    keep%cnt = 1
    do i = 1, 2
      call use_handles()
      if (keep%cnt /= 1) error stop 27
    end do
    deallocate(keep%cnt)
    call use_counted()
    if (nfinal /= 2) error stop 28
  end subroutine
end module

! Self-assignment on polymorphic FINAL entities, components with type-bound
! assignment(=), and extended types overriding a parent assignment(=) must
! neither invoke FINAL on the temporary nor invoke component/parent
! assignment(=) when copying into the temporary.
module defined_assignment_09_poly_comp_m
  implicit none
  integer :: nfinal = 0
  integer :: n_inner_assign = 0
  integer :: n_parent_assign = 0

  type :: base_f
    integer :: id = 0
  contains
    procedure :: assign_base
    generic :: assignment(=) => assign_base
  end type

  type, extends(base_f) :: ext_fin
    integer, allocatable :: v(:)
    integer, pointer :: cnt => null()
  contains
    procedure :: assign_base => assign_ext
    final :: release_ext
  end type

  type :: wrap_poly
    class(base_f), allocatable :: item
  contains
    procedure :: assign_wrap
    generic :: assignment(=) => assign_wrap
  end type

  type :: wrap_upoly
    class(*), allocatable :: item
  contains
    procedure :: assign_upoly
    generic :: assignment(=) => assign_upoly
  end type

  type :: inner
    integer :: val = 0
    integer, allocatable :: arr(:)
  contains
    procedure :: assign_inner
    generic :: assignment(=) => assign_inner
  end type

  type :: outer
    type(inner) :: c
  contains
    procedure :: assign_outer
    generic :: assignment(=) => assign_outer
  end type

  type :: parent_t
    integer :: p = 0
    integer, allocatable :: pv(:)
  contains
    procedure :: assign_parent
    generic :: assignment(=) => assign_parent
  end type

  type, extends(parent_t) :: child_t
    integer :: q = 0
  contains
    procedure :: assign_parent => assign_child
  end type
contains
  subroutine assign_base(lhs, rhs)
    class(base_f), intent(inout) :: lhs
    class(base_f), intent(in) :: rhs
    lhs%id = rhs%id
  end subroutine

  subroutine assign_ext(lhs, rhs)
    class(ext_fin), intent(inout) :: lhs
    class(base_f), intent(in) :: rhs
    integer, pointer :: old
    select type (rhs)
    type is (ext_fin)
      old => lhs%cnt
      if (associated(rhs%cnt)) rhs%cnt = rhs%cnt + 1
      lhs%cnt => rhs%cnt
      lhs%id = rhs%id
      if (allocated(lhs%v)) deallocate(lhs%v)
      if (allocated(rhs%v)) allocate(lhs%v, source=rhs%v)
      if (associated(old)) then
        old = old - 1
        if (old == 0) deallocate(old)
      end if
    end select
  end subroutine

  subroutine release_ext(x)
    type(ext_fin), intent(inout) :: x
    nfinal = nfinal + 1
    if (associated(x%cnt)) then
      x%cnt = x%cnt - 1
      if (x%cnt == 0) deallocate(x%cnt)
      nullify(x%cnt)
    end if
  end subroutine

  subroutine assign_wrap(lhs, rhs)
    class(wrap_poly), intent(inout) :: lhs
    class(wrap_poly), intent(in) :: rhs
    if (allocated(lhs%item)) deallocate(lhs%item)
    if (allocated(rhs%item)) then
      select type (r => rhs%item)
      type is (ext_fin)
        allocate(lhs%item, source=r)
      end select
      select type (l => lhs%item)
      type is (ext_fin)
        if (associated(l%cnt)) l%cnt = l%cnt + 1
      end select
    end if
  end subroutine

  subroutine assign_upoly(lhs, rhs)
    class(wrap_upoly), intent(inout) :: lhs
    class(wrap_upoly), intent(in) :: rhs
    if (allocated(lhs%item)) deallocate(lhs%item)
    if (allocated(rhs%item)) then
      select type (r => rhs%item)
      type is (ext_fin)
        allocate(lhs%item, source=r)
      end select
      select type (l => lhs%item)
      type is (ext_fin)
        if (associated(l%cnt)) l%cnt = l%cnt + 1
      end select
    end if
  end subroutine

  subroutine assign_inner(lhs, rhs)
    class(inner), intent(inout) :: lhs
    class(inner), intent(in) :: rhs
    n_inner_assign = n_inner_assign + 1
    lhs%val = rhs%val + 100
  end subroutine

  elemental subroutine assign_outer(lhs, rhs)
    class(outer), intent(inout) :: lhs
    class(outer), intent(in) :: rhs
    lhs%c%val = rhs%c%val
    if (allocated(rhs%c%arr)) lhs%c%arr = rhs%c%arr
  end subroutine

  subroutine assign_parent(lhs, rhs)
    class(parent_t), intent(inout) :: lhs
    class(parent_t), intent(in) :: rhs
    n_parent_assign = n_parent_assign + 1
    lhs%p = rhs%p + 100
  end subroutine

  subroutine assign_child(lhs, rhs)
    class(child_t), intent(inout) :: lhs
    class(parent_t), intent(in) :: rhs
    select type (rhs)
    type is (child_t)
      if (allocated(lhs%pv)) deallocate(lhs%pv)
      if (allocated(rhs%pv)) allocate(lhs%pv, source=rhs%pv)
      lhs%p = rhs%p
      lhs%q = rhs%q
    end select
  end subroutine

  subroutine check_poly_comp_self()
    integer, pointer :: refc
    class(base_f), allocatable :: a
    type(wrap_poly) :: w
    type(wrap_upoly) :: u
    type(outer) :: o, oa(2)
    type(child_t) :: ch
    integer :: i

    allocate(refc)
    refc = 1
    allocate(ext_fin :: a)
    select type (a)
    type is (ext_fin)
      a%id = 7
      allocate(a%v, source=[1, 2, 3])
      a%cnt => refc
      refc = refc + 1
    end select
    allocate(ext_fin :: w%item)
    select type (x => w%item)
    type is (ext_fin)
      x%id = 8
      allocate(x%v, source=[4, 5])
      x%cnt => refc
      refc = refc + 1
    end select
    allocate(ext_fin :: u%item)
    select type (x => u%item)
    type is (ext_fin)
      x%id = 9
      allocate(x%v, source=[6, 7])
      x%cnt => refc
      refc = refc + 1
    end select

    o%c%val = 5
    allocate(o%c%arr, source=[1, 2])
    oa(1)%c%val = 10
    allocate(oa(1)%c%arr, source=[3, 4])
    oa(2)%c%val = 20
    allocate(oa(2)%c%arr, source=[5, 6])
    ch%p = 3
    ch%q = 9
    allocate(ch%pv, source=[11, 12])

    nfinal = 0
    n_inner_assign = 0
    n_parent_assign = 0
    do i = 1, 3
      a = a
      w = w
      u = u
      o = o
      oa = oa
      ch = ch
    end do
    if (nfinal /= 6) error stop 29
    if (refc /= 4) error stop 30
    if (n_inner_assign /= 0) error stop 31
    if (n_parent_assign /= 0) error stop 32
    if (o%c%val /= 5 .or. any(o%c%arr /= [1, 2])) error stop 33
    if (oa(1)%c%val /= 10 .or. oa(2)%c%val /= 20) error stop 34
    if (ch%p /= 3 .or. ch%q /= 9 .or. any(ch%pv /= [11, 12])) error stop 35

    deallocate(a, w%item, u%item)
    if (refc /= 1) error stop 36
    if (nfinal /= 9) error stop 37
    deallocate(refc)
  end subroutine
end module

module defined_assignment_09_fixed_arr_m
  use defined_assignment_09_poly_comp_m, only: inner, n_inner_assign
  implicit none
  type :: outer_f
    type(inner) :: c
  end type

  interface assignment(=)
    module procedure assign_outer_fixed_arr
  end interface
contains
  subroutine assign_outer_fixed_arr(lhs, rhs)
    type(outer_f), intent(inout) :: lhs(2)
    type(outer_f), intent(in) :: rhs(2)
    integer :: i
    do i = 1, 2
      lhs(i)%c%val = rhs(3 - i)%c%val
    end do
  end subroutine

  subroutine check_fixed_arr_self()
    type(outer_f) :: fa(2)
    integer :: i
    fa(1)%c%val = 10
    allocate(fa(1)%c%arr, source=[1, 2])
    fa(2)%c%val = 20
    allocate(fa(2)%c%arr, source=[3, 4])
    n_inner_assign = 0
    do i = 1, 3
      fa = fa
    end do
    if (n_inner_assign /= 0) error stop 38
    if (fa(1)%c%val /= 20 .or. fa(2)%c%val /= 10) error stop 39
  end subroutine
end module

! Self-assignment on polymorphic arrays holding extensions (with allocatable
! components and FINAL) and on arrays of FINAL structs (1D/2D, elemental FINAL,
! overlapping sections, and arrays of polymorphic wrappers).
module defined_assignment_09_poly_arr_m
  implicit none
  integer :: nfinal_pa = 0

  type :: pbox
    integer, allocatable :: v(:)
  contains
    procedure :: assign_pbox
    generic :: assignment(=) => assign_pbox
  end type

  type, extends(pbox) :: epbox
    integer :: e = 0
    integer, pointer :: cnt => null()
  contains
    final :: fin_epbox
  end type

  type :: pholder
    class(pbox), allocatable :: items(:)
    integer :: seen = 0
  contains
    procedure :: assign_from_items
    generic :: assignment(=) => assign_from_items
  end type
contains
  impure elemental subroutine fin_epbox(x)
    type(epbox), intent(inout) :: x
    nfinal_pa = nfinal_pa + 1
    if (associated(x%cnt)) then
      x%cnt = x%cnt - 1
      if (x%cnt == 0) deallocate(x%cnt)
      nullify(x%cnt)
    end if
  end subroutine

  elemental subroutine assign_pbox(lhs, rhs)
    class(pbox), intent(inout) :: lhs
    class(pbox), intent(in) :: rhs
    if (allocated(lhs%v)) deallocate(lhs%v)
    if (allocated(rhs%v)) allocate(lhs%v, source=rhs%v)
    select type (lhs)
    type is (epbox)
      select type (rhs)
      type is (epbox)
        lhs%e = rhs%e
      end select
    end select
  end subroutine

  subroutine assign_from_items(lhs, rhs)
    class(pholder), intent(inout) :: lhs
    class(pbox), intent(in) :: rhs(:)
    integer :: i
    if (allocated(lhs%items)) deallocate(lhs%items)
    lhs%seen = 0
    select type (rhs)
    type is (epbox)
      do i = 1, size(rhs)
        lhs%seen = lhs%seen + rhs(i)%e
        if (allocated(rhs(i)%v)) lhs%seen = lhs%seen + sum(rhs(i)%v)
      end do
    end select
  end subroutine

  subroutine self_poly_arr(x)
    class(pbox), intent(inout) :: x(:)
    integer :: i
    do i = 1, 3
      x = x
    end do
  end subroutine

  subroutine check_poly_arr_self()
    type(epbox) :: ea(2)
    type(pbox) :: ba(2)
    class(pbox), allocatable :: pa(:)
    type(pholder) :: h
    integer, pointer :: refc
    integer :: i

    allocate(refc)
    refc = 1
    allocate(ba(1)%v, source=[1, 2])
    allocate(ba(2)%v, source=[3, 4])
    call self_poly_arr(ba)
    if (any(ba(1)%v /= [1, 2]) .or. any(ba(2)%v /= [3, 4])) error stop 40

    allocate(ea(1)%v, source=[5]); ea(1)%e = 10; ea(1)%cnt => refc; refc = refc + 1
    allocate(ea(2)%v, source=[6]); ea(2)%e = 20; ea(2)%cnt => refc; refc = refc + 1
    nfinal_pa = 0
    call self_poly_arr(ea)
    if (nfinal_pa /= 0 .or. refc /= 3) error stop 41
    if (any(ea(1)%v /= [5]) .or. ea(1)%e /= 10) error stop 42
    if (any(ea(2)%v /= [6]) .or. ea(2)%e /= 20) error stop 43

    allocate(epbox :: pa(3))
    select type (pa)
    type is (epbox)
      do i = 1, 3
        allocate(pa(i)%v, source=[i, i + 10])
        pa(i)%e = i * 100
        pa(i)%cnt => refc
        refc = refc + 1
      end do
    end select
    do i = 1, 2
      pa(1:2) = pa(2:3)
    end do
    select type (pa)
    type is (epbox)
      if (pa(1)%e /= 300 .or. any(pa(1)%v /= [3, 13])) error stop 44
      if (pa(2)%e /= 300 .or. any(pa(2)%v /= [3, 13])) error stop 45
    class default
      error stop 46
    end select
    if (nfinal_pa /= 0 .or. refc /= 6) error stop 47
    deallocate(pa)
    if (nfinal_pa /= 3 .or. refc /= 3) error stop 48

    allocate(epbox :: h%items(2))
    select type (x => h%items)
    type is (epbox)
      allocate(x(1)%v, source=[1, 2]); x(1)%e = 10
      allocate(x(2)%v, source=[3, 4]); x(2)%e = 20
    end select
    h = h%items
    if (h%seen /= 40) error stop 49

    ! Release ea's refc references cleanly before deallocating refc
    ea(1)%cnt => null(); ea(2)%cnt => null()
    refc = refc - 2
    if (refc /= 1) error stop 50
    deallocate(refc)
  end subroutine
end module

module defined_assignment_09_arr_final_m
  implicit none
  integer :: nfinal_s = 0, nfinal_1d = 0, nfinal_2d = 0, nfinal_elem = 0

  type :: item_r
    integer :: val = 0
    integer, allocatable :: v(:)
  contains
    procedure :: assign_item_r
    generic :: assignment(=) => assign_item_r
    final :: fin_s, fin_1d, fin_2d
  end type

  type :: item_e
    integer :: val = 0
    integer, allocatable :: v(:)
  contains
    procedure :: assign_item_e
    generic :: assignment(=) => assign_item_e
    final :: fin_elem
  end type
contains
  elemental subroutine assign_item_r(lhs, rhs)
    class(item_r), intent(inout) :: lhs
    class(item_r), intent(in) :: rhs
    lhs%val = rhs%val
    if (allocated(lhs%v)) deallocate(lhs%v)
    if (allocated(rhs%v)) allocate(lhs%v, source=rhs%v)
  end subroutine

  subroutine fin_s(x)
    type(item_r), intent(inout) :: x
    nfinal_s = nfinal_s + 1
  end subroutine

  subroutine fin_1d(x)
    type(item_r), intent(inout) :: x(:)
    nfinal_1d = nfinal_1d + 1
  end subroutine

  subroutine fin_2d(x)
    type(item_r), intent(inout) :: x(:,:)
    nfinal_2d = nfinal_2d + 1
  end subroutine

  elemental subroutine assign_item_e(lhs, rhs)
    class(item_e), intent(inout) :: lhs
    class(item_e), intent(in) :: rhs
    lhs%val = rhs%val
    if (allocated(lhs%v)) deallocate(lhs%v)
    if (allocated(rhs%v)) allocate(lhs%v, source=rhs%v)
  end subroutine

  impure elemental subroutine fin_elem(x)
    type(item_e), intent(inout) :: x
    nfinal_elem = nfinal_elem + 1
  end subroutine

  subroutine run_arr_final_self()
    type(item_r) :: a(3), b(2, 2)
    type(item_e) :: e(3)
    integer :: i, j

    do i = 1, 3
      a(i)%val = i * 10
      allocate(a(i)%v, source=[i, i + 1])
      e(i)%val = i * 10
      allocate(e(i)%v, source=[i, i + 1])
    end do
    do j = 1, 2
      do i = 1, 2
        b(i, j)%val = i * 10 + j
        allocate(b(i, j)%v, source=[i, j])
      end do
    end do

    nfinal_s = 0; nfinal_1d = 0; nfinal_2d = 0; nfinal_elem = 0
    do i = 1, 3
      a = a
      a(1:2) = a(2:3)
      a(2:1:-1) = a(1:2)
      b = b
      e = e
      e(1:2) = e(2:3)
    end do
    if (nfinal_s /= 0 .or. nfinal_1d /= 0 .or. nfinal_2d /= 0 .or. nfinal_elem /= 0) error stop 51
    if (a(1)%val /= 30 .or. a(2)%val /= 20 .or. a(3)%val /= 30) error stop 52
    if (b(2, 2)%val /= 22) error stop 53
    if (e(1)%val /= 30 .or. e(2)%val /= 30) error stop 54
  end subroutine

  subroutine check_arr_final_self()
    call run_arr_final_self()
    if (nfinal_s /= 0 .or. nfinal_1d /= 1 .or. nfinal_2d /= 1 .or. nfinal_elem /= 3) error stop 55
  end subroutine
end module

module defined_assignment_09_arr_wrap_m
  use defined_assignment_09_poly_comp_m, only: ext_fin, nfinal
  implicit none

  type :: arr_wrap_u
    class(*), allocatable :: item
  end type

  interface assignment(=)
    module procedure assign_arr_wrap_u
  end interface
contains
  subroutine assign_arr_wrap_u(lhs, rhs)
    type(arr_wrap_u), intent(inout) :: lhs(:)
    type(arr_wrap_u), intent(in) :: rhs(:)
    integer :: i
    do i = 1, size(lhs)
      if (allocated(lhs(i)%item)) deallocate(lhs(i)%item)
      if (allocated(rhs(i)%item)) then
        select type (r => rhs(i)%item)
        type is (ext_fin)
          allocate(lhs(i)%item, source=r)
        end select
        select type (l => lhs(i)%item)
        type is (ext_fin)
          if (associated(l%cnt)) l%cnt = l%cnt + 1
        end select
      end if
    end do
  end subroutine

  subroutine check_arr_wrap_u_self()
    integer, pointer :: refc
    type(arr_wrap_u) :: wu(2)
    integer :: i

    allocate(refc)
    refc = 1
    do i = 1, 2
      allocate(ext_fin :: wu(i)%item)
      select type (x => wu(i)%item)
      type is (ext_fin)
        x%id = i + 10
        x%cnt => refc
        refc = refc + 1
      end select
    end do
    nfinal = 0
    do i = 1, 3
      wu = wu
    end do
    if (nfinal /= 6 .or. refc /= 3) error stop 56
    deallocate(wu(1)%item, wu(2)%item)
    if (nfinal /= 8 .or. refc /= 1) error stop 57
    deallocate(refc)
  end subroutine
end module

program defined_assignment_09
  use defined_assignment_09_m
  use defined_assignment_09_plain_m, only: check_plain
  use defined_assignment_09_part_m, only: check_parts
  use defined_assignment_09_final_m, only: check_final
  use defined_assignment_09_poly_comp_m, only: check_poly_comp_self
  use defined_assignment_09_fixed_arr_m, only: check_fixed_arr_self
  use defined_assignment_09_poly_arr_m, only: check_poly_arr_self
  use defined_assignment_09_arr_final_m, only: check_arr_final_self
  use defined_assignment_09_arr_wrap_m, only: check_arr_wrap_u_self
  implicit none
  type(box) :: b, c, a(2)
  type(poly_box) :: p

  allocate(b%v, source=[1, 2, 3])
  b%n = 3
  b = b
  if (.not. allocated(b%v)) error stop 1
  if (any(b%v /= [1, 2, 3])) error stop 2
  if (b%n /= 3) error stop 3

  b = b%n
  if (b%n /= 4) error stop 4

  call self_assign(b)
  if (any(b%v /= [1, 2, 3])) error stop 5
  if (b%n /= 4) error stop 6

  c = b
  if (any(c%v /= [1, 2, 3])) error stop 7
  if (c%n /= 4) error stop 8

  a(1) = b
  a(1) = a(1)
  if (any(a(1)%v /= [1, 2, 3])) error stop 9
  a(2) = a(1)
  if (any(a(2)%v /= [1, 2, 3])) error stop 10

  allocate(p%v, source=base(42))
  p = p
  if (.not. allocated(p%v)) error stop 11
  if (p%v%k /= 42) error stop 12

  call check_plain()
  call check_parts()
  call check_final()
  call check_poly_comp_self()
  call check_fixed_arr_self()
  call check_poly_arr_self()
  call check_arr_final_self()
  call check_arr_wrap_u_self()
  print *, "ok"
end program
