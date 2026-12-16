! A defined assignment `x1 = x2` evaluates `(x2)` as a value (F2023 15.4.3.4.3):
! materializing the value copy when `x2` is a POINTER or TARGET must never
! invoke user FINAL subroutines on the temporary (including for polymorphic
! values and polymorphic allocatable components) and must never invoke
! component or parent type-bound assignment(=).
module defined_assignment_12_poly_m
  implicit none
  integer :: nfinal = 0

  type :: base
    integer :: id = 0
  contains
    procedure :: assign_base
    generic :: assignment(=) => assign_base
  end type

  type, extends(base) :: ext_handle
    integer, pointer :: cnt => null()
  contains
    procedure :: assign_base => assign_ext
    final :: release_ext
  end type

  type :: wrap_poly
    class(base), allocatable :: item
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

  type :: box_any
    integer :: seen = 0
  contains
    procedure :: assign_any
    generic :: assignment(=) => assign_any
  end type

  type(ext_handle), save :: keep
contains
  subroutine assign_base(lhs, rhs)
    class(base), intent(inout) :: lhs
    class(base), intent(in) :: rhs
    lhs%id = rhs%id
  end subroutine

  subroutine assign_ext(lhs, rhs)
    class(ext_handle), intent(inout) :: lhs
    class(base), intent(in) :: rhs
    integer, pointer :: old
    select type (rhs)
    type is (ext_handle)
      old => lhs%cnt
      if (associated(rhs%cnt)) rhs%cnt = rhs%cnt + 1
      lhs%cnt => rhs%cnt
      lhs%id = rhs%id
      if (associated(old)) then
        old = old - 1
        if (old == 0) deallocate(old)
      end if
    end select
  end subroutine

  subroutine release_ext(x)
    type(ext_handle), intent(inout) :: x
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
      type is (ext_handle)
        allocate(lhs%item, source=r)
      end select
      select type (l => lhs%item)
      type is (ext_handle)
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
      type is (ext_handle)
        allocate(lhs%item, source=r)
      end select
      select type (l => lhs%item)
      type is (ext_handle)
        if (associated(l%cnt)) l%cnt = l%cnt + 1
      end select
    end if
  end subroutine

  subroutine assign_any(lhs, rhs)
    class(box_any), intent(inout) :: lhs
    class(*), intent(in) :: rhs
    select type (rhs)
    type is (ext_handle)
      lhs%seen = rhs%cnt
    end select
  end subroutine

  subroutine test_poly_ptr()
    class(base), allocatable :: a
    class(base), pointer :: hp
    type(ext_handle), target :: t
    integer :: i
    allocate(ext_handle :: a)
    a = keep
    t = keep
    if (keep%cnt /= 3) error stop 1
    hp => t
    do i = 1, 3
      a = hp
      if (keep%cnt /= 3) error stop 2
    end do
  end subroutine

  subroutine test_upoly_val()
    type(box_any) :: b
    class(*), allocatable, target :: u
    integer :: i
    allocate(ext_handle :: u)
    select type (u)
    type is (ext_handle)
      keep%cnt = keep%cnt + 1
      u%cnt => keep%cnt
    end select
    do i = 1, 3
      b = u
      if (b%seen /= 2) error stop 5
    end do
  end subroutine

  subroutine test_wrap_poly()
    type(wrap_poly) :: w1
    type(wrap_poly), target :: w2
    integer :: i
    allocate(ext_handle :: w2%item)
    select type (v => w2%item)
    type is (ext_handle)
      keep%cnt = keep%cnt + 1
      v%cnt => keep%cnt
    end select
    do i = 1, 3
      w1 = w2
      if (keep%cnt /= 3) error stop 8
    end do
  end subroutine

  subroutine test_wrap_upoly()
    type(wrap_upoly) :: b1
    type(wrap_upoly), target :: b2
    integer :: i
    allocate(ext_handle :: b2%item)
    select type (v => b2%item)
    type is (ext_handle)
      keep%cnt = keep%cnt + 1
      v%cnt => keep%cnt
    end select
    do i = 1, 3
      b1 = b2
      if (keep%cnt /= 3) error stop 11
    end do
  end subroutine

  subroutine check_poly_final()
    allocate(keep%cnt)
    keep%cnt = 1

    nfinal = 0
    call test_poly_ptr()
    if (keep%cnt /= 1) error stop 3
    if (nfinal /= 2) error stop 4

    nfinal = 0
    call test_upoly_val()
    if (keep%cnt /= 1) error stop 6
    if (nfinal /= 1) error stop 7

    nfinal = 0
    call test_wrap_poly()
    if (keep%cnt /= 1) error stop 9
    ! w1%item deallocated on iterations 2 and 3 (2 finals) + w1 and w2 at scope exit (2 finals)
    if (nfinal /= 4) error stop 10

    nfinal = 0
    call test_wrap_upoly()
    if (keep%cnt /= 1) error stop 12
    if (nfinal /= 4) error stop 13

    deallocate(keep%cnt)
  end subroutine
end module

module defined_assignment_12_comp_m
  implicit none
  integer :: n_inner_assign = 0
  integer :: n_parent_assign = 0

  type :: inner
    integer :: val = 0
  contains
    procedure :: assign_inner
    generic :: assignment(=) => assign_inner
  end type

  type :: outer
    type(inner) :: c
    integer :: x = 0
  contains
    procedure :: assign_outer
    generic :: assignment(=) => assign_outer
  end type

  type :: parent_t
    integer :: p = 0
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
    lhs%x = rhs%x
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
      lhs%p = rhs%p
      lhs%q = rhs%q
    end select
  end subroutine

  subroutine check_comp_and_parent()
    type(outer) :: o1, a(2)
    type(outer), target :: o2, b(2)
    type(child_t) :: ch1
    type(child_t), target :: ch2
    integer :: i

    o2%c%val = 5
    o2%x = 7
    b(1)%c%val = 5
    b(2)%c%val = 6
    ch2%p = 3
    ch2%q = 9

    n_inner_assign = 0
    n_parent_assign = 0
    do i = 1, 3
      o1 = o2
      a = b
      ch1 = ch2
    end do
    if (o1%c%val /= 5 .or. o1%x /= 7) error stop 14
    if (a(1)%c%val /= 5 .or. a(2)%c%val /= 6) error stop 15
    if (n_inner_assign /= 0) error stop 16
    if (ch1%p /= 3 .or. ch1%q /= 9) error stop 17
    if (n_parent_assign /= 0) error stop 18
  end subroutine
end module

! Polymorphic arrays (class(T) holding an extension and class(*) holding
! intrinsic or FINAL types) must preserve their dynamic type and not invoke
! FINAL on the temporary copy across loops, pointers, and sections.
module defined_assignment_12_poly_arr_m
  implicit none
  integer :: nfinal_arr = 0

  type :: pbase
    integer :: id = 0
  end type

  type, extends(pbase) :: pext
    integer :: extra = 0
    integer, allocatable :: v(:)
    integer, pointer :: cnt => null()
  contains
    final :: fin_pext
  end type

  type :: sink_poly_1d
    integer :: seen = 0
  contains
    procedure :: assign_poly_1d
    generic :: assignment(=) => assign_poly_1d
  end type

  type :: sink_poly_2d
    integer :: seen = 0
  contains
    procedure :: assign_poly_2d
    generic :: assignment(=) => assign_poly_2d
  end type

  type :: sink_upoly_1d
    integer :: seen = 0
    integer :: ordered = 0
    integer :: n = 0
  contains
    procedure :: assign_upoly_1d
    generic :: assignment(=) => assign_upoly_1d
  end type

  type :: sink_upoly_2d
    integer :: seen = 0
    integer :: n1 = 0
    integer :: n2 = 0
  contains
    procedure :: assign_upoly_2d
    generic :: assignment(=) => assign_upoly_2d
  end type
contains
  impure elemental subroutine fin_pext(x)
    type(pext), intent(inout) :: x
    nfinal_arr = nfinal_arr + 1
    if (associated(x%cnt)) then
      x%cnt = x%cnt - 1
      if (x%cnt == 0) deallocate(x%cnt)
      nullify(x%cnt)
    end if
  end subroutine

  subroutine assign_poly_1d(lhs, rhs)
    class(sink_poly_1d), intent(inout) :: lhs
    class(pbase), intent(in) :: rhs(:)
    integer :: i
    lhs%seen = 0
    select type (rhs)
    type is (pbase)
      do i = 1, size(rhs)
        lhs%seen = lhs%seen + rhs(i)%id
      end do
    type is (pext)
      do i = 1, size(rhs)
        lhs%seen = lhs%seen + rhs(i)%id + rhs(i)%extra
        if (allocated(rhs(i)%v)) lhs%seen = lhs%seen + sum(rhs(i)%v)
      end do
    end select
  end subroutine

  subroutine assign_poly_2d(lhs, rhs)
    class(sink_poly_2d), intent(inout) :: lhs
    class(pbase), intent(in) :: rhs(:,:)
    integer :: i, j
    lhs%seen = 0
    select type (rhs)
    type is (pext)
      do j = 1, size(rhs, 2)
        do i = 1, size(rhs, 1)
          lhs%seen = lhs%seen + rhs(i, j)%id + rhs(i, j)%extra
        end do
      end do
    end select
  end subroutine

  subroutine assign_upoly_1d(lhs, rhs)
    class(sink_upoly_1d), intent(inout) :: lhs
    class(*), intent(in) :: rhs(:)
    integer :: i
    lhs%seen = 0
    lhs%ordered = 0
    lhs%n = size(rhs)
    select type (rhs)
    type is (integer)
      lhs%seen = sum(rhs)
      do i = 1, size(rhs)
        lhs%ordered = lhs%ordered * 10 + rhs(i) / 10
      end do
    type is (pext)
      do i = 1, size(rhs)
        lhs%seen = lhs%seen + rhs(i)%id + rhs(i)%extra
        if (associated(rhs(i)%cnt)) lhs%seen = lhs%seen + rhs(i)%cnt
      end do
    end select
  end subroutine

  subroutine assign_upoly_2d(lhs, rhs)
    class(sink_upoly_2d), intent(inout) :: lhs
    class(*), intent(in) :: rhs(:,:)
    lhs%seen = 0
    lhs%n1 = size(rhs, 1)
    lhs%n2 = size(rhs, 2)
    select type (rhs)
    type is (integer)
      lhs%seen = sum(rhs)
    end select
  end subroutine

  subroutine check_poly_arrays()
    type(sink_poly_1d) :: b1
    type(sink_poly_2d) :: b2
    type(sink_upoly_1d) :: bu
    type(sink_upoly_2d) :: bu2
    class(pbase), allocatable, target :: p(:), p2(:,:), z(:)
    class(pbase), pointer :: ptr(:)
    class(*), allocatable, target :: u(:), u2(:,:)
    class(*), allocatable :: u_nt(:)
    class(*), pointer :: uptr(:)
    integer :: idx2(2), idx5(5), idx_c(2)
    integer, allocatable :: idx0(:)
    integer, pointer :: refc
    integer :: i, j

    allocate(pbase :: p(2))
    p(1)%id = 10
    p(2)%id = 20
    do i = 1, 3
      b1 = p
      if (b1%seen /= 30) error stop 19
    end do
    deallocate(p)

    allocate(refc)
    refc = 1
    allocate(pext :: p(3))
    select type (p)
    type is (pext)
      do i = 1, 3
        p(i)%id = i
        p(i)%extra = i * 10
        allocate(p(i)%v, source=[i, i + 1])
        p(i)%cnt => refc
        refc = refc + 1
      end do
    end select
    allocate(idx0(0))
    idx2 = [3, 1]
    idx5 = [3, 1, 2, 1, 3]
    ptr => p
    nfinal_arr = 0
    do i = 1, 3
      b1 = p
      if (b1%seen /= 81) error stop 20
      b1 = ptr
      if (b1%seen /= 81) error stop 21
      b1 = p(2:3)
      if (b1%seen /= 67) error stop 22
      b1 = p(idx2)
      if (b1%seen /= 54) error stop 52
      b1 = p(idx5)
      if (b1%seen /= 135) error stop 53
      b1 = p(idx0)
      if (b1%seen /= 0) error stop 54
    end do
    if (nfinal_arr /= 0) error stop 23
    if (refc /= 4) error stop 24
    deallocate(p)
    if (nfinal_arr /= 3) error stop 25
    if (refc /= 1) error stop 26

    allocate(pext :: p2(2, 2))
    select type (p2)
    type is (pext)
      do j = 1, 2
        do i = 1, 2
          p2(i, j)%id = i
          p2(i, j)%extra = j * 10
        end do
      end do
    end select
    do i = 1, 3
      b2 = p2
      if (b2%seen /= 66) error stop 27
    end do
    deallocate(p2)

    allocate(pext :: p2(3, 2))
    select type (p2)
    type is (pext)
      do j = 1, 2
        do i = 1, 3
          p2(i, j)%id = i
          p2(i, j)%extra = j * 10
          p2(i, j)%cnt => refc
          refc = refc + 1
        end do
      end do
    end select
    idx2 = [3, 1]
    idx_c = [2, 1]
    nfinal_arr = 0
    do i = 1, 3
      b2 = p2(idx2, :)
      if (b2%seen /= 68) error stop 55
      b2 = p2(:, idx_c)
      if (b2%seen /= 102) error stop 56
    end do
    if (nfinal_arr /= 0 .or. refc /= 7) error stop 57
    deallocate(p2)
    if (nfinal_arr /= 6 .or. refc /= 1) error stop 58

    allocate(pext :: z(0))
    do i = 1, 2
      b1 = z
      if (b1%seen /= 0) error stop 28
    end do
    deallocate(z)

    allocate(u, source=[10, 20, 30, 40])
    allocate(u_nt, source=[10, 20, 30, 40])
    uptr => u
    idx2 = [4, 2]
    idx5 = [3, 1, 2, 1, 4]
    do i = 1, 3
      bu = u
      if (bu%seen /= 100 .or. bu%ordered /= 1234) error stop 29
      bu = uptr
      if (bu%seen /= 100 .or. bu%ordered /= 1234) error stop 30
      bu = u(2:3)
      if (bu%seen /= 50 .or. bu%ordered /= 23) error stop 31
      bu = u(idx2)
      if (bu%n /= 2 .or. bu%seen /= 60 .or. bu%ordered /= 42) error stop 59
      bu = u_nt(idx2)
      if (bu%n /= 2 .or. bu%seen /= 60 .or. bu%ordered /= 42) error stop 60
      bu = u(idx5)
      if (bu%n /= 5 .or. bu%seen /= 110 .or. bu%ordered /= 31214) error stop 61
      bu = u(idx0)
      if (bu%n /= 0 .or. bu%seen /= 0) error stop 62
    end do
    deallocate(u, u_nt)

    allocate(integer :: u2(3, 2))
    select type (u2)
    type is (integer)
      u2 = reshape([1, 2, 3, 10, 20, 30], [3, 2])
    end select
    idx2 = [3, 1]
    idx_c = [2, 1]
    idx5 = [3, 1, 2, 1, 3]
    do i = 1, 3
      bu2 = u2(idx2, :)
      if (bu2%n1 /= 2 .or. bu2%n2 /= 2 .or. bu2%seen /= 44) error stop 63
      bu2 = u2(:, idx_c)
      if (bu2%n1 /= 3 .or. bu2%n2 /= 2 .or. bu2%seen /= 66) error stop 64
      bu2 = u2(idx5, :)
      if (bu2%n1 /= 5 .or. bu2%n2 /= 2 .or. bu2%seen /= 110) error stop 65
      bu2 = u2(idx0, :)
      if (bu2%n1 /= 0 .or. bu2%n2 /= 2 .or. bu2%seen /= 0) error stop 66
    end do
    deallocate(u2)

    allocate(pext :: u(2))
    select type (u)
    type is (pext)
      u(1)%id = 1; u(1)%extra = 10; u(1)%cnt => refc; refc = refc + 1
      u(2)%id = 2; u(2)%extra = 20; u(2)%cnt => refc; refc = refc + 1
    end select
    idx2 = [2, 1]
    nfinal_arr = 0
    do i = 1, 3
      bu = u
      if (bu%seen /= 39) error stop 32
      bu = u(idx2)
      if (bu%seen /= 39) error stop 67
    end do
    if (nfinal_arr /= 0) error stop 33
    if (refc /= 3) error stop 34
    deallocate(u)
    if (nfinal_arr /= 2) error stop 35
    if (refc /= 1) error stop 36
    deallocate(refc, idx0)
  end subroutine
end module

module defined_assignment_12_elem_poly_m
  implicit none
  type :: ebase
    integer :: id = 0
  end type

  type, extends(ebase) :: eext
    integer :: extra = 0
  end type

  interface assignment(=)
    module procedure copy_ebase
  end interface
contains
  elemental subroutine copy_ebase(lhs, rhs)
    class(ebase), intent(inout) :: lhs
    class(ebase), intent(in) :: rhs
    lhs%id = rhs%id + 10
    select type (lhs)
    type is (eext)
      select type (rhs)
      type is (eext)
        lhs%extra = rhs%extra + 100
      end select
    end select
  end subroutine

  subroutine check_elem_poly_array()
    class(ebase), allocatable :: a(:)
    class(ebase), allocatable, target :: b(:)
    integer :: i
    allocate(eext :: a(2), b(2))
    select type (b)
    type is (eext)
      b(1)%id = 1; b(1)%extra = 2
      b(2)%id = 3; b(2)%extra = 4
    end select
    do i = 1, 3
      a = b
    end do
    select type (a)
    type is (eext)
      if (a(1)%id /= 11 .or. a(1)%extra /= 102) error stop 37
      if (a(2)%id /= 13 .or. a(2)%extra /= 104) error stop 38
    class default
      error stop 39
    end select
  end subroutine
end module

! Arrays of FINAL structs (rank-specific 1D/2D FINAL, elemental FINAL, and
! arrays of structs with polymorphic FINAL components) must not call FINAL on
! the temporary value copy.
module defined_assignment_12_arr_final_m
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

  subroutine run_arr_final()
    type(item_r) :: a(3), b(2, 2)
    type(item_r), target :: t(3), t2(2, 2)
    type(item_e) :: e(3)
    type(item_e), target :: te(3)
    integer :: i, j

    do i = 1, 3
      t(i)%val = i * 10
      allocate(t(i)%v, source=[i, i + 1])
      te(i)%val = i * 20
      allocate(te(i)%v, source=[i, i + 2])
    end do
    do j = 1, 2
      do i = 1, 2
        t2(i, j)%val = i * 10 + j
        allocate(t2(i, j)%v, source=[i, j])
      end do
    end do

    nfinal_s = 0; nfinal_1d = 0; nfinal_2d = 0; nfinal_elem = 0
    do i = 1, 3
      a = t
      b = t2
      e = te
    end do
    if (nfinal_s /= 0 .or. nfinal_1d /= 0 .or. nfinal_2d /= 0 .or. nfinal_elem /= 0) error stop 40
    if (a(3)%val /= 30 .or. any(a(3)%v /= [3, 4])) error stop 41
    if (b(2, 2)%val /= 22 .or. any(b(2, 2)%v /= [2, 2])) error stop 42
    if (e(2)%val /= 40 .or. any(e(2)%v /= [2, 4])) error stop 43
  end subroutine

  subroutine check_arr_final()
    call run_arr_final()
    ! a, t -> 2 calls to fin_1d; b, t2 -> 2 calls to fin_2d; e, te -> 6 calls to fin_elem
    if (nfinal_s /= 0) error stop 44
    if (nfinal_1d /= 2) error stop 45
    if (nfinal_2d /= 2) error stop 46
    if (nfinal_elem /= 6) error stop 47
  end subroutine
end module

module defined_assignment_12_arr_wrap_m
  use defined_assignment_12_poly_m, only: ext_handle, nfinal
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
        type is (ext_handle)
          allocate(lhs(i)%item, source=r)
        end select
        select type (l => lhs(i)%item)
        type is (ext_handle)
          if (associated(l%cnt)) l%cnt = l%cnt + 1
        end select
      end if
    end do
  end subroutine

  subroutine check_arr_wrap_u()
    integer, pointer :: refc
    type(arr_wrap_u) :: wu1(2)
    type(arr_wrap_u), target :: wu2(2)
    integer :: i

    allocate(refc)
    refc = 1
    do i = 1, 2
      allocate(ext_handle :: wu2(i)%item)
      select type (x => wu2(i)%item)
      type is (ext_handle)
        x%id = i + 10
        x%cnt => refc
        refc = refc + 1
      end select
    end do
    nfinal = 0
    do i = 1, 3
      wu1 = wu2
    end do
    ! Iterations 2 and 3 deallocate wu1(1:2)%item (4 finals total).
    if (nfinal /= 4) error stop 48
    if (refc /= 5) error stop 49
    deallocate(wu1(1)%item, wu1(2)%item, wu2(1)%item, wu2(2)%item)
    if (nfinal /= 8) error stop 50
    if (refc /= 1) error stop 51
    deallocate(refc)
  end subroutine
end module

program defined_assignment_12
  use defined_assignment_12_poly_m, only: check_poly_final
  use defined_assignment_12_comp_m, only: check_comp_and_parent
  use defined_assignment_12_poly_arr_m, only: check_poly_arrays
  use defined_assignment_12_elem_poly_m, only: check_elem_poly_array
  use defined_assignment_12_arr_final_m, only: check_arr_final
  use defined_assignment_12_arr_wrap_m, only: check_arr_wrap_u
  implicit none
  call check_poly_final()
  call check_comp_and_parent()
  call check_poly_arrays()
  call check_elem_poly_array()
  call check_arr_final()
  call check_arr_wrap_u()
  print *, "ok"
end program
