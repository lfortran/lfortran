! STORAGE_SIZE of a derived type with character components must equal the
! distance between consecutive elements of an array of that type (#20613).
module storage_size_04_m
  use iso_c_binding, only: c_char, c_int
  implicit none

  type :: seg
    character(len=30) :: name
    real(8) :: time
  end type

  type :: seg_seq
    sequence
    character(len=30) :: name
    real(8) :: time
  end type

  type, bind(c) :: seg_c
    character(kind=c_char) :: tag(5)
    integer(c_int) :: n
  end type

  type :: names_t
    character(len=5) :: names(3)
    integer :: i
  end type

  type :: short_t
    character(len=1) :: c
    integer(1) :: b
  end type

  type :: outer_t
    integer :: k
    type(seg) :: inner
    type(seg) :: pair(2)
  end type

  type, extends(seg) :: labelled_seg
    character(len=3) :: label
  end type

  type :: dynamic_t
    character(len=:), allocatable :: s
    character(len=4), pointer :: p => null()
    integer :: i
  end type

  type :: tagged_t
    integer(8) :: a
    character(len=8) :: name
    integer(8) :: b
  end type

  type :: raw
    integer(8) :: w(3)
  end type

  type :: pl
    integer(8) :: a
    real(8) :: b
  end type

  type :: pl2
    real(8) :: x
    integer(8) :: y
  end type

  type :: alloc_t
    integer, allocatable :: x(:)
    integer :: k
  end type

  type :: nest_t
    type(alloc_t) :: in
    integer :: k
  end type

  type :: ptr_t
    integer, pointer :: p(:) => null()
    integer :: k
  end type

contains

  integer function stride(p, q)
    use iso_c_binding, only: c_ptr, c_intptr_t
    type(c_ptr), intent(in) :: p, q
    stride = int(transfer(q, 0_c_intptr_t) - transfer(p, 0_c_intptr_t))
  end function

  ! A TRANSFER between arrays of a type with an array pointer component does
  ! not make the result share the source's array descriptors
  subroutine transfer_pointer_components()
    type(ptr_t) :: pa(3), pb(3)
    integer, target, save :: buf(2, 3)
    integer :: i
    do i = 1, 3
      buf(:, i) = i
      pa(i)%p => buf(:, i)
      pa(i)%k = 10*i
    end do
    pb = transfer(pa, pb)
    nullify(pa(1)%p)
    pa(2)%p => buf(:, 3)
    do i = 1, 3
      if (pb(i)%k /= 10*i) error stop 33
      if (.not. associated(pb(i)%p)) error stop 34
      if (any(pb(i)%p /= i)) error stop 35
    end do
  end subroutine

end module

program storage_size_04
  use iso_c_binding, only: c_loc
  use iso_fortran_env, only: int8
  use storage_size_04_m
  implicit none
  type(seg), target :: a(3)
  type(seg_seq), target :: b(2)
  type(seg_c), target :: c(2)
  type(names_t), target :: d(2)
  type(short_t), target :: e(2)
  type(outer_t), target :: f(2)
  type(labelled_seg), target :: g(2)
  type(dynamic_t), target :: h(2)
  type(tagged_t) :: t
  type(raw) :: r(2)
  type(seg) :: s(2), sm(1), sa(3)
  character(len=2*storage_size(a)/8) :: str
  type(pl) :: p(3)
  type(pl2) :: q(4)
  type(pl2), allocatable :: qa(:)
  type(alloc_t) :: ua(3), ub(3)
  type(nest_t) :: na(2), nb(2)
  integer(int8), allocatable :: bytes(:)
  character(len=8), allocatable :: chunks(:)
  integer :: n, es, i

  n = stride(c_loc(a(1)), c_loc(a(2)))
  print *, storage_size(a(1))/8, n
  if (storage_size(a(1))/8 /= n) error stop 1
  if (storage_size(a)/8 /= n) error stop 2

  n = stride(c_loc(b(1)), c_loc(b(2)))
  print *, storage_size(b(1))/8, n
  if (storage_size(b(1))/8 /= n) error stop 3

  n = stride(c_loc(c(1)), c_loc(c(2)))
  print *, storage_size(c(1))/8, n
  if (storage_size(c(1))/8 /= n) error stop 4

  n = stride(c_loc(d(1)), c_loc(d(2)))
  print *, storage_size(d(1))/8, n
  if (storage_size(d(1))/8 /= n) error stop 5

  n = stride(c_loc(e(1)), c_loc(e(2)))
  print *, storage_size(e(1))/8, n
  if (storage_size(e(1))/8 /= n) error stop 6

  n = stride(c_loc(f(1)), c_loc(f(2)))
  print *, storage_size(f(1))/8, n
  if (storage_size(f(1))/8 /= n) error stop 7
  if (storage_size(f(1)%inner) /= storage_size(a(1))) error stop 8
  if (storage_size(f(1)%pair)/8 /= &
      stride(c_loc(f(1)%pair(1)), c_loc(f(1)%pair(2)))) error stop 9

  n = stride(c_loc(g(1)), c_loc(g(2)))
  print *, storage_size(g(1))/8, n
  if (storage_size(g(1))/8 /= n) error stop 10

  n = stride(c_loc(h(1)), c_loc(h(2)))
  print *, storage_size(h(1))/8, n
  if (storage_size(h(1))/8 /= n) error stop 11

  ! TRANSFER sizes its results from the same element size
  es = storage_size(a)/8
  n = size(transfer(a, [0_int8]))
  if (n /= size(a)*es) error stop 12
  if (size(transfer(a(1), [0_int8])) /= es) error stop 13
  ! and copies the elements at that stride: `time` is the last 8 bytes of
  ! each element, whether `name` is stored inline or as a descriptor
  a%name = "x"
  a%time = [1.5d0, 2.5d0, 3.5d0]
  allocate(bytes(n))
  bytes = transfer(a, bytes)
  do i = 1, size(a)
    if (transfer(bytes(i*es-7:i*es), 0d0) /= a(i)%time) error stop 14
  end do

  ! A scalar of the type sliced into a CHARACTER array covers all its bytes,
  ! so the last element holds the trailing integer(8) component
  t%a = 1
  t%name = "hello"
  t%b = 2
  n = size(transfer(t, [character(len=8) ::]))
  if (n*8 < storage_size(t)/8) error stop 16
  allocate(chunks(n))
  chunks = transfer(t, chunks)
  if (transfer(chunks(n), 0_8) /= 2) error stop 17

  ! A whole-array TRANSFER of equal-sized elements into a contiguous array of
  ! a derived type copies the bytes as a whole: it does not assign element by
  ! element, which would treat the transferred bytes as the components (such
  ! as string descriptors) of the result type. It is done only where `raw`
  ! and `seg` have the same size, which depends on the layout of `name`. The
  ! bytes of `name` come from `s` itself, so the round trip gives back its
  ! strings
  if (storage_size(r) == storage_size(s)) then
    s%name = ["pp", "qq"]
    r = transfer(s, r)
    r(1)%w(3) = transfer(1.5d0, 0_8)
    r(2)%w(3) = transfer(2.5d0, 0_8)
    s = transfer(r, sm)
    if (any(s%time /= [1.5d0, 2.5d0])) error stop 18
    if (s(1)%name /= "pp" .or. s(2)%name /= "qq") error stop 18
  end if

  ! The same holds for plain derived types of equal size, into a contiguous
  ! section, a strided section and an allocatable array
  p%a = [1, 2, 3]
  p%b = [1d0, 2d0, 3d0]
  q%x = -1
  q(1:3) = transfer(p, q)
  if (any(q(1:3)%y /= transfer(p%b, [1_8]))) error stop 19
  if (any(transfer(q(1:3)%x, [1_8]) /= p%a)) error stop 20
  if (q(4)%x /= -1) error stop 21
  q(2:4:2) = transfer(p(1:2), q)
  if (q(2)%y /= transfer(1d0, 1_8)) error stop 22
  if (q(4)%y /= transfer(2d0, 1_8)) error stop 23
  if (q(3)%y /= transfer(3d0, 1_8)) error stop 24
  allocate(qa(3))
  qa = transfer(p, qa)
  if (any(qa%y /= transfer(p%b, [1_8]))) error stop 25

  ! A TRANSFER between arrays of the same type with a character component
  ! copies the components: the result does not share the source's strings
  a%name = ["aa", "bb", "cc"]
  sa = transfer(a, sa)
  if (any(sa%name /= a%name) .or. any(sa%time /= a%time)) error stop 26
  a(1)%name = "zz"
  if (sa(1)%name /= "aa") error stop 27
  sa(1:3:2) = transfer(a(2:3), sa)
  if (sa(1)%name /= "bb" .or. sa(3)%name /= "cc") error stop 28

  ! A CHARACTER source holding two elements gives them back at the stride
  str = transfer(a(1:2), str)
  if (size(transfer(str, s)) /= 2) error stop 29
  s = transfer(str, s)
  if (any(s%time /= a(1:2)%time)) error stop 30

  ! Nor does it share the buffers of allocatable components, also inside a
  ! nested component: the source can deallocate them afterwards
  do i = 1, 3
    allocate(ua(i)%x(2))
    ua(i)%x = i
    ua(i)%k = 10*i
  end do
  ub = transfer(ua, ub)
  do i = 1, 3
    if (ub(i)%k /= 10*i) error stop 31
  end do
  deallocate(ua(1)%x)
  do i = 1, 2
    allocate(na(i)%in%x(2))
    na(i)%in%x = i
    na(i)%in%k = i
    na(i)%k = 2*i
  end do
  nb = transfer(na, nb)
  do i = 1, 2
    if (nb(i)%k /= 2*i .or. nb(i)%in%k /= i) error stop 32
  end do
  deallocate(na(1)%in%x)
  call transfer_pointer_components()
  call transfer_pointer_components()

  print *, "ok"
end program
