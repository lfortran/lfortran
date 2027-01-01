module where_38_mod
  implicit none
  type :: bf
    integer :: c(4)
  end type
  type(bf), parameter :: ZERO = bf([0, 0, 0, 0])

  interface btest
    module procedure bf_btest
  end interface

  interface iand
    module procedure bf_iand
  end interface

  interface operator(==)
    module procedure bf_eq
  end interface
contains
  elemental logical function bf_btest(x, pos)
    type(bf), intent(in) :: x
    integer, intent(in) :: pos
    bf_btest = btest(x%c(1), pos)
  end function

  elemental type(bf) function bf_iand(a, b)
    type(bf), intent(in) :: a, b
    bf_iand%c = iand(a%c, b%c)
  end function

  elemental logical function bf_eq(a, b)
    type(bf), intent(in) :: a, b
    bf_eq = all(a%c == b%c)
  end function

  elemental type(bf) function bf_lookup(x)
    type(bf), intent(in) :: x
    integer, parameter :: tbl(3) = [10, 20, 30]
    bf_lookup%c = [tbl(x%c(1)), x%c(2), x%c(3), x%c(4)]
  end function
end module

program where_38
  use where_38_mod
  implicit none
  type :: mesh_t
    type(bf), allocatable :: mask(:)
  end type
  type(mesh_t) :: m
  type(bf) :: bm, target_bf, guarded(4)
  logical :: bc(6), gmask(4), gbc(4)
  logical, target :: bc_arr(6), gbc_arr(4)
  logical, pointer :: bc_ptr(:), gbc_ptr(:)
  integer :: tag(6)

  allocate(m%mask(6))
  ! Bit 0 indicates active boundary face; bits 1..3 indicate face sets.
  ! Index 1: bit0=1, bit1=0 -> active, iand(bm, mask) == ZERO (.true.)
  ! Index 2: bit0=1, bit1=1 -> active, iand(bm, mask) /= ZERO (.false.)
  ! Index 3: bit0=0, bit1=1 -> inactive (unchanged by WHERE)
  ! Index 4: bit0=1, c(2)=4 -> active, iand(bm, mask) /= ZERO (.false.)
  ! Index 5: bit0=1, c(2)=2 -> active, iand(bm, mask) == ZERO (.true.)
  ! Index 6: bit0=0, bit1=0 -> inactive (unchanged by WHERE)
  m%mask = [ &
    bf([1, 0, 0, 0]), &
    bf([3, 0, 0, 0]), &
    bf([2, 0, 0, 0]), &
    bf([1, 4, 0, 0]), &
    bf([1, 2, 0, 0]), &
    bf([0, 0, 0, 0])  &
  ]
  bm = bf([2, 4, 0, 0])

  ! 1. Direct nested elemental derived-type calls inside WHERE
  bc = [.true., .true., .true., .true., .false., .false.]
  where (bf_btest(m%mask, pos=0))
    bc = bc .and. bf_eq(bf_iand(bm, m%mask), ZERO)
  end where
  if (any(bc .neqv. [.true., .false., .true., .false., .false., .false.])) error stop 1

  ! 2. Generic overloaded btest/iand and defined operator(==) inside WHERE
  bc = [.true., .true., .true., .true., .false., .false.]
  where (btest(m%mask, pos=0))
    bc = bc .and. (iand(bm, m%mask) == ZERO)
  end where
  if (any(bc .neqv. [.true., .false., .true., .false., .false., .false.])) error stop 2

  ! 3. WHERE + masked ELSEWHERE + ELSEWHERE with defined operator(==)
  tag = 0
  bc = [.true., .true., .true., .true., .true., .true.]
  where (btest(m%mask, pos=0))
    bc = bc .and. (iand(bm, m%mask) == ZERO)
    tag = 1
  elsewhere (iand(bm, m%mask) == ZERO)
    bc = .false.
    tag = 2
  elsewhere
    tag = 3
  end where
  if (any(bc .neqv. [.true., .false., .true., .false., .true., .false.])) error stop 3
  if (any(tag /= [1, 1, 3, 1, 1, 2])) error stop 4

  ! 4. Nested elemental derived-type calls in the WHERE mask itself
  tag = 0
  where (bf_eq(bf_iand(bm, m%mask), ZERO))
    tag = 10
  elsewhere
    tag = 20
  end where
  if (any(tag /= [10, 20, 20, 20, 10, 10])) error stop 5

  tag = 0
  where (iand(bm, m%mask) == ZERO)
    tag = 11
  elsewhere
    tag = 22
  end where
  if (any(tag /= [11, 22, 22, 22, 11, 11])) error stop 6

  ! 5. Aliasing pointer LHS inside WHERE with nested elemental derived-type calls
  bc_arr = [.true., .true., .true., .true., .false., .false.]
  bc_ptr => bc_arr
  where (btest(m%mask, pos=0))
    bc_ptr = bc_ptr .and. bf_eq(bf_iand(bm, m%mask), ZERO)
  end where
  if (any(bc_arr .neqv. [.true., .false., .true., .false., .false., .false.])) error stop 7

  bc_arr = [.true., .true., .true., .true., .false., .false.]
  where (btest(m%mask, pos=0))
    bc_ptr = bc_ptr .and. (iand(bm, m%mask) == ZERO)
  end where
  if (any(bc_arr .neqv. [.true., .false., .true., .false., .false., .false.])) error stop 8

  ! 6. Nested elemental derived-type calls outside WHERE
  bc = [.true., .true., .true., .true., .false., .true.]
  bc = bc .and. bf_eq(bf_iand(bm, m%mask), ZERO)
  if (any(bc .neqv. [.true., .false., .false., .false., .false., .true.])) error stop 9

  bc = [.true., .true., .true., .true., .false., .true.]
  bc = bc .and. (iand(bm, m%mask) == ZERO)
  if (any(bc .neqv. [.true., .false., .false., .false., .false., .true.])) error stop 10

  ! 7. Derived-type array assignment inside WHERE
  where (btest(m%mask, pos=0))
    m%mask = iand(bm, m%mask)
  end where
  if (.not. (m%mask(1) == ZERO)) error stop 11
  if (any(m%mask(2)%c /= [2, 0, 0, 0])) error stop 12
  if (any(m%mask(3)%c /= [2, 0, 0, 0])) error stop 13
  if (any(m%mask(4)%c /= [0, 4, 0, 0])) error stop 14
  if (.not. (m%mask(5) == ZERO)) error stop 15
  if (.not. (m%mask(6) == ZERO)) error stop 16

  ! 8. Masked-out elements must not invoke elemental functions (F2018 10.2.3.2)
  target_bf = bf([20, 0, 0, 0])
  guarded = [bf([1, 0, 0, 0]), bf([0, 0, 0, 0]), bf([2, 0, 0, 0]), bf([0, 0, 0, 0])]
  gmask = [.true., .false., .true., .false.]
  gbc = .true.
  where (gmask)
    gbc = gbc .and. (bf_lookup(guarded) == target_bf)
  end where
  if (any(gbc .neqv. [.false., .true., .true., .true.])) error stop 17

  gbc_arr = .true.
  gbc_ptr => gbc_arr
  where (gmask)
    gbc_ptr = gbc_ptr .and. (bf_lookup(guarded) == target_bf)
  end where
  if (any(gbc_arr .neqv. [.false., .true., .true., .true.])) error stop 18

  print *, "ok"
end program
