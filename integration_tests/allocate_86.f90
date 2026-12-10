program allocate_86
! A failed ALLOCATE with STAT= of a polymorphic array with MOLD= of a
! polymorphic array, and of an unlimited polymorphic scalar with a
! character type-spec, assigns a positive value to the stat variable and
! leaves the object unallocated (#17300). Each request is so large that
! malloc fails at once, without committing any memory.
implicit none
type :: t
    integer :: i = 0
end type
type, extends(t) :: t2
    real(8) :: r(4)
end type
class(t), allocatable :: ca(:), mold(:)
class(*), allocatable :: ua(:)
class(*), allocatable :: u
integer(8) :: n
integer :: ierr

n = huge(n) / 64
allocate(t2 :: mold(2))

ierr = 0
allocate(ca(n), mold=mold, stat=ierr)
if (ierr <= 0) error stop "class array mold: stat not set"
if (allocated(ca)) error stop "class array mold: allocated"

ierr = 0
allocate(ua(n), mold=mold, stat=ierr)
if (ierr <= 0) error stop "unlimited polymorphic array mold: stat not set"
if (allocated(ua)) error stop "unlimited polymorphic array mold: allocated"

ierr = 0
allocate(character(len=n) :: u, stat=ierr)
if (ierr <= 0) error stop "character type-spec: stat not set"
if (allocated(u)) error stop "character type-spec: allocated"

! The same allocations succeed for a small size.
allocate(ca(3), mold=mold, stat=ierr)
if (ierr /= 0 .or. .not. allocated(ca)) error stop "class array mold: small"
if (size(ca) /= 3) error stop "class array mold: size"
select type (ca)
type is (t2)
class default
    error stop "class array mold: dynamic type"
end select
allocate(ua(4), mold=mold, stat=ierr)
if (ierr /= 0 .or. .not. allocated(ua)) error stop "unlimited polymorphic array mold: small"
if (size(ua) /= 4) error stop "unlimited polymorphic array mold: size"
allocate(character(len=5) :: u, stat=ierr)
if (ierr /= 0 .or. .not. allocated(u)) error stop "character type-spec: small"
select type (u)
type is (character(*))
    if (len(u) /= 5) error stop "character type-spec: len"
class default
    error stop "character type-spec: dynamic type"
end select
print *, "ok"
end program
