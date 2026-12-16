program c_string_trim_01
    implicit none

    character(5) :: s, t
    character(:), allocatable :: a
    character(5), allocatable :: b
    integer :: n

    ! Basic trim assigned to fixed-length string (pads with spaces)
    s = "ab   "
    t = trim(s)
    if (t /= "ab   ") error stop 1
    if (len_trim(t) /= 2) error stop 2

    ! trim assigned to deferred-length allocatable string
    a = trim(s)
    if (len(a) /= 2) error stop 3
    if (a /= "ab") error stop 4

    ! Leading spaces preserved, trailing spaces removed
    s = "  a  "
    a = trim(s)
    if (len(a) /= 3) error stop 5
    if (a /= "  a") error stop 6

    ! No trailing spaces
    s = "abcde"
    a = trim(s)
    if (len(a) /= 5) error stop 7
    if (a /= "abcde") error stop 8

    ! All spaces -> empty string
    s = "     "
    a = trim(s)
    if (len(a) /= 0) error stop 9
    if (a /= "") error stop 10
    if (len(trim(s)) /= 0) error stop 11

    ! trim in expressions
    s = "hi   "
    if (len(trim(s)) /= 2) error stop 12
    a = trim(s)
    if (len(a) /= 2) error stop 13
    if (a /= "hi") error stop 14

    ! Explicit allocate/deallocate of deferred-length allocatable string
    if (allocated(a)) deallocate(a)
    n = 4
    allocate(character(len=n) :: a)
    if (.not. allocated(a)) error stop 16
    if (len(a) /= 4) error stop 17
    a = "test"
    if (a /= "test") error stop 18
    deallocate(a)
    if (allocated(a)) error stop 19

    ! Zero length in allocate
    n = 0
    allocate(character(len=n) :: a)
    if (.not. allocated(a)) error stop 20
    if (len(a) /= 0) error stop 21
    deallocate(a)

    ! Explicit allocate/deallocate of fixed-length allocatable string
    allocate(b)
    if (.not. allocated(b)) error stop 22
    if (len(b) /= 5) error stop 23
    b = "xy"
    if (b /= "xy   ") error stop 24
    deallocate(b)
    if (allocated(b)) error stop 25

    ! Assumed-length dummy argument
    call check_trim("xyz   ")

    print *, "ok"
contains

    subroutine check_trim(str)
        character(*), intent(in) :: str
        character(:), allocatable :: r
        r = trim(str)
        if (len(r) /= 3) error stop 27
        if (r /= "xyz") error stop 28
        if (len_trim(str) /= 3) error stop 29
    end subroutine

end program
