! INTENT(OUT) dummies of len PDTs: non-len components with default
! initialization are reinitialized on entry (15.5.2.4, 7.5.4.6) for scalar,
! array and OPTIONAL dummies (present and absent), with assumed and constant
! len.
module pdt_len_24_m
    implicit none

    type :: buf(n)
        integer, len :: n
        integer :: count = -1
        logical :: valid = .false.
        integer :: data(n)
    end type

contains

    subroutine reset(x)
        type(buf(*)), intent(out) :: x
        if (x%count /= -1) error stop "reset: count not reinitialized"
        if (x%valid) error stop "reset: valid not reinitialized"
        x%data = 0
    end subroutine

    subroutine reset_all(x)
        type(buf(*)), intent(out) :: x(:)
        integer :: i
        do i = 1, size(x)
            if (x(i)%count /= -1) error stop "reset_all: count"
            if (x(i)%valid) error stop "reset_all: valid"
            x(i)%data = i
        end do
    end subroutine

    subroutine maybe(x, did)
        type(buf(*)), intent(out), optional :: x
        logical, intent(out) :: did
        did = present(x)
        if (present(x)) then
            if (x%count /= -1) error stop "maybe: count"
            x%count = x%n
        end if
    end subroutine

    subroutine maybe3(x)
        type(buf(3)), intent(out), optional :: x
        if (present(x)) then
            if (x%valid) error stop "maybe3: valid"
            x%valid = .true.
        end if
    end subroutine

end module

program pdt_len_24
    use pdt_len_24_m
    implicit none
    type(buf(5)) :: a, arr(3)
    type(buf(3)) :: b
    logical :: did
    integer :: i

    a%count = 42
    a%valid = .true.
    a%data = 7
    call reset(a)
    if (a%count /= -1 .or. a%valid) error stop "a not reset"
    if (any(a%data /= 0)) error stop "a%data"

    do i = 1, 3
        arr(i)%count = 100 + i
        arr(i)%valid = .true.
    end do
    call reset_all(arr)
    if (any(arr%count /= -1)) error stop "arr%count"
    if (arr(3)%data(5) /= 3) error stop "arr(3)%data"

    b%count = 9
    call maybe(b, did)
    if (.not. did) error stop "maybe(b) not present"
    if (b%count /= 3) error stop "b%count"
    call maybe(did=did)
    if (did) error stop "maybe() present"
    b%valid = .false.
    call maybe3(b)
    if (.not. b%valid) error stop "maybe3(b)"
    call maybe3()
    print *, "ok"
end program
