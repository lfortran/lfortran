! REC= of integer kinds other than the default one
program direct_access_rec_kind_01
    implicit none
    integer(1) :: tiny_rec
    integer(2) :: short_rec(3)
    integer(8) :: long_rec
    integer(8), pointer :: ptr
    integer(8), allocatable :: alloc
    type :: position
        integer(2) :: before = 257_2
        integer(2) :: at = 6_2
        integer(2) :: after = 259_2
    end type
    type(position) :: place
    integer :: lu, k, length, got

    short_rec = [2_2, 513_2, 1025_2]
    inquire(iolength=length) k
    open(newunit=lu, status="scratch", access="direct", form="unformatted", recl=length)
    do k = 1, 12
        write(lu, rec=k) 100 + k
    end do

    tiny_rec = 1_1
    write(lu, rec=tiny_rec) 201
    call check(1, 201)
    read(lu, rec=tiny_rec) got
    if (got /= 201) error stop 1

    write(lu, rec=short_rec(1)) 202
    call check(2, 202)
    read(lu, rec=short_rec(1)) got
    if (got /= 202) error stop 2

    allocate(ptr, alloc)
    ptr = 4_8
    write(lu, rec=ptr) 204
    call check(4, 204)
    alloc = 5_8
    write(lu, rec=alloc) 205
    call check(5, 205)
    read(lu, rec=alloc) got
    if (got /= 205) error stop 3
    deallocate(ptr, alloc)

    write(lu, rec=place%at) 206
    call check(6, 206)

    call by_reference(7_8, 8_2)
    call check(7, 207)
    call check(8, 208)

    ! A variable that an optimizing compiler keeps in a register
    do long_rec = 9_8, 12_8
        write(lu, rec=long_rec) int(long_rec) + 200
    end do
    do long_rec = 1_8, 12_8
        read(lu, rec=long_rec) got
        if (long_rec == 3_8) then
            if (got /= 103) error stop 4
        else
            if (got /= 200 + long_rec) error stop 5
        end if
    end do
    close(lu)

    ! Formatted records
    open(newunit=lu, status="scratch", access="direct", form="formatted", recl=5)
    do long_rec = 1_8, 3_8
        write(lu, "(i5)", rec=long_rec) long_rec * 11
    end do
    read(lu, "(i5)", rec=short_rec(1)) got
    if (got /= 22) error stop 6
    close(lu)
    print *, "ok"

contains

    subroutine by_reference(first, second)
        integer(8), intent(in) :: first
        integer(2), intent(in) :: second
        write(lu, rec=first) 207
        write(lu, rec=second) 208
    end subroutine

    subroutine check(record, expected)
        integer, intent(in) :: record, expected
        integer :: value
        read(lu, rec=record) value
        if (value /= expected) then
            print *, record, value, expected
            error stop 7
        end if
    end subroutine

end program
