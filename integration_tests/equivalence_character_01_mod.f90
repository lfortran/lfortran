module equivalence_character_01_m
    ! EQUIVALENCE of module variables of type character with other types
    implicit none
    private
    ! The characters fill half of the storage of the reals.
    character(4) :: label(9)
    real(8) :: number(9)
    equivalence (number(1), label(1))
    integer, public :: after(40) = 7
    public :: check_private

    character(8), public :: names(3)
    integer, public :: words(6), first
    real(8), public :: values(3)
    equivalence (names(1), words(1), values(1)), (first, words(1))

    ! No variable contains the other one.
    character(10), public :: text
    integer, public :: codes(3)
    equivalence (text, codes(2))

    character(4), public :: tag
    integer, public :: itag
    equivalence (tag, itag)

    ! Initial values
    character(4), public :: greeting(2)
    integer, public :: igreeting(2)
    equivalence (igreeting(1), greeting(1))
    data greeting /'Hell', 'o, w'/

    ! Characters only
    character(4), public :: parts(3)
    character(12), public :: whole
    equivalence (whole, parts(1))
contains
    subroutine check_private()
        integer :: i
        character(36) :: line
        do i = 1, 9
            number(i) = i
        end do
        do i = 1, 9
            if (number(i) /= i) error stop 1
        end do
        if (any(after /= 7)) error stop 2
        label(3) = 'abcd'
        if (number(1) /= 1) error stop 3
        if (number(2) == 2) error stop 4
        write(line, '(9i4)') (i, i = 1, 9)
        read(line, '(9a4)') label
        if (label(1) /= '   1' .or. label(9) /= '   9') error stop 5
        if (number(1) /= transfer('   1   2', 1.d0)) error stop 6
        if (number(5) == 5) error stop 7
        if (number(6) /= 6) error stop 8
        if (label(9) // label(3) /= '   9   3') error stop 9
    end subroutine
end module
