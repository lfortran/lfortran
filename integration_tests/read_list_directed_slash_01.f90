! List-directed READ from an external file terminated by a slash into
! scalars, implied-do, whole arrays, and array sections (#18538).
module read_list_directed_slash_01_m
    implicit none
contains
    subroutine read_real_record(record, mode, a, ios)
        character(len=*), intent(in) :: record, mode
        real, intent(out) :: a(3)
        integer, intent(out) :: ios
        real :: b(5)
        integer :: u, i

        a = -1.0
        b = -1.0
        open(newunit=u, status='scratch', form='formatted')
        write(u, '(a)') record
        rewind(u)
        select case (mode)
        case ('scalars')
            read(u, *, iostat=ios) a(1), a(2), a(3)
        case ('implied-do')
            read(u, *, iostat=ios) (a(i), i = 1, 3)
        case ('whole array')
            read(u, *, iostat=ios) a
        case ('array section')
            read(u, *, iostat=ios) a(1:3)
        case ('strided section')
            read(u, *, iostat=ios) b(1:5:2)
            a = b(1:5:2)
            if (b(2) /= -1.0 .or. b(4) /= -1.0) error stop 10
        case default
            error stop 99
        end select
        close(u)
    end subroutine

    subroutine read_int_record(record, mode, a, ios)
        character(len=*), intent(in) :: record, mode
        integer, intent(out) :: a(3)
        integer, intent(out) :: ios
        integer :: u

        a = -1
        open(newunit=u, status='scratch', form='formatted')
        write(u, '(a)') record
        rewind(u)
        select case (mode)
        case ('whole array')
            read(u, *, iostat=ios) a
        case ('array section')
            read(u, *, iostat=ios) a(1:3)
        case default
            error stop 98
        end select
        close(u)
    end subroutine
end module

program read_list_directed_slash_01
    use read_list_directed_slash_01_m
    implicit none
    character(len=15), parameter :: rmodes(5) = [character(len=15) :: &
        'scalars', 'implied-do', 'whole array', 'array section', 'strided section']
    character(len=8), parameter :: rrecords(3) = [character(len=8) :: &
        '5., 6. /', '5. 6./', '/']
    real, parameter :: rexpected(3, 3) = reshape( &
        [5.0, 6.0, -1.0, 5.0, 6.0, -1.0, -1.0, -1.0, -1.0], [3, 3])
    character(len=13), parameter :: imodes(2) = [character(len=13) :: &
        'whole array', 'array section']
    character(len=8), parameter :: irecords(3) = [character(len=8) :: &
        '10, 20 /', '10 20/', '/']
    integer, parameter :: iexpected(3, 3) = reshape( &
        [10, 20, -1, 10, 20, -1, -1, -1, -1], [3, 3])
    real :: ra(3)
    integer :: ia(3)
    integer :: ir, im, ios

    do ir = 1, size(rrecords)
        do im = 1, size(rmodes)
            call read_real_record(trim(rrecords(ir)), trim(rmodes(im)), ra, ios)
            if (ios /= 0) error stop 1
            if (any(ra /= rexpected(:, ir))) error stop 2
        end do
    end do

    do ir = 1, size(irecords)
        do im = 1, size(imodes)
            call read_int_record(trim(irecords(ir)), trim(imodes(im)), ia, ios)
            if (ios /= 0) error stop 3
            if (any(ia /= iexpected(:, ir))) error stop 4
        end do
    end do

    print *, "ok"
end program
