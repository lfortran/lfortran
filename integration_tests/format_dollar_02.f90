module format_dollar_02_m
    implicit none
    type :: item
        integer :: i
    contains
        procedure :: write_item
        generic :: write(formatted) => write_item
    end type
contains
    ! Writes to standard output while its parent statement writes to a file.
    subroutine write_item(dtv, unit, iotype, v_list, iostat, iomsg)
        class(item), intent(in) :: dtv
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        character(10) :: f
        iostat = 0
        f = '(a,i0,$)'
        print '(a,i0,$)', ' p', dtv%i
        print f, ' q', dtv%i
        write(*, f) ' w', dtv%i
        write(unit, '(i3)') dtv%i
    end subroutine
end module

! The `$` edit descriptor on standard output, also from a defined output
! procedure of a statement that writes to another unit.
program format_dollar_02
    use, intrinsic :: iso_c_binding, only: c_char, c_null_char
    use format_dollar_02_m
    implicit none
    interface
        subroutine redirect_stdout_to_file(path) bind(c)
            import :: c_char
            character(kind=c_char), intent(in) :: path(*)
        end subroutine
    end interface
    character(*), parameter :: path = 'format_dollar_02_output.txt'
    character(20) :: f
    character(40) :: line
    type(item) :: x
    integer :: u

    call redirect_stdout_to_file(path // c_null_char)
    f = '(2i3,$)'
    write(*, f) 1, 2
    print f, 3, 4
    write(6, trim(f)) 5, 6
    print '(a)', '|'

    x%i = 5
    open(newunit=u, status='scratch', action='readwrite')
    write(u, '(dt)') x
    write(u, '(dt)') x
    print '(a)', '|'
    flush(6)
    rewind(u)
    read(u, '(a)') line
    if (line /= '  5') error stop
    close(u)

    open(newunit=u, file=path, status='old', action='read')
    read(u, '(a)') line
    if (line /= '  1  2  3  4  5  6|') error stop
    read(u, '(a)') line
    if (line /= ' p5 q5 w5 p5 q5 w5|') error stop
    close(u)
end program
