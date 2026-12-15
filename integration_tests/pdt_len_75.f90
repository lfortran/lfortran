! User-defined derived-type I/O on a kind+len parameterized type: formatted
! write and read procedures whose dtv has the len parameter assumed, one
! per kind value in the same generic, selected by kind; invoked by
! list-directed output and by DT edit descriptors with an iotype and v_list,
! for constant and run-time len values (12.6.4.8, C1237, 13.7.6).
module pdt_len_75_m
    implicit none
    type :: vec(k, n)
        integer, kind :: k
        integer, len :: n
        integer(k) :: a(n)
    end type
    interface write(formatted)
        module procedure write4, write8
    end interface
    interface read(formatted)
        module procedure read4
    end interface
contains
    integer function rt(n)
        integer, intent(in) :: n
        rt = n + command_argument_count()
    end function
    subroutine write4(dtv, unit, iotype, v_list, iostat, iomsg)
        class(vec(4, *)), intent(in) :: dtv
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        character(len=20) :: fmt
        integer :: w
        w = 2
        if (size(v_list) > 0) w = v_list(1)
        if (iotype == "LISTDIRECTED") then
            write(unit, '(a,i0,a)', iostat=iostat, iomsg=iomsg) "L", dtv%n, ":"
        else
            write(unit, '(a,i0,a)', iostat=iostat, iomsg=iomsg) iotype(3:), dtv%n, ":"
        end if
        if (iostat /= 0) return
        write(fmt, '(a,i0,a,i0,a)') "(", dtv%n, "i", w, ")"
        write(unit, fmt, iostat=iostat, iomsg=iomsg) dtv%a
    end subroutine
    subroutine write8(dtv, unit, iotype, v_list, iostat, iomsg)
        class(vec(8, *)), intent(in) :: dtv
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        write(unit, '(a,i0,a,i0)', iostat=iostat, iomsg=iomsg) "E", dtv%n, ":", sum(dtv%a)
    end subroutine
    subroutine read4(dtv, unit, iotype, v_list, iostat, iomsg)
        class(vec(4, *)), intent(inout) :: dtv
        integer, intent(in) :: unit
        character(*), intent(in) :: iotype
        integer, intent(in) :: v_list(:)
        integer, intent(out) :: iostat
        character(*), intent(inout) :: iomsg
        character(len=20) :: fmt
        write(fmt, '(a,i0,a,i0,a)') "(", dtv%n, "i", v_list(1), ")"
        read(unit, fmt, iostat=iostat, iomsg=iomsg) dtv%a
    end subroutine
    subroutine run(n)
        integer, intent(in) :: n
        type(vec(4, n)) :: x
        character(len=100) :: buf
        integer :: i
        x%a = [(i, i = 1, n)]
        write(buf, '(DT"v"(3))') x
        if (len_trim(buf) /= 3 + int(log10(real(n))) + 3*n) error stop "DT width runtime"
        read(buf(len_trim(buf)-3*n+1:), '(DT(3))') x
        if (any(x%a /= [(i, i = 1, n)])) error stop "DT read runtime"
    end subroutine
end module

program pdt_len_75
    use pdt_len_75_m
    implicit none
    type(vec(4, 3)) :: x
    type(vec(8, 2)) :: y
    character(len=80) :: buf

    x%a = [1, 2, 3]
    y%a = [10_8, 20_8]
    write(buf, '(DT"abc"(4))') x
    if (buf /= "abc3:   1   2   3") error stop "DT with iotype and v_list"
    write(buf, '(DT)') x
    if (buf /= "3: 1 2 3") error stop "DT without v_list"
    write(buf, '(DT,1x,DT)') y, x
    if (buf /= "E2:30 3: 1 2 3") error stop "DT kind selection"
    write(buf, *) x
    if (adjustl(buf) /= "L3: 1 2 3") error stop "list-directed DTIO"
    buf = "  7  8  9"
    read(buf, '(DT(3))') x
    if (any(x%a /= [7, 8, 9])) error stop "DT read"
    call run(rt(2))
    call run(rt(12))
    print *, "ok"
end program
