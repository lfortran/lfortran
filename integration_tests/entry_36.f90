module m_entry_36
    implicit none
contains
    function f1(x) result(p)
        real(8) :: p
        real(8), intent(in) :: x(2)
        integer :: idx
        idx = 1
        goto 1
        entry f2(x) result(p)
        idx = 2
1       continue
        p = x(idx)
    end function f1

    subroutine m_sub1(k, out)
        integer, intent(in) :: k
        integer, intent(out) :: out
        if (k == 1) goto 1
        if (k == 10) goto 10
        if (k == 99999) goto 99999
        out = 100
        return
1       out = 101
        return
10      out = 110
        return
        entry m_sub2(k, out)
        if (k == 1) goto 1
        if (k == 2) goto 2
        if (k == 3) goto 3
        out = 200
        return
2       out = 202
        return
        entry m_sub3(k, out)
        if (k == 3) goto 3
        if (k == 99999) goto 99999
        block
            integer :: tmp
            tmp = k + 5
            if (k < 0) goto 20
            out = tmp
            return
20          out = -tmp
            return
        end block
3       out = 303
        return
99999   out = 999
    end subroutine m_sub1
end module m_entry_36

subroutine ext_s1(x)
    implicit none
    integer, intent(inout) :: x
    integer, intent(inout) :: y
1   x = x + 1
    return
    entry ext_e1(y)
    y = 2
end subroutine ext_s1

subroutine ext_fmt(n, buf)
    implicit none
    integer, intent(in) :: n
    character(len=16), intent(out) :: buf
    write(buf, 1) n
    return
    entry ext_fmt_e(n, buf)
    write(buf, 2) n
1   format('A=', i3)
2   format('B=', i3)
end subroutine ext_fmt

function ext_f1(sel) result(res)
    implicit none
    integer, intent(in) :: sel
    integer :: res
    if (sel == 1) goto 1
    if (sel == 2) goto 2
    if (sel == 3) goto 3
    res = 10
    return
    entry ext_f2(sel) result(res)
    if (sel == 1) goto 1
    if (sel == 2) goto 2
    if (sel == 3) goto 3
    res = 20
    return
    entry ext_f3(sel) result(res)
    if (sel == 1) goto 1
    if (sel == 2) goto 2
    if (sel == 3) goto 3
    res = 30
    return
1   res = 111
    return
2   res = 222
    return
3   res = 333
end function ext_f1

program entry_36
    use m_entry_36
    implicit none

    interface
        subroutine ext_s1(x)
            integer, intent(inout) :: x
        end subroutine
        subroutine ext_e1(y)
            integer, intent(inout) :: y
        end subroutine
        subroutine ext_fmt(n, buf)
            integer, intent(in) :: n
            character(len=16), intent(out) :: buf
        end subroutine
        subroutine ext_fmt_e(n, buf)
            integer, intent(in) :: n
            character(len=16), intent(out) :: buf
        end subroutine
        integer function ext_f1(sel)
            integer, intent(in) :: sel
        end function
        integer function ext_f2(sel)
            integer, intent(in) :: sel
        end function
        integer function ext_f3(sel)
            integer, intent(in) :: sel
        end function
    end interface

    real(8) :: a(2) = [10.0d0, 20.0d0]
    integer :: k, out
    character(len=16) :: buf

    if (abs(f1(a) - 10.0d0) > 1.0d-12) error stop 1
    if (abs(f2(a) - 20.0d0) > 1.0d-12) error stop 2

    call m_sub1(0, out); if (out /= 100) error stop 3
    call m_sub1(1, out); if (out /= 101) error stop 4
    call m_sub1(10, out); if (out /= 110) error stop 30
    call m_sub1(99999, out); if (out /= 999) error stop 5

    call m_sub2(0, out); if (out /= 200) error stop 6
    call m_sub2(1, out); if (out /= 101) error stop 7
    call m_sub2(2, out); if (out /= 202) error stop 8
    call m_sub2(3, out); if (out /= 303) error stop 9

    call m_sub3(4, out); if (out /= 9) error stop 10
    call m_sub3(-2, out); if (out /= -3) error stop 11
    call m_sub3(3, out); if (out /= 303) error stop 12
    call m_sub3(99999, out); if (out /= 999) error stop 13

    k = 5
    call ext_s1(k); if (k /= 6) error stop 14
    call ext_e1(k); if (k /= 2) error stop 15

    call ext_fmt(7, buf); if (trim(buf) /= 'A=  7') error stop 16
    call ext_fmt_e(8, buf); if (trim(buf) /= 'B=  8') error stop 17

    if (ext_f1(0) /= 10) error stop 18
    if (ext_f1(1) /= 111) error stop 19
    if (ext_f1(2) /= 222) error stop 20
    if (ext_f1(3) /= 333) error stop 21

    if (ext_f2(0) /= 20) error stop 22
    if (ext_f2(1) /= 111) error stop 23
    if (ext_f2(2) /= 222) error stop 24
    if (ext_f2(3) /= 333) error stop 25

    if (ext_f3(0) /= 30) error stop 26
    if (ext_f3(1) /= 111) error stop 27
    if (ext_f3(2) /= 222) error stop 28
    if (ext_f3(3) /= 333) error stop 29

    print *, "ok"
end program entry_36
