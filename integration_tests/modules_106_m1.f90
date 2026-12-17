module modules_106_m1
    implicit none
contains
    subroutine use_nested_block(res)
        integer, intent(out) :: res
        integer :: n
        n = 3
        block
            integer :: a(n)
            a = 4
            block
                integer :: b(n)
                b = a(1) + 3
                call helper(b(1), res)
            end block
        end block
    contains
        subroutine helper(x, y)
            integer, intent(in) :: x
            integer, intent(out) :: y
            y = x
        end subroutine helper
    end subroutine use_nested_block

    subroutine use_block_assoc(res)
        integer, intent(out) :: res
        integer :: x
        x = 10
        associate (w => x)
            res = w
        end associate
        block
            associate (y => x)
                call helper(y, res)
            end associate
        end block
    contains
        subroutine helper(a, b)
            integer, intent(in) :: a
            integer, intent(out) :: b
            b = a + 5
        end subroutine helper
    end subroutine use_block_assoc

    subroutine use_local_pdt(res)
        integer, intent(out) :: res
        type :: box_t(k)
            integer, kind :: k = 4
            integer(k) :: val
        end type box_t
        type(box_t(k=8)) :: b
        b%val = 42_8
        res = int(b%val)
    end subroutine use_local_pdt
end module modules_106_m1
