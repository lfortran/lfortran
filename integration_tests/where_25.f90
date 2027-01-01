program where_25
    implicit none
    integer :: a(5) = [-2, -1, 0, 1, 2], b(5)

    ! Two-word `else where` with construct name on masked, unmasked, and end
    significantStress: where (a > 0)
        b = a * 2
    else where (a == -1) significantStress
        b = 10
    else where significantStress
        b = 0
    end where significantStress
    if (any(b /= [0, 10, 0, 2, 4])) error stop

    ! Single-word `elsewhere` and `endwhere` with construct name
    singleWord: where (a > 0)
        b = a * 3
    elsewhere (a == -1) singleWord
        b = 20
    elsewhere singleWord
        b = -1
    endwhere singleWord
    if (any(b /= [-1, 20, -1, 3, 6])) error stop

    ! Direct `where` -> `elsewhere name` and `where` -> `else where name`
    direct1: where (a >= 0)
        b = a
    elsewhere direct1
        b = -a
    end where direct1
    if (any(b /= [2, 1, 0, 1, 2])) error stop

    direct2: where (a >= 0)
        b = a + 1
    else where direct2
        b = -a + 1
    end where direct2
    if (any(b /= [3, 2, 1, 2, 3])) error stop

    ! Chained masked `elsewhere` / `else where` with mixed optional names
    b = 99
    chained: where (a > 1)
        b = 1
    else where (a == 1) chained
        b = 2
    elsewhere (a == 0)
        b = 3
    elsewhere (a == -1) chained
        b = 4
    end where chained
    if (any(b /= [99, 4, 3, 2, 1])) error stop

    ! Mixed `elsewhere (mask) name` followed by `else where name` and vice versa
    mix1: where (a > 0)
        b = 10
    elsewhere (a == 0) mix1
        b = 20
    else where mix1
        b = 30
    end where mix1
    if (any(b /= [30, 30, 20, 10, 10])) error stop

    mix2: where (a > 0)
        b = 11
    else where (a == 0) mix2
        b = 22
    elsewhere mix2
        b = 33
    end where mix2
    if (any(b /= [33, 33, 22, 11, 11])) error stop
end program where_25
