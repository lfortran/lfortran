program struct_copy_shared_01
    use struct_copy_01, only: b_t
    use struct_copy_01_b, only: t
    use struct_copy_01_use, only: clone, sum_of_copies
    implicit none
    type :: inner
        character(:), allocatable :: s
    end type
    type(b_t) :: a
    type(t) :: c, d
    type(inner) :: e
    class(*), allocatable :: p, q

    if (sum_of_copies() /= 6 + 30 + 300 + 3 + 300) error stop 1
    a%i = [4, 5]
    c = t(7, [1.5d0, 2.5d0], "name")
    d = c
    c%x = 0
    if (sum(d%x) /= 4 .or. d%k /= 7 .or. d%name /= "name") error stop 2
    call clone(a, p)
    a%i = 0
    select type (p)
    type is (b_t)
        if (any(p%i /= [4, 5])) error stop 3
    class default
        error stop 4
    end select
    call clone(d, p)
    call clone(p, q)
    select type (q)
    type is (t)
        if (any(q%x /= [1.5d0, 2.5d0]) .or. q%name /= "name") error stop 5
    class default
        error stop 6
    end select
    e%s = "local"
    call clone(e, p)
    e%s = ""
    select type (p)
    type is (inner)
        if (p%s /= "local") error stop 7
    class default
        error stop 8
    end select
end program
