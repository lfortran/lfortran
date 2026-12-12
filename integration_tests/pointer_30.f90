program pointer_30
    ! associated(ptr, target) with an array section as the target
    implicit none
    type :: base
        integer :: i = 0
    end type
    type, extends(base) :: ext
        integer :: j = 0
    end type
    integer, target :: t(10), m(4, 3)
    character(len=3), target :: cs(6)
    class(base), allocatable, target :: a(:)
    integer, pointer :: p(:), q(:, :)
    character(len=3), pointer :: cp(:)
    class(base), pointer :: bp(:)
    integer :: i

    t = [(i, i = 1, 10)]
    m = 0
    cs = "abc"
    allocate(ext :: a(6))

    p => t(2:6)
    if (.not. associated(p, t(2:6))) error stop
    if (associated(p, t(2:5))) error stop
    if (associated(p, t(3:7))) error stop
    if (associated(p, t)) error stop

    p => t
    if (.not. associated(p, t(1:10))) error stop
    if (associated(p, t(1:10:2))) error stop
    if (associated(p, t(1:9))) error stop

    p => t(1:10:2)
    if (.not. associated(p, t(1:10:2))) error stop
    if (.not. associated(p, t(1:9:2))) error stop
    if (associated(p, t(1:10:3))) error stop
    if (associated(p, t)) error stop

    p => t(4:4)
    if (.not. associated(p, t(4:4:3))) error stop
    if (associated(p, t(4:3))) error stop

    q => m(1:4:2, 2:3)
    if (.not. associated(q, m(1:4:2, 2:3))) error stop
    if (associated(q, m(1:4:2, 2:2))) error stop
    if (associated(q, m)) error stop

    q => m
    if (.not. associated(q, m)) error stop
    if (associated(q, m(1:4, 1:2))) error stop

    cp => cs(2:5)
    if (.not. associated(cp, cs(2:5))) error stop
    if (associated(cp, cs(2:4))) error stop

    bp => a(2:4)
    if (.not. associated(bp, a(2:4))) error stop
    if (associated(bp, a(2:3))) error stop

    bp => a(1:6:2)
    if (.not. associated(bp, a(1:6:2))) error stop
    if (associated(bp, a(1:3))) error stop

    print *, "ok"
end program
