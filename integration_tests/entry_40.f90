! Dummy arguments that only some of the entry points have, of a type other than
! integer, real, logical and character: complex, derived type, allocatable and pointer.
module entry_40_mod
    implicit none
    type :: point
        integer :: i
        real :: x(3)
    end type
    ! default initialization, allocatable components and a component of derived type
    type :: record
        integer :: n = 7
        integer, allocatable :: a(:)
        character(:), allocatable :: name
        type(point) :: p = point(3, [1.0, 2.0, 3.0])
    end type
    type, extends(record) :: extended
        complex :: z = (1.0, -1.0)
    end type
contains
    subroutine set_real(a, c)
        real, intent(out) :: a
        real, intent(in) :: c
        complex, intent(out) :: z
        complex, intent(in) :: cz
        complex(8), intent(in) :: dz
        type(point), intent(inout) :: p
        integer, allocatable, intent(inout) :: n
        real, pointer, intent(in) :: ptr
        a = c
        return

        entry set_complex(z, cz, dz)
        z = cz + cmplx(dz)
        return

        entry set_point(p)
        p%i = p%i + 5
        p%x(2) = 7
        return

        entry set_allocatable(n)
        if (.not. allocated(n)) allocate(n)
        n = 11
        return

        entry set_pointer(ptr)
        ptr = 13
    end subroutine

    ! Some of the dummy arguments that an entry point lacks are INTENT(OUT).
    subroutine count_calls(k)
        integer, intent(inout) :: k
        type(point), intent(out) :: p
        type(record), intent(inout) :: r
        type(extended), intent(inout) :: e
        type(record), allocatable, intent(inout) :: ar
        complex, intent(out) :: z
        k = k + 1
        return

        entry get_point(p, k)
        p%i = k
        p%x = k
        return

        entry update_record(r)
        r%n = r%n + 1
        if (.not. allocated(r%a)) allocate(r%a(2))
        r%a = [r%n, r%p%i]
        r%name = 'record'
        return

        entry update_extended(e, z)
        e%n = e%n + 1
        z = e%z
        return

        entry update_allocatable(ar)
        if (.not. allocated(ar)) allocate(ar)
        ar%n = ar%n + 2
    end subroutine

    ! INTENT(OUT) dummy arguments that only an entry point has, and constant
    ! expressions that refer to them
    subroutine nothing(k)
        integer, intent(inout) :: k
        type(record), intent(out) :: r
        complex(8), allocatable, intent(out) :: z
        complex, intent(in) :: c
        integer, parameter :: kinds(3) = [kind(c), kind(z), kind(r%n)]
        real(kind(z)) :: x
        k = k + 1
        return

        entry reset(r, z)
        if (r%n /= 7 .or. allocated(r%a) .or. allocated(r%name)) error stop
        if (allocated(z)) error stop
        x = 1.5
        allocate(z)
        z = x
        return

        entry real_part(c, k)
        if (any(kinds /= [4, 8, 4])) error stop
        k = nint(real(c))
    end subroutine
end module

subroutine fill(var, con, n, inc)
    implicit none
    integer :: n, inc, i, icon
    real :: var(n), con
    integer :: ivar(n)
    complex :: cvar(n), ccon
    do i = 1, n, inc
        var(i) = con
    end do
    return

    entry ifill(ivar, icon, n, inc)
    do i = 1, n, inc
        ivar(i) = icon
    end do
    return

    entry cfill(cvar, ccon, n, inc)
    do i = 1, n, inc
        cvar(i) = ccon
    end do
end subroutine

program entry_40
    use entry_40_mod
    implicit none
    interface
        subroutine fill(var, con, n, inc)
            integer :: n, inc
            real :: var(n), con
        end subroutine
        subroutine ifill(ivar, icon, n, inc)
            integer :: n, inc, icon
            integer :: ivar(n)
        end subroutine
        subroutine cfill(cvar, ccon, n, inc)
            integer :: n, inc
            complex :: cvar(n), ccon
        end subroutine
    end interface
    real :: a, r(4)
    integer :: k(4)
    complex :: z, c(4)
    type(point) :: p
    integer, allocatable :: n
    real, target :: t
    real, pointer :: ptr
    type(record) :: rec
    type(record), allocatable :: arec
    type(extended) :: ext
    complex(8), allocatable :: dz
    integer :: calls, i

    call set_real(a, 1.5)
    if (a /= 1.5) error stop
    call set_complex(z, (1.0, 2.0), (3.0d0, 4.0d0))
    if (z /= (4.0, 6.0)) error stop
    p = point(1, [1.0, 2.0, 3.0])
    call set_point(p)
    if (p%i /= 6) error stop
    if (any(p%x /= [1.0, 7.0, 3.0])) error stop
    call set_allocatable(n)
    if (n /= 11) error stop
    ptr => t
    call set_pointer(ptr)
    if (t /= 13) error stop

    calls = 0
    do i = 1, 3
        call count_calls(calls)
        call get_point(p, calls)
        if (p%i /= i .or. any(p%x /= i)) error stop
        call update_record(rec)
        if (rec%n /= 7 + i .or. any(rec%a /= [7 + i, 3]) .or. rec%name /= 'record') error stop
        call update_extended(ext, z)
        if (ext%n /= 7 + i .or. z /= (1.0, -1.0)) error stop
        call update_allocatable(arec)
        if (arec%n /= 7 + 2*i) error stop
    end do
    if (calls /= 3) error stop

    do i = 1, 2
        rec%n = 100
        call nothing(calls)
        call reset(rec, dz)
        if (rec%n /= 7 .or. allocated(rec%a) .or. dz /= (1.5d0, 0.0d0)) error stop
        call real_part((8.0, 1.0), calls)
        if (calls /= 8) error stop
    end do

    r = 0
    call fill(r, 2.5, 4, 1)
    if (any(r /= 2.5)) error stop
    k = 0
    call ifill(k, 3, 4, 2)
    if (any(k /= [3, 0, 3, 0])) error stop
    c = 0
    call cfill(c, (1.0, -1.0), 4, 3)
    if (any(c /= [(1.0, -1.0), (0.0, 0.0), (0.0, 0.0), (1.0, -1.0)])) error stop
    print *, a, z, p%i, n, t
end program
