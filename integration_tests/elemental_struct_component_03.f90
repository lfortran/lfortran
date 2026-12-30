! A component of an array of derived type with nonconstant bounds as an actual
! argument of an elemental subroutine, a defined assignment and a defined
! operator: the values that the procedure defines are copied back
module elemental_struct_component_03_mod
    implicit none

    type :: price_t
        integer :: cents = 0
    end type

    type :: label_t
        real :: size = 0
        integer :: codes(3) = 0
    end type

    type :: jar_t
        integer :: id = 0
        real :: volume = 0
        type(price_t) :: price
        type(label_t) :: label
        type(label_t) :: spare(2)
        integer :: marks(2) = 0
    end type

    interface assignment(=)
        module procedure price_from_real
    end interface

    interface operator(.with.)
        module procedure add_cents
    end interface
contains
    elemental subroutine halve(x, y)
        real, intent(in) :: x
        real, intent(out) :: y
        y = 0.5*x
    end subroutine

    elemental subroutine advance(i, step)
        integer, intent(inout) :: i
        integer, intent(in) :: step
        i = i + step
    end subroutine

    elemental subroutine price_from_real(p, x)
        type(price_t), intent(out) :: p
        real, intent(in) :: x
        p%cents = nint(100*x)
    end subroutine

    elemental type(price_t) function add_cents(p, i) result(r)
        type(price_t), intent(in) :: p
        integer, intent(in) :: i
        r%cents = p%cents + i
    end function

    subroutine fill(jars)
        type(jar_t), intent(out) :: jars(:)
        integer :: i
        do i = 1, size(jars)
            jars(i)%id = i
            jars(i)%volume = 2*i
        end do
    end subroutine

    subroutine check_automatic(n)
        integer, intent(in) :: n
        type(jar_t) :: jars(n), low(0:n - 1), plane(2, n)
        type(price_t) :: p(n)
        real :: y(n)
        integer :: i

        call fill(jars)
        call fill(low)
        plane(1, :) = jars
        plane(2, :) = jars

        ! INTENT(IN), INTENT(OUT) and INTENT(INOUT)
        call halve(jars%volume, y)
        if (any(y /= [(i, i = 1, n)])) error stop 1
        call halve(y, jars%volume)
        if (any(jars%volume /= [(0.5*i, i = 1, n)])) error stop 2
        call advance(jars%id, 10)
        if (any(jars%id /= [(10 + i, i = 1, n)])) error stop 3
        call advance(low%id, jars%id)
        if (any(low%id /= [(10 + 2*i, i = 1, n)])) error stop 4
        call advance(low(n - 1:0:-1)%id, jars%id)
        if (any(low%id /= [(21 + n + i, i = 1, n)])) error stop 5
        call advance(plane%id, 5)
        if (any(plane(2, :)%id /= [(5 + i, i = 1, n)])) error stop 6

        ! A nested component and an element of an array component
        call halve(y, jars%label%size)
        if (any(jars%label%size /= [(0.5*i, i = 1, n)])) error stop 7
        call advance(jars%marks(2), jars%id)
        if (any(jars%marks(2) /= [(10 + i, i = 1, n)])) error stop 8
        if (any(jars%marks(1) /= 0)) error stop 9
        call advance(jars(1:n)%spare(2)%codes(3), 7)
        do i = 1, n
            if (any(jars(i)%spare(2)%codes /= [0, 0, 7])) error stop 10
            if (any(jars(i)%spare(1)%codes /= 0)) error stop 11
        end do

        ! Defined assignment and operator
        jars%price = y
        if (any(jars%price%cents /= [(100*i, i = 1, n)])) error stop 12
        p = jars%price .with. jars%id
        if (any(p%cents /= [(101*i + 10, i = 1, n)])) error stop 13
        jars%price = jars%price .with. 1
        if (any(jars%price%cents /= [(100*i + 1, i = 1, n)])) error stop 14
        if (any(jars%id /= [(10 + i, i = 1, n)])) error stop 15
    end subroutine

    subroutine check_dummies(n, explicit, shaped, sized)
        integer, intent(in) :: n
        type(jar_t), intent(inout) :: explicit(n), shaped(:), sized(*)
        real :: y(3)
        integer :: i

        call halve(explicit%volume, y(:n))
        call halve(shaped%volume, explicit%volume)
        call halve(y(:n), sized(1:n)%volume)
        call advance(explicit%marks(1), shaped%id)
        call advance(shaped%marks(2), explicit%id)
        call advance(sized(1:n)%label%codes(2), explicit%id)
        shaped%price = explicit%volume
        do i = 1, n
            if (y(i) /= i) error stop 21
            if (explicit(i)%volume /= i) error stop 22
            if (sized(i)%volume /= 0.5*i) error stop 23
            if (any(explicit(i)%marks /= [i, 0])) error stop 24
            if (any(shaped(i)%marks /= [0, i])) error stop 25
            if (any(sized(i)%label%codes /= [0, i, 0])) error stop 26
            if (shaped(i)%price%cents /= 100*i) error stop 27
        end do
    end subroutine
end module

program elemental_struct_component_03
    use elemental_struct_component_03_mod
    implicit none
    type(jar_t) :: a(3), b(3), c(3)
    call check_automatic(3)
    call fill(a)
    call fill(b)
    call fill(c)
    call check_dummies(3, a, b, c)
    print *, "ok"
end program
