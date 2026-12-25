! A whole array in an EQUIVALENCE set stands for its first element, and the
! sets that share a variable share the storage of their largest array, wherever
! it is in the sets. An initial value of any of the variables is its value.
module equivalence_55_mod
    implicit none
    real :: ma(6), mb(2), mc(2)
    equivalence (ma, mb), (ma(5), mc)
    ! initial values of the smaller arrays, by declaration and by DATA
    integer :: ia(10), ib(3), ic(0:1) = [7, 8], id
    equivalence (ia, ib), (ia(5), ic)
    equivalence (id, ia(10))
    data ib /1, 2, 3/, id /9/, ia(4) /4/
    ! of another type and size
    integer(8) :: bits(2)
    complex :: z
    equivalence (bits, z)
    data z /(1.0, 2.0)/
contains
    subroutine module_variables()
        integer :: i
        do i = 1, 6
            ma(i) = i
        end do
        if (any(mb /= [1.0, 2.0])) error stop
        if (any(mc /= [5.0, 6.0])) error stop
        mc = 0
        if (any(ma /= [1.0, 2.0, 3.0, 4.0, 0.0, 0.0])) error stop
    end subroutine

    subroutine module_initial_values()
        if (any(ia /= [1, 2, 3, 4, 7, 8, 0, 0, 0, 9])) error stop
        if (any(ib /= [1, 2, 3])) error stop
        if (ic(0) /= 7 .or. ic(1) /= 8 .or. id /= 9) error stop
        ic(0) = 70
        ib(2) = 20
        if (ia(5) /= 70 .or. ia(2) /= 20) error stop
        if (z /= (1.0, 2.0)) error stop
        if (any(transfer(bits, [0.0]) /= [1.0, 2.0, 0.0, 0.0])) error stop
    end subroutine
end module

program equivalence_55
    use equivalence_55_mod
    implicit none
    call module_variables()
    call module_initial_values()
    call element_and_array()
    call larger_first()
    call larger_in_the_middle()
    call elements_larger_in_the_middle()
    call mixed_three()
    call rank_two()
    call different_types()
    call lower_bounds()
    call connected_sets()
    call connected_scalars()
    call local_data(1)
    call local_data(2)
    call local_initialization(1)
    call local_initialization(2)
    call common_data()
contains

    subroutine lower_bounds()
        integer :: a(0:8), b(4), c(-1:0, 2:3), i
        equivalence (b, a), (c, a(4))
        do i = 0, 8
            a(i) = i
        end do
        if (any(b /= [0, 1, 2, 3])) error stop
        if (any(lbound(a) /= 0) .or. any(ubound(a) /= 8)) error stop
        if (any(lbound(c) /= [-1, 2]) .or. any(ubound(c) /= [0, 3])) error stop
        if (c(-1, 2) /= 4 .or. c(0, 2) /= 5 .or. c(-1, 3) /= 6 .or. c(0, 3) /= 7) error stop
        c(0, 3) = 70
        if (a(7) /= 70) error stop
    end subroutine

    subroutine connected_sets()
        integer :: a(3), b(8), c(2), d(2), i
        equivalence (a, c(1)), (a, b(3))
        equivalence (d(2), c(2))
        do i = 1, 8
            b(i) = i
        end do
        if (any(a /= [3, 4, 5])) error stop
        if (any(c /= [3, 4])) error stop
        if (any(d /= [3, 4])) error stop
        d = 0
        if (any(b /= [1, 2, 0, 0, 5, 6, 7, 8])) error stop
    end subroutine

    subroutine connected_scalars()
        integer :: a(4), i, j
        equivalence (i, a(2)), (j, i)
        a = 1
        j = 5
        if (any(a /= [1, 5, 1, 1]) .or. i /= 5) error stop
    end subroutine

    ! A variable with an initial value has the SAVE attribute.
    subroutine local_data(call_number)
        integer, intent(in) :: call_number
        integer :: a(6), b(0:2), c(2), i
        equivalence (a, b), (a(5), c)
        data (b(i), i = 0, 2) /1, 2, 3/, c(2) /6/
        if (call_number == 1) then
            if (any(a /= [1, 2, 3, 0, 0, 6])) error stop
        else
            if (any(a /= [1, 77, 3, 0, 5, 6])) error stop
        end if
        b(1) = 77
        c(1) = 5
    end subroutine

    subroutine local_initialization(call_number)
        integer, intent(in) :: call_number
        integer :: a(4), b(2) = [3, 4]
        real :: x(4)
        equivalence (a(2), b), (a, x)
        if (call_number == 1) then
            if (any(a /= [0, 3, 4, 0])) error stop
        else
            if (any(a(1:3) /= [0, 3, 5])) error stop
            if (x(4) /= 1.5) error stop
        end if
        b(2) = 5
        x(4) = 1.5
    end subroutine

    subroutine common_data()
        integer :: a(4), b(2)
        common /equivalence_55_block/ a
        equivalence (a(2), b)
        if (any(b /= [2, 3])) error stop
        b = 0
        if (any(a /= 0)) error stop
    end subroutine

    subroutine element_and_array()
        real :: a(10), b(3), c(2), d(2)
        integer :: i
        equivalence (a, b), (a(4), c), (a(8), d)
        do i = 1, 10
            a(i) = i
        end do
        if (any(b /= [1.0, 2.0, 3.0])) error stop
        if (any(c /= [4.0, 5.0])) error stop
        if (any(d /= [8.0, 9.0])) error stop
        c(1) = 40
        d = 80
        if (a(4) /= 40) error stop
        if (any(a(7:10) /= [7.0, 80.0, 80.0, 10.0])) error stop
    end subroutine

    subroutine larger_first()
        integer :: a(1000), b(3)
        equivalence (a, b)
        a = 5
        if (any(b /= 5)) error stop
        b = 6
        if (sum(a) /= 5*997 + 6*3) error stop
    end subroutine

    subroutine larger_in_the_middle()
        integer :: a(3), b(1000), c(5)
        equivalence (a, b, c)
        b = 7
        if (any(a /= 7)) error stop
        if (any(c /= 7)) error stop
        a = 1
        if (sum(c) /= 3 + 2*7) error stop
        if (sum(b) /= 3 + 997*7) error stop
    end subroutine

    subroutine elements_larger_in_the_middle()
        integer :: a(3), b(1000), c(5)
        equivalence (a(2), b(11), c(1))
        b = 7
        a = 1
        c(1) = 2
        if (any(b(9:13) /= [7, 1, 2, 1, 7])) error stop
        if (sum(b) /= 996*7 + 7 + 4) error stop
        if (any(c /= [2, 1, 7, 7, 7])) error stop
    end subroutine

    subroutine mixed_three()
        integer :: a(2), b(8), c(3), i
        equivalence (a, b(3), c(2))
        do i = 1, 8
            b(i) = i
        end do
        if (any(a /= [3, 4])) error stop
        if (any(c /= [2, 3, 4])) error stop
    end subroutine

    subroutine rank_two()
        integer :: a(3, 4), column(3), i, j
        equivalence (a(1, 3), column)
        do j = 1, 4
            do i = 1, 3
                a(i, j) = 10*i + j
            end do
        end do
        if (any(column /= [13, 23, 33])) error stop
        column = 0
        if (any(a(:, 3) /= 0)) error stop
        if (a(3, 2) /= 32 .or. a(1, 4) /= 14) error stop
    end subroutine

    subroutine different_types()
        real :: x(8)
        complex :: z(2)
        equivalence (x, z)
        x = 0
        z(2) = (3.0, 4.0)
        if (any(x /= [0.0, 0.0, 3.0, 4.0, 0.0, 0.0, 0.0, 0.0])) error stop
    end subroutine
end program

block data equivalence_55_data
    implicit none
    integer :: a(4), b(2)
    common /equivalence_55_block/ a
    equivalence (a(2), b)
    data b /2, 3/
end block data
