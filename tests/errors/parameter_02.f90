program parameter_02
    type :: pt1
        integer :: x
    end type
    type :: pt2
        integer :: y
    end type

    logical :: a(2)
    parameter (a = 1.0)

    integer :: b(2)
    parameter (b = "hi")

    type(pt1) :: p(2)
    parameter (p = 0)

    integer :: c(2)
    parameter (c = pt1(1))

    type(pt1) :: q(2)
    parameter (q = pt2(1))
end program
