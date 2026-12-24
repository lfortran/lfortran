! An array specification may be given only once, also if a specification
! expression has read the common block object before its type declaration.
subroutine entity(a)
    common /block/ n(3)
    real a(n(1))
    integer n(3)
end subroutine

subroutine attribute(a)
    common /block/ n(3)
    real a(n(1))
    integer, dimension(3) :: n
end subroutine

subroutine typed(a)
    implicit none
    common /block/ n(3)
    real a(n(1))
    integer n(3)
end subroutine

subroutine statement()
    dimension n(3)
    integer n(3)
end subroutine
