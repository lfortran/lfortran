subroutine data_large_startup_backend_c(r)
! A large DATA array of an external procedure is initialized at the startup of
! the translation unit, which the C, C++ and WASM backends cannot arrange. They
! must say so rather than leave the array zero.
implicit none
integer, intent(out) :: r
integer, parameter :: n = 400000
integer :: a(n)
data a /n*3/
r = a(n)
end subroutine
