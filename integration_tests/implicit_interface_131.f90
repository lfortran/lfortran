! An external function with an implicit interface and an implicit type that is
! referenced in a statement function or an ASSOCIATE construct has the type
! given by the implicit typing rules of the enclosing scoping unit.
program implicit_interface_131
implicit double precision (d), complex (z)
integer :: k
double precision :: r
complex :: c

! statement functions, before any other reference to the external functions
jbyte(i, ib, nb) = nshift(ishft(i, 33 - ib - nb), 32 - nb)
dsum(i, j) = dhalf(i) + dhalf(j)
zsum(i) = zpair(i) + (1.0, 0.0)
tsum(i) = third(i) + 1

k = 1280530771
if (jbyte(k, 25, 8) /= 76) error stop
if (jbyte(k, 1, 8) /= 83) error stop
if (jbyte(k, 9, 8) /= 89) error stop
if (abs(dsum(3, 4) - 3.5d0) > 1d-14) error stop
if (abs(zsum(2) - (3.0, -2.0)) > 1e-6) error stop
if (abs(tsum(6) - 3.0) > 1e-6) error stop

associate (l => k)
    if (nshift(l, 24) /= 76) error stop
    if (icount(l) /= 1280530772) error stop
    r = dhalf(7)
    c = zpair(5)
    block
        if (icount(4) /= 5) error stop
        associate (m => l)
            if (icount(m - l) /= 1) error stop
        end associate
    end block
end associate
if (abs(r - 3.5d0) > 1d-14) error stop
if (abs(c - (5.0, -5.0)) > 1e-6) error stop
call host_rules()
call own_rules()
print *, jbyte(k, 25, 8), dsum(3, 4), zsum(2)

contains

    subroutine host_rules()
        dtwice(m) = 2*dquart(m)
        if (abs(dtwice(3) - 1.5d0) > 1d-14) error stop
        associate (j => k)
            if (abs(dquart(9) - 2.25d0) > 1d-14) error stop
            if (nshift(j, 24) /= 76) error stop
        end associate
    end subroutine

    subroutine own_rules()
        implicit integer (a-z)
        integer, external :: icount
        next(a) = icount(a) + icount(a + 1)
        if (next(3) /= 9) error stop
        associate (a => k)
            if (icount(a - k) /= 1) error stop
        end associate
    end subroutine

end program
