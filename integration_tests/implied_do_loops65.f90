program implied_do_loops65
    implicit none
    call test_unformatted_write_real()
    call test_unformatted_write_complex()
    call test_assumed_shape([1, 2, 3, 4, 5])
contains

    subroutine test_unformatted_write_real()
        integer, parameter :: nat = 2
        real(8) :: alat
        real(8) :: tau(3, nat)
        real(8) :: res(3 * nat)
        integer :: iob, na

        alat = 2.0d0
        tau = reshape([1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0], [3, nat])

        ! scalar * array_section
        open(newunit=iob, status='scratch', form='unformatted')
        write(iob) (alat * tau(1:3, na), na = 1, nat)
        rewind(iob)
        read(iob) res
        close(iob)
        if (any(abs(res - [2.0d0, 4.0d0, 6.0d0, 8.0d0, 10.0d0, 12.0d0]) > 1.0d-12)) error stop 1

        ! array_section * scalar
        open(newunit=iob, status='scratch', form='unformatted')
        write(iob) (tau(1:3, na) * alat, na = 1, nat)
        rewind(iob)
        read(iob) res
        close(iob)
        if (any(abs(res - [2.0d0, 4.0d0, 6.0d0, 8.0d0, 10.0d0, 12.0d0]) > 1.0d-12)) error stop 2

        ! scalar + array_section and scalar - array_section
        open(newunit=iob, status='scratch', form='unformatted')
        write(iob) (alat + tau(1:3, na), na = 1, nat)
        rewind(iob)
        read(iob) res
        close(iob)
        if (any(abs(res - [3.0d0, 4.0d0, 5.0d0, 6.0d0, 7.0d0, 8.0d0]) > 1.0d-12)) error stop 3

        open(newunit=iob, status='scratch', form='unformatted')
        write(iob) (10.0d0 - tau(1:3, na), na = 1, nat)
        rewind(iob)
        read(iob) res
        close(iob)
        if (any(abs(res - [9.0d0, 8.0d0, 7.0d0, 6.0d0, 5.0d0, 4.0d0]) > 1.0d-12)) error stop 4
    end subroutine

    subroutine test_unformatted_write_complex()
        complex(8) :: scale, z(2, 2), out_z(4)
        integer :: iob, j

        scale = (2.0d0, 0.0d0)
        z = reshape([(1.0d0, 1.0d0), (2.0d0, -1.0d0), (3.0d0, 0.5d0), (4.0d0, 2.0d0)], [2, 2])

        open(newunit=iob, status='scratch', form='unformatted')
        write(iob) (scale * z(1:2, j), j = 1, 2)
        rewind(iob)
        read(iob) out_z
        close(iob)
        if (any(abs(out_z - [(2.0d0, 2.0d0), (4.0d0, -2.0d0), &
                             (6.0d0, 1.0d0), (8.0d0, 4.0d0)]) > 1.0d-12)) error stop 5
    end subroutine

    subroutine test_assumed_shape(x)
        integer, intent(in) :: x(:)
        integer :: k, i
        integer :: a(6), b(10), c(6)
        logical :: m(6)

        print *, (2 * x(k:k+1), k = 1, 3)

        if (size([(x(i) * x, i = 1, 2)]) /= 10) error stop 6
        if (size([(2 * x(i:i+1), i = 1, 3)]) /= 6) error stop 7

        a = [(2 * x(k:k+1), k = 1, 3)]
        if (size(a) /= 6) error stop 8
        if (any(a /= [2, 4, 4, 6, 6, 8])) error stop 9

        b = [(x(i) * x, i = 1, 2)]
        if (size(b) /= 10) error stop 10
        if (any(b /= [1, 2, 3, 4, 5, 2, 4, 6, 8, 10])) error stop 11

        c = [(max(3, x(k:k+1)), k = 1, 3)]
        if (size(c) /= 6) error stop 12
        if (any(c /= [3, 3, 3, 3, 3, 4])) error stop 13

        m = [(2 < x(k:k+1), k = 1, 3)]
        if (size(m) /= 6) error stop 14
        if (any(m .neqv. [.false., .false., .false., .true., .true., .true.])) error stop 15
    end subroutine

end program
