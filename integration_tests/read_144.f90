program read_144
    ! T and TL count from the start of the current record, also in an internal
    ! file that is an array: each element is a record.
    implicit none
    character(len=6) :: s(3) = ['abcd11', '123456', '789012']
    character(len=1) :: c
    character(len=4) :: a
    integer :: i, j, k, l

    ! After format reversion
    read(s, '(t5,i2)') i, j, k
    if (i /= 11 .or. j /= 56 .or. k /= 12) error stop 1

    ! After a slash
    read(s, '(/,t2,i3,t1,i1,/,t6,i1)') i, j, k
    if (i /= 234 .or. j /= 1 .or. k /= 2) error stop 2
    read(s, '(/,tl2,i3)') i
    if (i /= 123) error stop 3
    read(s, '(/,i4,tl2,i3)') i, j
    if (i /= 1234 .or. j /= 345) error stop 4
    read(s, '(/,i2,tl9,i3,/,i1)') i, j, k
    if (i /= 12 .or. j /= 123 .or. k /= 7) error stop 5

    ! T after the end of a record does not reach the next one
    read(s, '(/,t9,a1,t1,i2,/,i2)') c, i, j
    if (c /= ' ' .or. i /= 12 .or. j /= 78) error stop 6

    ! TL and T after a field that ends with the record
    read(s, '(a4,i2,tl2,i1,/,i6,tl6,i1)') a, i, j, k, l
    if (a /= 'abcd' .or. i /= 11 .or. j /= 1 .or. k /= 123456 .or. l /= 1) error stop 7

    ! A scalar is one record
    read(s(2), '(t3,i2,tl4,i2,t6,i1)') i, j, k
    if (i /= 34 .or. j /= 12 .or. k /= 6) error stop 8

    ! T to the end of the last record
    read(s, '(/,/,t7,a1,tl9,i2)') c, i
    if (c /= ' ' .or. i /= 78) error stop 9

    print *, 'ok'
end program read_144
