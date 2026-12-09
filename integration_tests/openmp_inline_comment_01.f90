! An inline comment may close an OpenMP directive line: everything from a `!`
! that is not inside a character literal is a comment and is not a clause
program openmp_inline_comment_01
implicit none
integer :: a(4), b(4), c(4), i

a = 0
!$omp parallel do ! fills a
do i = 1, 4
    a(i) = i
end do
!$omp end parallel do ! done with a
if (any(a /= [1, 2, 3, 4])) error stop

b = 0
!$omp parallel do shared(b) ! a clause may precede the comment
do i = 1, 4
    b(i) = 2*i
end do
if (sum(b) /= 20) error stop

c = 0
!$omp parallel shared(c)   !   extra blanks before the comment
!$omp do ! on the inner directive too
do i = 1, 4
    c(i) = 3*i
end do
!$omp end parallel ! and on the end directive
if (sum(c) /= 30) error stop

print *, "ok"
end program
