C     Hollerith constants that are shorter than the dummy argument: the rest
C     of the dummy argument is blank
      PROGRAM HOLLERITH_02
      IMPLICIT NONE
      CALL SCALAR(3HABC)
      CALL SCALAR(1HA)
      CALL CARRAY(5HABCDE)
      CALL CSIZE(3HABC)
      CALL IARRAY(6HARGUME)
      CALL NLEN(3HABC, 4)
      END

      SUBROUTINE SCALAR(C)
      IMPLICIT NONE
      CHARACTER*4 C
      IF (C(1:1) .NE. 'A') ERROR STOP
      IF (C(4:4) .NE. ' ') ERROR STOP
      END

      SUBROUTINE CARRAY(C)
      IMPLICIT NONE
      CHARACTER*4 C(2)
      IF (C(1) .NE. 'ABCD' .OR. C(2) .NE. 'E') ERROR STOP
      END

      SUBROUTINE CSIZE(C)
      IMPLICIT NONE
      CHARACTER C(*)
      IF (C(3) .NE. 'C' .OR. C(4) .NE. ' ') ERROR STOP
      END

      SUBROUTINE IARRAY(I)
      IMPLICIT NONE
      INTEGER I(2)
      CHARACTER*4 C
      WRITE (C, '(A4)') I(2)
      IF (C .NE. 'ME') ERROR STOP
      END

      SUBROUTINE NLEN(C, N)
      IMPLICIT NONE
      INTEGER N
      CHARACTER*(N) C
      IF (C .NE. 'ABC') ERROR STOP
      END
