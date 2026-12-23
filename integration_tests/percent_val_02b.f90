      SUBROUTINE SMALL(I1, I2, L1, N)
      INTEGER*1, VALUE :: I1
      INTEGER*2, VALUE :: I2
      LOGICAL*1, VALUE :: L1
      INTEGER N
      N = I1 + I2
      IF (L1) N = N + 1
      I1 = 0
      I2 = 0
      END

      INTEGER FUNCTION ITWICE(I)
      INTEGER, VALUE :: I
      ITWICE = 2*I
      END
