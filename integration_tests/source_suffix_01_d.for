C     Fixed form: a comment, and a continuation in column 6
      INTEGER FUNCTION F_D(I)
      IMPLICIT NONE
      INTEGER, INTENT(IN) :: I
      F_D = I +
     &      4
      END FUNCTION
