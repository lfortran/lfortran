C     Hollerith constants: the characters are the internal representation of
C     the object, padded with blanks or truncated on the right
      PROGRAM HOLLERITH_01
      IMPLICIT NONE
      INTEGER I, J, H, IWORD, IPAIR(2), LONG, IBLANK, ISAME(3), IQUOTE
      REAL*4 HOLD, XWORD
      REAL*8 DWORD, D
      CHARACTER*4 C4
      CHARACTER*8 C8
      INTEGER N4H
      PARAMETER (IBLANK = 4H    )
      DATA IWORD /4HAbCd/, IPAIR /4Hef  , 2HgH/, DWORD /8H1 2'3"4!/
      DATA XWORD /3HX,Y/, ISAME /3*4HSAME/, LONG /6HABCDEF/
      DATA IQUOTE /4H''a'/
      WRITE (C4, '(A4)') IWORD
      IF (C4 .NE. 'AbCd') ERROR STOP
      WRITE (C8, '(2A4)') IPAIR
      IF (C8 .NE. 'ef  gH  ') ERROR STOP
      WRITE (C8, '(A8)') DWORD
      IF (C8 .NE. '1 2''3"4!') ERROR STOP
      WRITE (C4, '(A4)') XWORD
      IF (C4 .NE. 'X,Y ') ERROR STOP
      WRITE (C4, '(A4)') LONG
      IF (C4 .NE. 'ABCD') ERROR STOP
      WRITE (C4, '(A4)') IQUOTE
      IF (C4 .NE. '''''a''') ERROR STOP
      DO 20 I = 1, 3
      WRITE (C4, '(A4)') ISAME(I)
   20 IF (C4 .NE. 'SAME') ERROR STOP
C     Assignment and named constants
      J = 4HWXYZ
      WRITE (C4, '(A4)') J
      IF (C4 .NE. 'WXYZ') ERROR STOP
      WRITE (C4, '(A4)') IBLANK
      IF (C4 .NE. ' ') ERROR STOP
      D = 8Hdouble p
      WRITE (C8, '(A8)') D
      IF (C8 .NE. 'double p') ERROR STOP
C     A character object
      C4 = 3HabC
      IF (C4 .NE. 'abC ') ERROR STOP
C     A constant that continues on the next line
      D =                                                         8Hon  
     1line
      WRITE (C8, '(A8)') D
      IF (C8 .NE. 'on  line') ERROR STOP
C     Arguments
      CALL CHECK(4HARGS, 4)
      CALL CHECK(6HARGUME, 6)
C     An h after digits that does not start a Hollerith constant
      J = 0
      DO 10 H = 1, 3
   10 J = J + H
      IF (J .NE. 6) ERROR STOP
      N4H = 7
      IF (N4H .NE. 7) ERROR STOP
      HOLD = 2
      IF (4*HOLD .NE. 8) ERROR STOP
      H = 4
      IF (2*H .NE. 8) ERROR STOP
      END

      SUBROUTINE CHECK(IARG, N)
      IMPLICIT NONE
      INTEGER IARG(*), N, I
      CHARACTER*8 C
      WRITE (C, '(2A4)') (IARG(I), I = 1, (N + 3)/4)
      IF (N .EQ. 4 .AND. C .NE. 'ARGS') ERROR STOP
      IF (N .EQ. 6 .AND. C .NE. 'ARGUME') ERROR STOP
      END
