C     %VAL(arg) actual arguments in fixed form, of small kinds, through a
C     dummy procedure, and across a continuation line
      PROGRAM PV02
      INTEGER*1 I1
      INTEGER*2 I2
      LOGICAL*1 L1
      INTEGER N, ITWICE
      EXTERNAL SMALL, ITWICE
      I1 = -5
      I2 = -300
      L1 = .TRUE.
      CALL SMALL(%VAL(I1), %VAL(I2), % V A L (L1), N)
      IF (N .NE. -304) STOP 1
      L1 = .FALSE.
      CALL SMALL(%VAL(I1), %val(I2),
     1           %VAL(L1), N)
      IF (N .NE. -305) STOP 2
      IF (I1 .NE. -5 .OR. I2 .NE. -300) STOP 3
      CALL DUMMY(SMALL, ITWICE, N)
      IF (N .NE. 47) STOP 4
      PRINT *, 'ok'
      END

      SUBROUTINE DUMMY(SUB, IFUN, N)
      INTEGER N, IFUN
      EXTERNAL SUB, IFUN
      INTEGER*1 I1
      INTEGER*2 I2
      LOGICAL*1 L1
      I1 = 1
      I2 = 2
      L1 = .FALSE.
      CALL SUB(%VAL(I1), %VAL(I2), %VAL(L1), N)
      N = N + IFUN(%VAL(N + 19))
      END
