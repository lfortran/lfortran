C     DTIME without any declaration, as in the Himeno benchmark.
      PROGRAM DTIME02
      IMPLICIT REAL*4(A-H,O-Z)
      DIMENSION TIME0(2),TIME1(2)
      TIME0(1)=-1.0
      TIME0(2)=-1.0
      TIME1(1)=-1.0
      TIME1(2)=-1.0
      CPU0=DTIME(TIME0)
      S=0.0
      DO 10 I=1,1000
   10 S=S+SIN(FLOAT(I))
      CPU1=DTIME(TIME1)
      IF (CPU0.LT.0.0.OR.CPU1.LT.0.0) STOP 1
      IF (TIME0(1).LT.0.0.OR.TIME0(2).LT.0.0) STOP 2
      IF (TIME1(1).LT.0.0.OR.TIME1(2).LT.0.0) STOP 3
      IF (ABS(CPU0-(TIME0(1)+TIME0(2))).GT.1.0E-5) STOP 4
      IF (ABS(CPU1-(TIME1(1)+TIME1(2))).GT.1.0E-5) STOP 5
      WRITE(*,*) 'ok', S.LT.10.0
      END
