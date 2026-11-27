      SUBROUTINE DIGGER(IVECIN,DVECIN,N1,IPHASE,DPHASE,PX,SWPCODE,N,
     +     ERRCODE,AVALS,N2,JPHASE,TREP,TGRP,U,NU,CV,CD,CM,I97,J97)
C
C     28-05-2009
C     LINFAC was determined but LINCOV not called, CALL LINCOV added
C
C     Subroutine to perform a single phase of a DiGGer search
C     INTEGER parameters in IVECIN
C     REAL*8 parameters in DVECIN
C     PX will always have a design
C     For version R_01.1-2
C     - add ERRCODE to RTS argument list
C     fix swap code problem where first rep fixed and swap codes not all equal????
C
C     Want to change this file to replace
C        - COMMON BLOCK variables with arguments to subroutines where necessary
C        - Transfer RNG settings U(97),CV,CD,CM,I97,J97
C     26-09-2012
C     Current state of RNG input from R
C          U REAL*8 97
C         CV REAL*8  1
C         CD REAL*8  1
C         CM REAL*8  1
C        I97 INTEGER 1
C        J97 INTEGER 1
C     Problem with 0 search intensity when first swap is not valid
C     needed to swap until an accepted swap found after search intensity exceeded
      IMPLICIT NONE
      INTEGER NNP,NNQ
      PARAMETER (NNP = 1500)
      PARAMETER (NNQ = 600000)
      INTEGER N,N1,N2,I97,J97,NU,K,I,J,IDESREAD,II,IRCHK,ISD,ISK,ISWAP
      INTEGER JJ,L,LINFAC,NBLKF,NRPB,NCPB,NPR,NREP,NTREP,NVREP
      REAL*8 XMAT(NNP,100),VS(NNP,NNP),VSI(NNP,NNP),AVALS(N2)
      REAL*8 CI(NNP*NNP),OPTA,CX(NNP*NNP),CI2(NNP*NNP),LAM(10)
      REAL*8 VGAMMA,RHOR,RHOC,SCALE,GBLK,DVECIN(N1),tmpa(3)
      REAL*8 CV,CD,CM,U(NU)
      REAL*8 PCSTEP,INCSB,DECSB
      INTEGER PX(N),POSJ(NNP),TOTOBJ,SWPCODE(N),IVECIN(N1)
      INTEGER XLIM,PSWAP(NNQ,2),NSWAP,NPD,POSI(NNP),BESTPX(NNP)
      INTEGER NTRT,NINTERCH,MAXINT,NPV,NBLK
      INTEGER TNINT,LASTPLOT,FRSTPLOT,LASTV,SWPCODE1(NNP)
      INTEGER CORBNO(NNP),BSTART(100),NINRLEV(1500),RMOD,CMOD,NRLEVS
      INTEGER NOBJ,BLKI(NNP),BSWAP,IURIND,NPHS,ERRCODE,TYPE,TDESC,PCTEST
      INTEGER TREP(NNP),TGRP(NNP),NINGRP(200),LASTI,LASTD
      INTEGER NEXPT,NRBD,NCBD,NRBR,NCBR,NTPR,IPOSD(NNP)
      INTEGER NRBS,NCBS,NRBV,NCBV,NGROUPS,IPOSV(NNP),NOCC,NMISSING
      INTEGER SWAPRPT,SBAN,CHAOS,CYCMAX,TLEN,TNISUB,REPX
      INTEGER TRCHK(NNP),IPHASE(N2),DPHASE(N2),JPHASE
      LOGICAL VCORRECT, ALLREPD, FIRSTSET, ONESWAP
      avals(1)=1.0d0
C      call dblepr(
      call labelpr(
     +     "     Phase,    Search%,    A-measure",-1) !avals,0)
      LASTI=0
      LASTD=0
      NEXPT=1
      ERRCODE=0
      NMISSING=0
cct   this is zeroing number of treatments in each replication level ...
      DO I = 1,1500
         NINRLEV(I)=0
      ENDDO
      DO I=1,200
         NINGRP(I)=0
      END DO
cct   this is zeroing
      DO I=1,NNP
         TRCHK(I)=0
      ENDDO

C     Start of FREAD1
C     DONT NEED RNG STUFF AS CURRENT SETTINGS PASSED AS ARGUMENTS
C3      IJ0=IVECIN(1)
C3      KL0=IVECIN(2)
C3      RSEARCH=IVECIN(3)
C3      IJ1=IVECIN(4)
C3      KL1=IVECIN(5)
C      CALL RNGSETUP(IJ0,KL0,RSEARCH,IJ1,KL1)
C     THIS SETS UP THE SEEDS IF NOT ALREADY SET
C3      IVECIN(1) = IJ0
C3      IVECIN(2) = KL0
C3      IVECIN(4) = IJ1
C3      IVECIN(5) = KL1
      NTRT=IVECIN(1)
      VGAMMA=DVECIN(1)
      NRBD=IVECIN(2)
      NCBD=IVECIN(3)
      NRBR=IVECIN(4)
      NCBR=IVECIN(5)
      IDESREAD=IVECIN(6)
      IF ((NTRT.LT.2).OR.(NTRT.GT.1499)) THEN
         ERRCODE=2
         GO TO 9999
      ENDIF
cx      call intpr(" ",0,NRBD,1)
cx      call intpr(" ",0,NCBD,1)
cx      call intpr(" ",0,NRBR,1)
cx      call intpr(" ",0,NCBR,1)
cct   this needs changing to reflect treatment info #####################
cct   is NTPR still needed?
      K=0
      NTPR=0
      NGROUPS=1
      NRLEVS=0
cx      call dblepr(
cx     +     " First",-1,avals,0) !OK
cx      call intpr(" ",0,NCBR,1)
      DO J=1,NTRT
C         VNO(J)=J
         IF (TGRP(J).GT.NGROUPS) NGROUPS = TGRP(J)
cx         call intpr(" ",0,NGROUPS,1)
         IF (NGROUPS.GT.200) THEN
            ERRCODE=54 !Too many treatment groups (max. 200)
            GOTO 9999
         ENDIF
         IF (NINRLEV(TREP(J)).EQ.0) NRLEVS=NRLEVS+1
         NINGRP(TGRP(J))  = NINGRP(TGRP(J)) + 1
         NINRLEV(TREP(J)) = NINRLEV(TREP(J)) + 1
         K=K+1
cx      call intpr(" ",0,TREP(J),1) !corrupted
         DO L=1,TREP(J)
            NTPR=NTPR+1
C            TVEC(NTPR) = K
cx      call intpr(" ",0,NTPR,1) !this print allows program to work
cx      call intpr(" ",0,NCBR,1) !corrupted
         END DO
      END DO
cx      call intpr(" ",0,NCBR,1) !corrupted
      NPD=NRBD*NCBD
C     Experiment dimension checks here
      IF (NPD.GT.1500) THEN
         ERRCODE=8              !Too many plots in design
         GO TO 9999
      ENDIF
      IF (NPD.LE.NTRT) THEN
         ERRCODE=9              !Too few plots in design
         GO TO 9999
      ENDIF
cx      call intpr(" ",0,NRBD,1)
cx      call intpr(" ",0,NCBD,1)
cx      call intpr(" ",0,NRBR,1)
cx      call intpr(" ",0,NCBR,1)
      IF ((NRBR.GT.NRBD).OR.(NCBR.GT.NCBD)) THEN
         ERRCODE=10             !Rep dimensions too big for design dimensions
         GO TO 9999
      ENDIF
      IF (NRBR*NCBR.LT.NTRT) THEN
         ERRCODE=11             !Rep size too small for no. of treatments
         GOTO 9999
      ENDIF
      IF ((MOD(NRBD,NRBR).NE.0).OR.(MOD(NCBD,NCBR).NE.0)) THEN
         ERRCODE=12             !Reps don't fit evenly in design
         GOTO 9999
      ENDIF
      NREP=NPD/NRBR/NCBR
      NTREP=NPD/NTPR
C      NRR=NRBD/NRBR
      CALL ORDER(POSI,N,NRBD,NCBD,NRBR,NCBR)
C      DO I=1,NRBD
C         RREP = I/NRBR
C         IF (MOD(I,NRBR).NE.0) RREP = RREP + 1
C         DO J = 1,NCBD
C            CREP = J/NCBR
C            IF (MOD(J,NCBR).NE.0) CREP = CREP + 1
C            PXREP(I+NRBD*(J-1)) = RREP + NRR*(CREP-1)
C         END DO
C      END DO
      J=0
      DO I=1,NPD
         IF (PX(I).EQ.0) THEN
            NMISSING = NMISSING + 1
         ELSE
            J=J+1
            IPOSV(J)=I
            IPOSD(I)=J
         ENDIF
         TRCHK(PX(I))=TRCHK(PX(I))+1
         IF ((PX(I).GT.NTRT).OR.(PX(I).LT.0)) THEN
            ERRCODE=51
            GOTO 9999           !CALL ERRSUB(ERRCODE,ERRTYPE,OUTFILE,OUTFILE)
         ENDIF
      END DO
      NOCC=NPD-NMISSING
      NREP=NOCC/NTPR
cct      trchk is the number of repeats of a treatment in the design
cct      trep is the number of repeats of a treatment in a rep
cct      irchk should not vary with treatment
      IRCHK=TRCHK(1)/TREP(1)
cx      call dblepr(
cx     +     " Second",-1,avals,0)
      DO I=2,NTRT
         IF (TRCHK(I)/TREP(I).NE.IRCHK) THEN !OKIN=.FALSE.
            ERRCODE=43
            GOTO 9999           !CALL ERRSUB(ERRCODE,ERRTYPE,OUTFILE,OUTFILE)
         ENDIF
      ENDDO
      IF (MOD(NOCC,NTPR).NE.0) THEN
         ERRCODE=24             !No.of plots in design / trt replication error
         GO TO 9999
      ENDIF
      ALLREPD=.FALSE.
      IF ((NTREP.GT.1).OR.((NREP.EQ.1).AND.(NINRLEV(1).EQ.0)))
     +     ALLREPD=.TRUE.
      NINTERCH = 0
      TNINT = 0
      NSWAP = 0
      NPHS = JPHASE
      LASTPLOT = 0
      FRSTPLOT = 0
      CALL ZEROVEC(CX,NNP*NNP)
      TOTOBJ = 0
      BSTART(1) = 0
      NBLK = 1
cttt      go to 9999 !cttt
C     Start of FREAD2A
      VCORRECT=.TRUE.
      FIRSTSET=.FALSE.
      NPD = NRBD*NCBD
      NPR = NRBR*NCBR
      ISK = IPHASE(JPHASE)
      NRBS = IVECIN(ISK+1)
      NCBS = IVECIN(ISK+2)
      NRBV = IVECIN(ISK+3)
      NCBV = IVECIN(ISK+4)
      IF (NRBS*NCBS.LE.1) THEN
         ERRCODE=14   !No swaps are possible
         GO TO 9999
      ENDIF
      IF ((NRBS.GT.NRBR).OR.(NCBS.GT.NCBR)) THEN
         ERRCODE=15   !Swap blocks don't fit in replicate
         GO TO 9999
      ENDIF
cx      call dblepr(
cx     +     "Prior",-1,avals,0)
cx      call intpr(" ",0,NRBV,1)
cx      call intpr(" ",0,NRBD,1)
cx      call intpr(" ",0,NCBV,1)
cx      call intpr(" ",0,NCBD,1)
cx      call intpr(" ",0,NCBR,1)

      IF ((NRBV.GT.NRBD).OR.(NCBR.GT.NCBD)) THEN
         ERRCODE=16   !Corr blocks don't fit in design
         GO TO 9999
      ENDIF
cx      call dblepr(
cx     +     " Past",-1,avals,0)
      IF ((MOD(NRBD,NRBV).NE.0).OR.(MOD(NCBD,NCBV).NE.0)) THEN
         ERRCODE=17   !Corr blocks don't fit evenly in design
         GO TO 9999
      ENDIF
      IF (NRBV*NCBV.LE.1) THEN
         ERRCODE=18   !Corr block too small
         GO TO 9999
      ENDIF
      IF ((NRBV.LT.NRBD).OR.(NCBV.LT.NCBD)) THEN
         VCORRECT=.FALSE.
         IF (NMISSING.GT.0) THEN
            ERRCODE=52
            GO TO 9999
         ENDIF
      ENDIF
      IURIND=IVECIN(ISK+5)
c     Check that the A-value is appropriate
C     Other than A++ requires different groups
      IF ((IURIND.EQ.1).AND.(NGROUPS.EQ.1)) THEN
         ERRCODE=5
         GO TO 9999
      ENDIF
C     A22 requires more than 1 group 2 treatment
      IF ((IURIND.EQ.3).AND.(NINGRP(2).LE.1)) THEN
         ERRCODE=6
         GO TO 9999
      ENDIF
C     A11 requires more than 1 group 1 treatment
      IF ((IURIND.EQ.4).AND.(NINGRP(1).LE.1)) THEN
         ERRCODE=7
         GO TO 9999
      ENDIF
C     A1+ requires GROUP 1 and other treatments
      IF ((IURIND.EQ.5).AND.((NINGRP(1).EQ.0).OR.(NGROUPS.EQ.1))) THEN
         ERRCODE=5
         GO TO 9999
      ENDIF
C     Aa2,Aaa require group 1 and group 2 treatments
      IF ((IURIND.GT.5).AND.((NINGRP(1).EQ.0).OR.(NINGRP(2).EQ.0))) THEN
         ERRCODE=5
         GO TO 9999
      ENDIF
      ISD=DPHASE(JPHASE)
      OPTA=DVECIN(ISD+1)
c      print*, isk,isk+6,ivecin(isk+6)
      MAXINT=IVECIN(ISK+6)  !!!!! crashes here 2nd phase
      PCSTEP=DVECIN(ISD+2)
      LASTD=ISD+2
      ONESWAP=.TRUE.
      II=1
      ISWAP=SWPCODE(II)
cx      call dblepr(
cx     +     " Third",-1,avals,0)
      DO WHILE (ONESWAP.AND.(II.LT.NPD))
         IF (ISWAP.NE.SWPCODE(II)) ONESWAP = .FALSE.
         II=II+1
      ENDDO
      IF ((NTRT.EQ.NPR).AND.(IURIND.EQ.0).AND.ONESWAP)
     +     FIRSTSET = .TRUE.
C     Change order of SWPCODE from vec.dsgn to vec.corrblk
      CALL VECCOPY(SWPCODE,SWPCODE1,N,LASTPLOT+NPD)
      CALL ORDERA(SWPCODE1,SWPCODE,N,NRBD,NCBD,NRBD,
     +     NCBD,NRBV,NCBV,LASTPLOT)
c      CALL VECCOPY(PX,SWPCODE1,NNP,LASTPLOT+NPD)  !!c25
c      CALL ORDERA(SWPCODE1,PX,NNP,NRBD,NCBD,NRBD, !!c25
c     +     NCBD,NRBV,NCBV,LASTPLOT)             !!c25
      CALL GTSWPLST(NRBS,NCBS,NRBD,NCBD,NRBV,NCBV,PSWAP,NNQ,NSWAP,
     +     FIRSTSET,LASTPLOT,SWPCODE,N,PX)
      IF (NSWAP.LT.1) THEN
         ERRCODE=44  !no swaps in swaplist
         GO TO 9999
      ELSEIF (NSWAP.GT.NNQ) THEN
         ERRCODE=46
         GO TO 9999
      ENDIF
      LASTPLOT = LASTPLOT + NPD
      NPD=LASTPLOT
      NOBJ=IVECIN(ISK+7)
      LASTI=ISK+7
      IF (NOBJ*NTRT*(NTRT+1)/2.GT.1500*1500) THEN
         ERRCODE=47
         GO TO 9999
      ENDIF
      IF (NOBJ*NRBV*NCBV.GT.1500) THEN
         ERRCODE=31  !correlation matrix will be too large
         GO TO 9999
      ENDIF
C     End of FREAD2A
C     Set up an index for EXPTNO,CORR BLOCK NO and start plots
      CALL INDXSU(NRBD,NCBD,NRBV,NCBV,CORBNO,
     +     NNP,BSTART,100,NBLK)
      LASTV=0
      CALL ORDER(POSJ,NNP,NRBD,NCBD,NRBV,NCBV)
      DO J=1,NOBJ
         TOTOBJ = TOTOBJ + 1
         CALL ZEROMAT(VS,NNP,NNP)
         CALL ZEROMAT(XMAT,NNP,100)
         XLIM = 0
         !Get correlation info
C        Start of FREAD2C
         NPV = NRBV*NCBV
         IF (VCORRECT) THEN
            XLIM=XLIM+1
            DO JJ=1,NPV
               XMAT(JJ,XLIM)=1
            END DO
         ENDIF
C         LASTD=LASTD+DPHASE(JPHASE)
         LAM(J) = DVECIN(LASTD+1)
c         print*, lastd+1,' lam(j)= ',DVECIN(lastd+1)
         LASTD = LASTD+1
         LASTI=LASTI+1
         NBLKF=IVECIN(LASTI)
c         print*, lasti,' nblkf= ',IVECIN(lasti)
         DO I=1,NBLKF
            NRPB=IVECIN(LASTI+1)
c            print*, lasti+1,' nrpb= ',IVECIN(lasti+1)
            NCPB=IVECIN(LASTI+2)
c            print*, lasti+2,' ncpb= ',IVECIN(lasti+2)
            LASTI=LASTI+2
            LASTD=LASTD+1
            GBLK=DVECIN(LASTD)
c            print*, lastd,' gblk= ',DVECIN(lastd)
            IF (GBLK.GT.0D0) THEN
               CALL ZZDASH(VS,N,NRPB,NCPB,GBLK,NRBV,NCBV,BLKI,FRSTPLOT)
            ELSE
               CALL BLCKX2(XMAT,N,100,XLIM,NRPB,NCPB,NRBV,NCBV,BLKI,
     +              FRSTPLOT,ERRCODE)
               IF (ERRCODE.GT.0) GOTO 9999
            ENDIF
         ENDDO
         LASTI=LASTI+1
         LINFAC=IVECIN(LASTI)
         CALL LINCOV(XMAT,N,100,XLIM,LINFAC,NRBV,NCBV)
         RMOD=IVECIN(LASTI+1)
         CMOD=IVECIN(LASTI+2)
         LASTI=LASTI+2
         RHOR=DVECIN(LASTD+1)
         RHOC=DVECIN(LASTD+2)
         SCALE=DVECIN(LASTD+3)
         LASTD=LASTD+3
         CALL VFORM3(VS,N,RMOD,CMOD,RHOR,RHOC,SCALE,
     +        NRBV,NCBV)
         BSWAP = 0
         IF ((NBLKF.EQ.1).AND.(LINFAC.EQ.0).AND.
     +        (RHOR.EQ.0D0).AND.(RHOC.EQ.0D0))  THEN
            BSWAP = 1
            IF (NPV.LT.NRBD*NCBD) THEN
               NVREP = NRBD*NCBD/NPV
               L=BLKI(NPV)
               DO I=2,NVREP
                  DO JJ=1,NCBV
                     DO K=1,NRBV
                        BLKI(K+NRBV*(JJ-1)+NPV*(I-1)) =
     +                       BLKI(K+NRBV*(JJ-1))+L*(I-1)
                     END DO
                  END DO
               END DO
            END IF
         END IF
C        End of FREAD2C

         IF (NMISSING.EQ.0) THEN
            LASTV=(J-1)*NRBV*NCBV
         ELSE
            LASTV=(J-1)*NOCC
         ENDIF

c     want to zero the elements of vs that correspond to zero elements of px !!!!
c          need to check that the order of px corresponds to the order of vs
         CALL ORDERA(PX,BESTPX,NNP,NRBD,NCBD,NRBD,
     +        NCBD,NRBV,NCBV,FRSTPLOT) !BESTPX now orde-
c     CALL RESORT(PX,BESTPX,POSI,N,NPD)
c     need warning if nrbv*ncbv < nrbd*ncbd and nmissing != 0
c      MISSING PLOTS MUST BE IN THE SAME POSITIONS IN EACH CORR.BLK!!
         IF (NMISSING.GT.0) THEN
            CALL SUBMAT(NNP,VS,IPOSV,NOCC) !LASTV
            CALL SUBCOV(XMAT,NNP,100,IPOSV,NOCC,XLIM)
            NPV=NOCC            !reset size of vmatrix - adjust for MV
         ENDIF
c         print*, 'before CORRECTA'
cttt      end do
cttt      do kkk=1
c         call dblepr("call to dblepr before correcta",-1,avals,0)
         CALL CORRECTA(VS,VSI,NNP,NPV,XMAT,100,XLIM, !changed NOCC to NPV
     +        LASTV)
c         print*, 'after CORRECTA'
         IF (NMISSING.EQ.0) THEN
            CALL FORMCA(NPV,NNP,NNP*NNP,NTRT,VSI,CX,BESTPX,
     +           NRBD*NCBD,FRSTPLOT,LASTV,totobj,VGAMMA)
         ELSE
c            print*, 'before FORMCAM'
            CALL FORMCAM(NOCC,NNP,NNP*NNP,NTRT,VSI,CX,BESTPX,
     +           FRSTPLOT,LASTV,totobj,VGAMMA,IPOSV)
c            print*, 'after FORMCAM'
         ENDIF
         LASTV = LASTV + NOCC   !NRBV*NCBV
      END DO
      FRSTPLOT = FRSTPLOT + NRBD*NCBD
c      print*, 'Start DO loop, TOTOBJ'
      DO K=1,TOTOBJ
         CALL RVCOPY2(CX,CI,NNP*NNP,NTRT*(NTRT+1)/2,
     +        (K-1)*NTRT*(NTRT+1)/2,0)
         CALL GETINV2(NTRT,NNP*NNP,CI,CI2)
         CALL RVCOPY2(CI2,CX,NNP*NNP,NTRT*(NTRT+1)/2,
     +        0,(K-1)*NTRT*(NTRT+1)/2)
      END DO
      CALL AVALIT2(NTRT,NNP*NNP,CX,AVALS,VCORRECT,TOTOBJ,
     +     LAM,10,IURIND,TGRP,NINGRP,200,NGROUPS,VGAMMA)
c      print*, avals
C         CALL AVALIT(NTRT,950,CI,AVAL,VCORRECT)
      tmpa(1)=dble(jphase)
      tmpa(2)=0d0
      tmpa(3)=avals(totobj+1)
      call dblepr(" ",0,tmpa,3)
      CALL VECCOPY(BESTPX,PX,NNP,NPD)
      CALL RVCOPY2(CX,CI,NNP*NNP,TOTOBJ*NTRT*(NTRT+1)/2,0,0)
      CALL RESORT(PX,BESTPX,POSJ,NNP,NPD)
C     Start of FREAD3A
      NINTERCH=0
      TYPE=1
      TDESC=0
      SWAPRPT=2
      PCTEST=100
      TLEN=50
      SBAN=1
      REPX=2
      CHAOS=2
      CYCMAX=25
      INCSB=1.1D0
      DECSB=0.9D0
      CALL RTS(PX,N,NPD,VSI,VCORRECT,CI,NNP*NNP,NTRT,AVALS,PSWAP,NNQ,
     +     NSWAP,TYPE,TDESC,TLEN,PCTEST,PCSTEP,SWAPRPT,
     +     SBAN,NINTERCH,TNISUB,OPTA,MAXINT,REPX,CHAOS,
     +     CYCMAX,INCSB,DECSB,10,TOTOBJ,NOBJ,
     +     LAM,NEXPT,BSTART,100,CORBNO,BLKI,BSWAP,
     +     IURIND,POSI,
     +     TGRP,NINGRP,200,NGROUPS,TREP,VGAMMA,
     +     ALLREPD,NPHS,IPOSV,NMISSING,NOCC,IPOSD,ERRCODE,
     +     U,NU,CV,CD,CM,I97,J97)
      TNINT=NINTERCH !TNINT+TNISUB
      IVECIN(IPHASE(JPHASE)+6) = TNINT
      IF (ERRCODE.NE.0) GO TO 9999
c     End of FREAD3A
                                !Put design in VEC.DSGN order before contin
      CALL VECCOPY(PX,BESTPX,NNP,NPD)
      CALL VECCOPY(SWPCODE,SWPCODE1,NNP,NPD)
      CALL ORDERA(BESTPX,PX,NNP,NRBD,NCBD,
     +     NRBV,NCBV,NRBD,NCBD,0)
                                !Put SWPCODE in rep order before contin
      CALL ORDERA(SWPCODE1,SWPCODE,NNP,NRBD,NCBD,
     +     NRBV,NCBV,NRBD,NCBD,0)
      NSWAP = 0
 9999 CONTINUE
      RETURN
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE ORDER(POSI,N,NRBD,NCBD,NRBR,NCBR)
c       subroutine to form a vector of plot positions
c       when plots are in rep order [vec(rep 1), vec(rep2) etc]
c       posi is the corresponding plot number of the field layout
c         [vec(dsgn)]
      INTEGER N
      INTEGER POSI(N),NRBR,NCBR,NPR,NCR,NRR,NRBD
      INTEGER ICNT,I,J,K,L
      NPR = NRBR*NCBR
      NCR = NCBD/NCBR
      NRR = NRBD/NRBR
      ICNT = 1
      DO I=1,NCR
         DO J=1,NRR
            DO K=1,NCBR
               DO L=1,NRBR
                  POSI(ICNT) =  L
     +                 + NRBD*(K-1) + NRBR*(J-1) + NRR*NPR*(I-1)
                  ICNT = ICNT + 1
               END DO
            END DO
         END DO
      END DO
c      RETURN
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      subroutine ranmar(RVEC,LEN,U,NU,CV,CD,CM,I97,J97)
C This is the random number generator proposed by George Marsaglia in
C Florida State University Report: FSU-SCRI-87-50
C It was slightly modified by F. James to produce an array of pseudorandom
C numbers.
      INTEGER LEN,NU
      REAL*8 RVEC(LEN),uni,CV,CD,CM,U(NU)
      integer ivec,I97,J97

      do ivec = 1, LEN
         uni = U(I97) - U(J97)
         if( uni .lt. 0.0d0 ) uni = uni + 1.0d0
         U(I97) = uni
         I97 = I97 - 1
         if(I97 .eq. 0) I97 = 97
         J97 = J97 - 1
         if(J97 .eq. 0) J97 = 97
         CV = CV - CD
         if( CV .lt. 0.0d0 ) CV = CV + CM
         uni = uni - CV
         if( uni .lt. 0.0d0 ) uni = uni + 1.0d0
         RVEC(ivec) = uni
         end do
      return
      end
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE SORT2(N,RA,IB)
C     THIS IS SORT2 FROM THE NUMERICAL RECIPES BOOK
      INTEGER N, L, IR, I, J
      REAL*8 RA(N), RRA
      INTEGER IB(N), RIB
      L = N/2+1
      IR=N
   10 CONTINUE
        IF (L.GT.1) THEN
          L=L-1
          RRA=RA(L)
          RIB=IB(L)
        ELSE
          RRA=RA(IR)
          RIB=IB(IR)
          RA(IR)=RA(1)
          IB(IR)=IB(1)
          IR=IR-1
          IF (IR.EQ.1) THEN
            RA(1)=RRA
            IB(1)=RIB
            RETURN
          ENDIF
        ENDIF
        I=L
        J=L+L
   20   IF (J.LE.IR) THEN
           IF (J.LT.IR) THEN
              IF (RA(J).LT.RA(J+1)) J=J+1
           ENDIF
           IF (RRA.LT.RA(J)) THEN
              RA(I)=RA(J)
              IB(I)=IB(J)
              I=J
              J=J+J
           ELSE
              J=IR+1
           ENDIF
        GO TO 20
        ENDIF
        RA(I)=RRA
        IB(I)=RIB
      GO TO 10
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE ZEROMAT(XMAT,N,M)
      REAL*8 XMAT(N,M)
      DO I=1,N
         DO J=1,M
            XMAT(I,J)=0D0
         END DO
      END DO
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE ZEROVEC(XVEC,N)
      REAL*8 XVEC(N)
      DO I=1,N
         XVEC(I)=0D0
      END DO
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE VECCOPY(X,XCOPY,N,NP)
      INTEGER X(N),XCOPY(N)
      DO I=1,NP
         XCOPY(I) = X(I)
      END DO
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE RVCOPY2(X,XCOPY,N,NP,NX0,NXC0)
      REAL*8 X(N),XCOPY(N)
      INTEGER NX0,NXC0
      DO I=1,NP
         XCOPY(I+NXC0) = X(I+NX0)
      END DO
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE RVCCOPY(X,XCOPY,N,NP)
      REAL*8 X(N),XCOPY(N)
      DO I=1,NP
         XCOPY(I) = X(I)
      END DO
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE RESORT(BESTPX,PX,POSI,N,NPD)
      INTEGER N,NPD
      INTEGER BESTPX(N),PX(N),POSI(N)

      DO I=1,NPD
         JJ=POSI(I)
         PX(JJ)=BESTPX(I)
      END DO
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE GTSWPLST(NRBS,NCBS,NRBD,NCBD,NRBV,NCBV,PSWAP,NNQ,NSWAP,
     +     FIRSTSET,LASTPLOT,SWPCODE,N,PX)
      INTEGER R1,NPR,NREP,L,OFFSET,LASTPLOT
      INTEGER NRBS,NCBS,NRBD,NCBD,NRBV,NCBV,P1,P2,PLOTID
      INTEGER PSWAP(NNQ,2),NSWAP,SWPCODE(N),PX(N)
      LOGICAL FIRSTSET
C    !Subroutine to add to the swap list
C      ! with PSWAP(I,:) being the plot numbers P1,P2 pairs to swap
C      ! with 500 plots there are xxx,xxx potential swaps.
      NPR = NRBS*NCBS
      nrr = nrbd/nrbs
      if (mod(nrbd,nrbs).ne.0) nrr = nrr+1
      ncr = ncbd/ncbs
      if (mod(ncbd,ncbs).ne.0) ncr = ncr+1
      nrep = nrr*ncr
c      NREP = NRBD*NCBD/NPR
      R1 = 1
      IF (FIRSTSET) R1 = 2      !First swapblock not swapped
      L=NSWAP
      DO K=R1,NREP
         OFFSET=LASTPLOT
         DO I=1,NPR-1
            P1 = OFFSET+PLOTID(NRBD,NCBD,I+NPR*(K-1),NRBS,NCBS,
     +           NRBV,NCBV)
            if ((SWPCODE(p1).GT.0).AND.(PX(P1).GT.0)) then
C     Rewrite I and J in terms of corr plots
               DO J=I+1,NPR
                  P2 = OFFSET+PLOTID(NRBD,NCBD,J+NPR*(K-1),NRBS,NCBS,
     +                 NRBV,NCBV)
                  if ((SWPCODE(p2).EQ.SWPCODE(p1)).AND.(PX(P2).GT.0))
     +                 then
                     L=L+1
                     IF (L.LE.NNQ) THEN
                        PSWAP(L,1) = P1
                        PSWAP(L,2) = P2
                     ENDIF
                  endif
               END DO
            endif
         END DO
      END DO
C      print 911, (i,pswap(i,1),pswap(i,2),i=nswap+1,l)
C 911  format(3i4)
      NSWAP=L
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      FUNCTION PLOTID(NR,NC,P1,NR1,NC1,NR2,NC2)
      INTEGER NR,NC,P1,NR1,NC1,PLOTID,NR2,NC2
      INTEGER REP1,ROW1,COL1,PR1,NRR1,NCR1,NRR2
      INTEGER ROW0,COL0
      INTEGER RR2,CR2,REP2,ROW2,COL2

      REP1 = P1/(NR1*NC1)       !Identify the rep under layout 1
      PR1 = MOD(P1,NR1*NC1)     !Identify the plot in this rep
      IF (PR1.EQ.0) THEN
         PR1 = NR1*NC1          !Plot (vec order) layout 1
         ROW1 = NR1             !Row layout 1
         COL1 = NC1             !Col layout 1
      ELSE
         REP1 = REP1 + 1        !Adjust calculated rep, ceiling
         ROW1 = MOD(PR1,NR1)    !Row layout 1
         IF (ROW1.EQ.0) ROW1 = NR1
         COL1 = PR1/NR1         !Col layout 1
         IF (MOD(PR1,NR1).NE.0) COL1 = COL1 + 1
      END IF
      NRR1 = NR/NR1             !No. of rep rows layout 1
      if (mod(nr,nr1).ne.0) nrr1=nrr1+1
      NCR1 = NC/NC1             !No. of rep cols layout 1
      if (mod(nc,nc1).ne.0) ncr1=ncr1+1
      ROW0 = ROW1 + NR1*(MOD(REP1,NRR1)-1)
      IF (MOD(REP1,NRR1).EQ.0) ROW0 = ROW0 + NR1*NRR1
      COL0 = COL1 + NC1*(REP1/NRR1)
      IF (MOD(REP1,NRR1).EQ.0) COL0 = COL0 - NC1
      if ((row0.gt.nr).or.(col0.gt.nc)) then
         plotid = -1
      else
         RR2 = ROW0/NR2
         NRR2 = NR/NR2
         IF (MOD(ROW0,NR2).NE.0) RR2 = RR2 + 1
         CR2 = COL0/NC2
         IF (MOD(COL0,NC2).NE.0) CR2 = CR2 + 1
         REP2 = RR2+NRR2*(CR2-1)
         ROW2 = MOD(ROW0,NR2)
         IF (ROW2.EQ.0) ROW2 = NR2
         COL2 = MOD(COL0,NC2)
         IF (COL2.EQ.0) COL2 = NC2
         PLOTID = ROW2 + NR2*(COL2-1) + NR2*NC2*(REP2-1)
      endif
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE GETINV(N,NP,A,AINV)
C       THIS SUBROUTINE CALLS THE FOLLOWING SUBROUTINES IN
C       CALCULATING THE INVERSE OF A MATRIX
C       SVDCMP
C       SVDINV
C
C     THE SUBROUTINE WILL CALCULATE THE INVERSE OF MATRIX VMOUT AND
C       STORE IT IN MATRIX VINV
C       ** NOTE THE CONTENTS OF MATRIX A ARE DESTROYED IN THE PROCESS **
C
      PARAMETER (NNP = 1500)
      REAL*8 A(NP,NP),AINV(NP,NP),V(NNP,NNP)
      REAL*8 W(NNP)
c      call dblepr("call to dblepr before svdcmp",-1,w,0)
      call svdcmp(A,N,N,NP,NP,W,V)
c      call dgesvd('O','A',N,N,A,NP,W,AINV,NP,V,N,work,67*NNP,info)
      call svdinv(A,V,AINV,N,NP,W)
      RETURN
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE GETINV2(N,NP,AV,AVINV)
C       THIS SUBROUTINE CALLS THE FOLLOWING SUBROUTINES IN
C       CALCULATING THE INVERSE OF A MATRIX
C       SVDCMP
C       SVDINV
C
C     THE SUBROUTINE WILL FORM A MATRIX A FROM VECTOR AVEC
C     CALCULATE ITS INVERSE AINV
C       STORE IT IN VECTOR AVINV
C       ** NOTE THE CONTENTS OF MATRIX A ARE DESTROYED IN THE PROCESS **
C
      PARAMETER (NNP = 1500)
      REAL*8 AV(NP),AVINV(NP)
      REAL*8 A(NNP,NNP),AINV(NNP,NNP),V(NNP,NNP)
      REAL*8 W(NNP)
      A(1,1) = AV(1)
      DO I = 2,N
         DO J = 1,I-1
            A(I,J) = AV(I*(I-1)/2+J)
            A(J,I) = A(I,J)
         END DO
         A(I,I) = AV(I*(I+1)/2)
      END DO
      call svdcmp(A,N,N,NNP,NNP,W,V)
c      call dgesvd('O','A',N,N,A,NNP,W,AINV,NNP,V,N,work,67*NNP,info)
      call svdinv(A,V,AINV,N,NNP,W)
      AVINV(1) = AINV(1,1)
      DO I = 2,N
         DO J = 1,I-1
            AVINV(I*(I-1)/2+J) = AINV(I,J)
         END DO
         AVINV(I*(I+1)/2) = AINV(I,I)
      END DO
      RETURN
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE SVDINV(A,B,C,N,NP,W)
      REAL*8 A(NP,NP),B(NP,NP),C(NP,NP)
      REAL*8 W(NP),WMAX,WMIN
      WMAX=0D0
      DO 4 J=1,N
         IF (W(J).GT.WMAX) WMAX=W(J)
 4    CONTINUE
      WMIN=WMAX*1D-6
      DO 5 J=1,N
         IF (ABS(W(J)).LT.WMIN) THEN
            W(J)=0D0
         ELSE
            W(J)=1/W(J)
         ENDIF
 5    CONTINUE
      DO 30 I=1,N
         DO 20 J=1,N
            C(I,J) = 0D0
            DO 10 K=1,N
               C(I,J)=C(I,J)+A(I,K)*B(J,K)*W(K)
 10         CONTINUE
 20      CONTINUE
 30   CONTINUE
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE svdcmp(a,m,n,mp,np,w,v)
      INTEGER m,mp,n,np,NMAX
      REAL*8 a(mp,np),v(np,np),w(np)
      PARAMETER (NMAX = 1500)
C     USES pythag
C      Given a matrix a(1:m,1:n), with physical dimensions mp by np, this
C      routine computes its singular value decomposition,
C      A = U \Delta W \Delta V T . The matrix U replaces a on output. The
C      diagonal matrix of singular values W is output as a vector w(1:n).
C      The matrix V (not the
C      transpose V T ) is output as v(1:n,1:n).
      INTEGER i,its,j,jj,k,l,nm,itry
      REAL*8 anorm,c,f,g,h,s,scale,x,y,z,rv1(NMAX),pythag
      g=0D0
      scale=0D0
      anorm=0D0
      itry=0
      do i=1,n                  !25
         l=i+1
         rv1(i)=scale*g
         g=0D0
         s=0D0
         scale=0D0
         if(i.le.m)then
            do k=i,m            !11
               scale=scale+abs(a(k,i))
            enddo               !11
            if(scale.ne.0D0)then
               do k=i,m         !12
                  a(k,i)=a(k,i)/scale
                  s=s+a(k,i)*a(k,i)
               enddo            !12
               f=a(i,i)
               g=-sign(sqrt(s),f)
               h=f*g-s
               a(i,i)=f-g
               do j=l,n         !15
                  s=0D0
                  do k=i,m      !13
                     s=s+a(k,i)*a(k,j)
                  enddo         !13
                  f=s/h
                  do k=i,m      !14
                     a(k,j)=a(k,j)+f*a(k,i)
                  enddo         !14
               enddo            !15
               do k=i,m         !16
                  a(k,i)=scale*a(k,i)
               enddo            !16
            endif
         endif
         w(i)=scale *g
         g=0D0
         s=0D0
         scale=0D0
         if((i.le.m).and.(i.ne.n))then
            do k=l,n            !17
               scale=scale+abs(a(i,k))
            enddo               !17
            if(scale.ne.0D0)then
               do k=l,n         !18
                  a(i,k)=a(i,k)/scale
                  s=s+a(i,k)*a(i,k)
               enddo            !18
               f=a(i,l)
               g=-sign(sqrt(s),f)
               h=f*g-s
               a(i,l)=f-g
               do k=l,n         !19
                  rv1(k)=a(i,k)/h
               enddo            !19
               do j=l,m         !23
                  s=0D0
                  do k=l,n      !21
                     s=s+a(j,k)*a(i,k)
                  enddo         !21
                  do k=l,n      !22
                     a(j,k)=a(j,k)+s*rv1(k)
                  enddo         !22
               enddo            !23
               do k=l,n         !24
                  a(i,k)=scale*a(i,k)
               enddo            !24
            endif
         endif
         anorm=max(anorm,(abs(w(i))+abs(rv1(i))))
      enddo                     !25
      do i=n,1,-1               !32Accumulation of right-hand transformations.
         if(i.lt.n)then
            if(g.ne.0D0)then
               do j=l,n         !26Double division to avoid possible underflow
                  v(j,i)=(a(i,j)/a(i,l))/g
               enddo            !26
               do j=l,n         !29
                  s=0D0
                  do k=l,n      !27
                     s=s+a(i,k)*v(k,j)
                  enddo         !27
                  do k=l,n      !28
                     v(k,j)=v(k,j)+s*v(k,i)
                  enddo         !28
               enddo            !29
            endif
            do j=l,n            !31
               v(i,j)=0D0
               v(j,i)=0D0
            enddo               !31
         endif
         v(i,i)=1D0
         g=rv1(i)
         l=i
      enddo                     !32
      do i=min(m,n),1,-1        !39Accumulation of left-hand transformations.
         l=i+1
         g=w(i)
         do j=l,n               !33
            a(i,j)=0D0
         enddo                  !33
         if(g.ne.0D0)then
            g=1D0/g
            do j=l,n            !36
               s=0D0
               do k=l,m         !34
                  s=s+a(k,i)*a(k,j)
               enddo            !34
               f=(s/a(i,i))*g
               do k=i,m         !35
                  a(k,j)=a(k,j)+f*a(k,i)
               enddo            !35
            enddo               !36
            do j=i,m            !37
               a(j,i)=a(j,i)*g
            enddo               !37
         else
            do j= i,m           !38
               a(j,i)=0D0
            enddo               !38
         endif
         a(i,i)=a(i,i)+1D0
      enddo                     !39
      do k=n,1,-1               !49Diagonalization of the bidiagonal form:
                                !Loop over singular values, and over allowed
                                ! iterations.
         do its=1,30            !48
            do l=k,1,-1         !41Test for splitting.
               nm=l-1           !Note that rv1(1) is always zero.
               if((abs(rv1(l))+anorm).eq.anorm) goto 2
               if((abs(w(nm))+anorm).eq.anorm) goto 1
            enddo               !41
 1          c=0D0               !Cancellation of rv1(l), if l > 1.
            s=1D0
            do i=l,k            !43
               f=s*rv1(i)
               rv1(i)=c*rv1(i)
               if((abs(f)+anorm).eq.anorm) goto 2
               g=w(i)
               h=pythag(f,g)
               w(i)=h
               h=1D0/h
               c=(g*h)
               s=-(f*h)
               do j=1,m         !42
                  y=a(j,nm)
                  z=a(j,i)
                  a(j,nm)=(y*c)+(z*s)
                  a(j,i)=-(y*s)+(z*c)
               enddo            !42
            enddo               !43
 2          z=w(k)
            if(l.eq.k)then      !Convergence.
               if(z.lt.0D0)then !Singular value is made nonnegative.
            w(k)=-z
            do j=1,n            !44
               v(j,k)=-v(j,k)
            enddo               !44
         endif
         goto 3
      endif
      if(its.eq.30) then
         itry=itry+1
c         print*, 'svd attempt',itry
c         if (itry.gt.125) stop !pause 'no convergence in svdcmp'
      endif
      x=w(l)                    !Shift from bottom 2-by-2 minor.
      nm=k-1
      y=w(nm)
      g=rv1(nm)
      h=rv1(k)
      f=((y-z)*(y+z)+(g-h)*(g+h))/(2D0*h*y)
      g=pythag(f,1D0)
      f=((x-z)*(x+z)+h*((y/(f+sign(g,f)))-h))/x
      c=1D0                     !Next QR transformation:
      s=1D0
      do j=l,nm                 !47
         i=j+1
         g=rv1(i)
         y=w(i)
         h=s*g
         g=c*g
         z=pythag(f,h)
         rv1(j)=z
         c=f/z
         s=h/z
         f= (x*c)+(g*s)
         g=-(x*s)+(g*c)
         h=y*s
         y=y*c
         do jj=1,n              !45
            x=v(jj,j)
            z=v(jj,i)
            v(jj,j)= (x*c)+(z*s)
            v(jj,i)=-(x*s)+(z*c)
         enddo                  !45
         z=pythag(f,h)
         w(j)=z                 !Rotation can be arbitrary if z = 0.
         if(z.ne.0D0)then
            z=1D0/z
            c=f*z
            s=h*z
         endif
         f= (c*g)+(s*y)
         x=-(s*g)+(c*y)
         do jj=1,m              !46
            y=a(jj,j)
            z=a(jj,i)
            a(jj,j)= (y*c)+(z*s)
            a(jj,i)=-(y*s)+(z*c)
         enddo                  !46
      enddo                     !47
      rv1(l)=0D0
      rv1(k)=f
      w(k)=x
      enddo                     !48
 3    continue
      enddo                     !49
      return
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      FUNCTION pythag(a,b)
      REAL*8 a,b,pythag
C     computes (a 2 + b 2 ) 1=2 without destructive underflow or overflow.
      REAL*8 absa,absb
      absa=abs(a)
      absb=abs(b)
      if(absa.gt.absb)then
         pythag=absa*sqrt(1D0+(absb/absa)**2)
      else
         if(absb.eq.0D0)then
            pythag=0D0
         else
            pythag=absb*sqrt(1D0+(absa/absb)**2)
         endif
      endif
      return
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE XDX(V,X,TXV,XVX,N,M1,M2,N1,N2)
      INTEGER N,M1,M2,N1,N2
      REAL*8 V(N,N),X(M1,M2),TXV(M2,M1),XVX(N,N),TMP1,TMP2
      DO M=1,N2
         DO I=1,N2
            XVX(I,M)=0
            TMP1=0
            DO K=1,N1
               TXV(I,K)=0
               TMP2=0
               DO J=1,N1
                  TMP2=TMP2+X(J,I)*V(J,K)
               END DO
               TXV(I,K)=TMP2
               TMP1=TMP1+TMP2*X(K,M)
            END DO
            XVX(I,M)=TMP1
         END DO
      END DO
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE CORRECTA(VS,VSI,N,NPV,XMAT,M,XLIM,
     +     LASTV)
      PARAMETER (NQ = 1500)
      INTEGER N,NPV,M,XLIM,LASTV
      REAL*8 VS(N,N),VSI(N,N),XMAT(N,M)
      REAL*8 TXVSI(100,NQ),TXVSIX(NQ,NQ),VSTMP(NQ,NQ)

C     On input VS is a NPV x NPV matrix, VSI is a partitioned matrix
C     in NPVi x NPVi blocks.  On exit the corrected inverse of VS is
C     in the correct position of VSI

      CALL GETINV(NPV,N,VS,VSTMP) ! VSTMP contains inverse vcov
c      IF (VCORRECT) THEN  !@@@@@@@@@@@@@@@
      IF (XLIM.GT.0) THEN  !@@@@@@@@@@@@@@@
         CALL XDX(VSTMP,XMAT,TXVSI,TXVSIX,NQ,NQ,100,NPV,XLIM)
         CALL GETINV(XLIM,NQ,TXVSIX,VS) ! VS contains inv(t(x)vx)
         CALL XDX(VS,TXVSI,XMAT,TXVSIX,NQ,100,NQ,XLIM,NPV)
                                ! TXVSIX contains t(v)xVSt(x)v
         DO I=1,NPV
            DO J=1,NPV
               VSI(LASTV+I,J)=VSTMP(I,J)-TXVSIX(I,J)
            END DO
         END DO
C         VCORRECT=.TRUE.
      ELSE
         DO I=1,NPV
            DO J=1,NPV
               VSI(LASTV+I,J)=VSTMP(I,J)
            END DO
         END DO
C         VCORRECT=.FALSE.
      END IF
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE ORDERA(PX1,PX2,N,NRBD,NCBD,NRB1,NCB1,NRB2,NCB2,
     +     FRSTPLOT)
      INTEGER N,NRBD,NCBD,NRB1,NCB1,NRB2,NCB2,NPD
      INTEGER PX1(N),PX2(N),I,J,PLOTID,FRSTPLOT
      NPD = NRBD*NCBD
      DO I = 1,NPD
         J = PLOTID(NRBD,NCBD,I,NRB1,NCB1,NRB2,NCB2)
         PX2(FRSTPLOT+J) = PX1(FRSTPLOT+I)
      END DO
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE FORMCA(NPV,NP,MP,NVAR,VMAT,CM,IDES,NPD,FRSTPLOT,
     +     LASTV,NCMAT,VGAMMA)
      PARAMETER (NQ = 1500)
      REAL*8 VMAT(NP,NP),CM(MP),VMI(NQ,NQ),CMULT,VGAMMA,VGAMMAI
      INTEGER IDES(NP),NPD,NVAR,P1,P2,T1,T2,FRSTPLOT,LASTV,NPV
      INTEGER COFFSET
C        THIS SUBROUTINE IS SUPPOSED TO FORM THE NVAR x NVAR
C        VARCOV MATRIX D'VD
C        FIRST ZERO CM BEFORE SUMMING THE PARTS OF VMAT PICKED OUT
C        BY THE DESIGN
C      CALL ZEROMAT(CM,MP,MP)
C     On entry: VMAT = partitioned corrected vcov matrix NPVi x NPVi
C                 CM = partitioned info matrix NTRTi x NTRT
C               IDES = full design so far
c      call zerovec(cm,mp)
      COFFSET = NVAR*(NVAR+1)/2*(NCMAT-1)
      DO I=1,NPV-1
         DO J=I+1,NPV
            VMI(I,J) = VMAT(LASTV+I,J)
            VMI(J,I) = VMI(I,J)
         END DO
         VMI(I,I) = VMAT(LASTV+I,I)
      END DO
      VMI(NPV,NPV) = VMAT(LASTV+NPV,NPV)
      NVREP=NPD/NPV
      DO I=1,NVREP
         DO J=1,NPV
            P1=FRSTPLOT+J+NPV*(I-1)
            T1=IDES(P1)
            DO K=1,NPV
               CMULT=1D0
               P2=FRSTPLOT+K+NPV*(I-1)
               T2=IDES(P2)
C              ########## CMULT used to zero plots outside dsgn
C               IF ((T2.GT.MAXT).OR.(T1.GT.MAXT)) CMULT=0D0 !changed from 1D0
               IF ((T2.EQ.0).OR.(T1.EQ.0)) then
                  CMULT=0D0     !changed from 1D0
                  ICPOS=0
               else
                  IF (T1.GT.T2) THEN
                     ICPOS = COFFSET+T1*(T1-1)/2+T2
                     CM(ICPOS)=CM(ICPOS)+CMULT*VMI(J,K)/2D0
                  ELSE IF (T1.EQ.T2) THEN
                     ICPOS = COFFSET+T1*(T1+1)/2
                     CM(ICPOS)=CM(ICPOS)+CMULT*VMI(J,K)
                  ELSE
                     ICPOS = COFFSET+T2*(T2-1)/2+T1
                     CM(ICPOS)=CM(ICPOS)+CMULT*VMI(J,K)/2D0
                  ENDIF
               end if
            END DO
         END DO
      END DO
      IF (VGAMMA.GT.1D-9) THEN
         VGAMMAI=1D0/VGAMMA
         DO I=1,NVAR
            CM(COFFSET+I*(I+1)/2) = CM(COFFSET+I*(I+1)/2) + VGAMMAI
         END DO
      END IF
      RETURN
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE AVALIT2(NVAR,NP,CM,AVALS,VCORRECT,TOTOBJ,LAM,NL,
     +     IURIND,TGRP,NINGRP,NG,NGROUPS,VGAMMA)
      REAL*8 CM(NP),LAM(NL),AVALS(NL)
      REAL*8 SUMA,TRII(200),SSCIJ(20100),VGAMMA,TVAR
      INTEGER TOTOBJ,NVAR,NP,NL,IURIND,NCLEN
      INTEGER TGRP(NP),NINGRP(NG),NCOMPARE
      LOGICAL VCORRECT
c     Modified: VCORRECT is true unless CORR BLOCKS smaller than DESIGN
      NCLEN = NVAR*(NVAR+1)/2
      TVAR = DBLE(NVAR)
      SUMA = 0D0
      DO K=1,TOTOBJ
         CALL ZEROVEC(TRII,200)
         CALL ZEROVEC(SSCIJ,20100)
         AVALS(K) = 0D0
         IF (((IURIND.EQ.0).OR.(IURIND.EQ.2)).AND.(VGAMMA.LT.1D-9).AND.
     +        VCORRECT) THEN
            DO I=1,NVAR
               AVALS(K)=AVALS(K)+CM((K-1)*NCLEN+I*(I+1)/2)
            END DO
            AVALS(K)=2D0*AVALS(K)/(TVAR-1D0)  !CC
         ELSE
            I=1
            IG=TGRP(I)
            TRII(IG) = TRII(IG) + CM((K-1)*NCLEN+I*(I+1)/2)
            SSCIJ(IG*(IG+1)/2) = SSCIJ(IG*(IG+1)/2) +
     +           CM((K-1)*NCLEN+I*(I+1)/2)
            DO I=2,NVAR
               IG=TGRP(I)
               TRII(IG) = TRII(IG) + CM((K-1)*NCLEN+I*(I+1)/2)
               SSCIJ(IG*(IG+1)/2) = SSCIJ(IG*(IG+1)/2) +
     +              CM((K-1)*NCLEN+I*(I+1)/2)
               DO J=1,I-1
                  JG=TGRP(J)
                  IF (IG.EQ.JG) THEN
                     SSCIJ(IG*(IG-1)/2+JG) = SSCIJ(IG*(IG-1)/2+JG) +
     +                    2D0*CM((K-1)*NCLEN+I*(I-1)/2+J)
                  ELSE
                     ijg = ig*(ig-1)/2+jg
                     if (ig.lt.jg) ijg = jg*(jg-1)/2 + ig
c                     SSCIJ(IG*(IG-1)/2+JG) = SSCIJ(IG*(IG-1)/2+JG) +
                     SSCIJ(IJG) = SSCIJ(IJG) +
     +                    CM((K-1)*NCLEN+I*(I-1)/2+J)
                  END IF
               END DO
            END DO
            IF ((IURIND.EQ.0).OR.(IURIND.EQ.2))  THEN !Ord A-value
               AVALS(K) = TRII(1)-SSCIJ(1)/TVAR
c               DO I=2,NVAR
               DO I=2,NGROUPS
                  AVALS(K) = AVALS(K)+TRII(I)-SSCIJ(I*(I+1)/2)/TVAR
                  DO J=1,(I-1)
                     AVALS(K) = AVALS(K)-2D0*SSCIJ(I*(I-1)/2+J)/TVAR
                  END DO
               END DO
               AVALS(K) = 2D0*AVALS(K)/(TVAR-1D0)
            ELSE IF (IURIND.EQ.3) THEN !Test vs Test, Group 2 trts
               AVALS(K) = 2D0*(TRII(2) - SSCIJ(3)/DBLE(NINGRP(2)))/
     +              DBLE(NINGRP(2)-1)
            ELSE IF (IURIND.EQ.4) THEN !Check vs Check, Group 1 trts
               AVALS(K) = 2D0*(TRII(1) - SSCIJ(1)/DBLE(NINGRP(1)))/
     +              DBLE(NINGRP(1)-1)
            ELSE IF (IURIND.EQ.1) THEN !Gp vs Gp
               NCOMPARE = 0
               AVALS(K) = DBLE(NVAR-NINGRP(1))*TRII(1)
               DO I=2,NGROUPS
                  AVALS(K) = AVALS(K) + DBLE(NVAR-NINGRP(I))*TRII(I)
                  DO J=1,(I-1)
                  AVALS(K)=AVALS(K)-2D0*SSCIJ(I*(I-1)/2+J)
                     NCOMPARE=NCOMPARE+NINGRP(I)*NINGRP(J)
                  END DO
               END DO
               AVALS(K) = AVALS(K)/DBLE(NCOMPARE)
            ELSE IF (IURIND.EQ.5) THEN !Gp1 vs other Gps
               NCOMPARE = ningrp(1)*(nvar-ningrp(1))
               AVALS(K) = DBLE(NVAR-NINGRP(1))*TRII(1)
               DO I=2,NGROUPS
                  AVALS(K) = AVALS(K) + DBLE(NINGRP(1))*TRII(I)
                  AVALS(K)=AVALS(K)-2D0*SSCIJ(I*(I-1)/2+1)
               END DO
               AVALS(K) = AVALS(K)/DBLE(NCOMPARE)
            ELSE IF (IURIND.EQ.6) THEN !Test vs Av. Check
               AVALS(K) = SSCIJ(1)/DBLE(NINGRP(1)*NINGRP(1)) +
     +              TRII(2)/DBLE(NINGRP(2)) - 2D0*SSCIJ(2)/
     +              DBLE(NINGRP(1)*NINGRP(2))
            ELSE IF (IURIND.EQ.7) THEN ! Av. Test vs Av. Check
               AVALS(K) = SSCIJ(1)/DBLE(NINGRP(1)*NINGRP(1)) +
     +              SSCIJ(3)/DBLE(NINGRP(2)*NINGRP(2))
     +              - 2D0*SSCIJ(2)/DBLE(NINGRP(1)*NINGRP(2))
            END IF
         END IF
         SUMA = SUMA + LAM(K)*AVALS(K)
      END DO
      AVALS(TOTOBJ+1) = SUMA
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE LINCOV(XMAT,N,M,XLIM,LINFAC,NRBD,NCBD)
      INTEGER N,M,XLIM,LINFAC,NRBD,NCBD
      REAL*8 XMAT(N,M)
      INTEGER I,J
      IF (MOD(LINFAC,2).EQ.1) THEN
                                ! Set up linear rows
         DO I=1,NCBD
            DO J=1,NRBD
               XMAT(J+NRBD*(I-1),XLIM+1) =
     +              DBLE(J)-DBLE(NRBD+1)/2D0
            END DO
         END DO
         XLIM = XLIM + 1
      END IF
      IF (LINFAC.GT.1) THEN
                                ! Set up linear columns
         DO I=1,NCBD
            DO J=1,NRBD
               XMAT(J+NRBD*(I-1),XLIM+1) =
     +              DBLE(I)-DBLE(NCBD+1)/2D0
            END DO
         END DO
         XLIM = XLIM + 1
      END IF
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE VFORM3(VMOUT,N,RMOD,CMOD,RHOR,RHOC,SCALE,
     +        NRBD,NCBD)
      PARAMETER (NQ=1500)
      INTEGER N,RMOD,CMOD,NRBD,NCBD
      REAL*8 VMOUT(N,N),RHOR,RHOC,SCALE,RVEC(NQ),RHOCM
C
C     CODE for VFORM3 which will allow AR1xAR1 AR1xMA1 MA1xMA1 plus
C     correlation based on euclidian distance separation (Matern like?)
C     should Id model be specified with RMOD or CMOD of 0?
C     need checks on NRBD, NCBD to ensure subscripts not out of range
C     RVEC holds the unique NRBDxNCBD correlations that occur in VMOUT
C
      CALL ZEROVEC(RVEC,NQ)
      RVEC(1) = 1D0*SCALE
      RVEC(2) = RHOR*SCALE
      NRLIM=NRBD
      IF (NRBD.GT.2) THEN
         IF ((RMOD.EQ.2).or.(rmod.eq.0)) THEN
            NRLIM = 2
         ELSE IF ((RMOD.EQ.1).OR.(RMOD.EQ.3)) THEN
C            NRLIM = NRBD
c            mincor=.false.
c            i=3
c            do while ((.not. mincor).and.(i.le.nrbd))
            DO I=3,NRBD
               RVEC(I) = RVEC(I-1)*RHOR
c               if (abs(rvec(i)).lt.1d-5) then
c                  mincor=.true.
c               else
c                  i=i+1
c               endif
c               if (mincor) then
c                  do j=i,nrbd
c                     rvec(i) = 0d0
c                  enddo
c               endif
            END DO
ct         ELSE
ct            PRINT*, 'Error: row correlation model must be 0 to 3'
         END IF
      END IF
      IF (CMOD.NE.3) THEN !AR1c or MA1c
         NCLIM = NCBD
         IF ((CMOD.EQ.2).or.(cmod.eq.0)) NCLIM = 2
         DO I=1,NRLIM
            DO J=2,NCLIM
               RVEC(I+NRBD*(J-1)) = RVEC(I+NRBD*(J-2))*RHOC
            END DO
         END DO
      ELSE ! cmod is 3 - distance based
         RHOCM = RHOR**RHOC
         DO I=2,NCBD
C     expect RHOR to be correlation for plots 1 row apart
C     expect RHOC to be ratio ColSepDist/RowSepDist so basic correlation
C     between columns is RHOR**(RHOC)
            RVEC(1+NRBD*(I-1)) = RVEC(1+NRBD*(I-2))*RHOCM
         END DO
         DO I=2,NRBD
            DO J=2,NCBD
               RVEC(I+NRBD*(J-1))=SCALE*RHOR**SQRT(DBLE((I-1)*(I-1))+
     +              DBLE((J-1)*(J-1))*RHOC*RHOC)
            END DO
         END DO
      END IF
      DO K=1,NCBD
         DO I=1,NRBD
            DO J=I,NRBD
               DO L=NCBD,K,-1
                  IF (I.EQ.1) THEN
                     VMOUT(J+NRBD*(L-1),J+NRBD*(L-K)) =
     +                    VMOUT(J+NRBD*(L-1),J+NRBD*(L-K)) +
     +                    RVEC(I+NRBD*(K-1))
                     IF (K.NE.1) THEN
                        VMOUT(J+NRBD*(L-K),J+NRBD*(L-1)) =
     +                       VMOUT(J+NRBD*(L-K),J+NRBD*(L-1)) +
     +                       RVEC(I+NRBD*(K-1))
                     END IF
                  ELSE
                     VMOUT(J+NRBD*(L-1),J-I+1+NRBD*(L-K)) =
     +                    VMOUT(J+NRBD*(L-1),J-I+1+NRBD*(L-K)) +
     +                    RVEC(I+NRBD*(K-1))
                     VMOUT(J-I+1+NRBD*(L-K),J+NRBD*(L-1)) =
     +                    VMOUT(J-I+1+NRBD*(L-K),J+NRBD*(L-1)) +
     +                    RVEC(I+NRBD*(K-1))
                     IF (K.NE.1) THEN
                        VMOUT(J-I+1+NRBD*(L-1),J+NRBD*(L-K)) =
     +                       VMOUT(J-I+1+NRBD*(L-1),J+NRBD*(L-K)) +
     +                       RVEC(I+NRBD*(K-1))
                        VMOUT(J+NRBD*(L-K),J-I+1+NRBD*(L-1)) =
     +                       VMOUT(J+NRBD*(L-K),J-I+1+NRBD*(L-1)) +
     +                       RVEC(I+NRBD*(K-1))
                     END IF
                  END IF
               END DO
            END DO
         END DO
      END DO
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE RTS(PX,N,NPD,VS,VCORRECT,CI,NR,NTRT,AVALS,PSWAP,NNQ,
     +     NSWAP,TYPE,TDESC,TLEN,PCTEST,PCSTEP,SWAPRPT,
     +     SBAN0,NINTERCH,TNINT,OPTA,MAXINT,REPX,CHAOS,CYCMAX,INCSB,
     +     DECSB,N3,TOTOBJ,NOBJ,LAM,NEXPT,BSTART,
     +     N4,CORBNO,BLKI,BSWAP,IURIND,POSJ,
     +     TGRP,NINGRP,NG,NGROUPS,TREP,
     +     VGAMMA,ALLREPD,NPHS,IPOSV,NMISSING,NOCC,IPOSD,ERRCODE,
     +     U,NU,CV,CD,CM,I97,J97)
      ! Variables already set up
      !  px - current design             dim(npd)
      !  vs - corresponding vcov matrix  dim(npd,npd)
      !  ci - inv of information matrix  dim(ntrt,ntrt)
      !  pswap - list of possible swaps p1=pswap(i,1), p2=pswap(i,2)
      !
      ! ABESTPX - overall best design {ABESTA}
      !  BESTPX - current best design (different from ABESTPX when
      !           the search has been restarted) {BESTA}
      !      PX - current design {WORKA,CI}
      !  TEMPPX - design after interchange {AVAL,CX}
      !
      ! if an interchange improves on BESTA it is made immediately
      !    else if it improves WORKA
      !            if it is not Tabu it is made immediately
      !            else if it is better than BESTTMP it is saved
      !    else if it is better than BESTTMP it is saved
      PARAMETER (NNP = 1500)
      PARAMETER (NQ = 600000)
      INTEGER N,NPD,NR,NCR,NTRT,NSWAP,TYPE,TDESC,TLEN,PCTEST,TD0
      INTEGER TOTOBJ,NOBJ,PE0,PEN,IPOSV(N),NMISSING,NOCC,NU
      INTEGER SWAPRPT,PX(N),PSWAP(NNQ,2),PINDX(NQ),IPOSD(N)
      INTEGER SSLSC,CHAOTIC,STEPS,P1,T1,P2,T2,SBAN0,SBAN,NINTERCH
      INTEGER EXCLUDE(100,NNP),TIMEDES(100),REPDES(100),DLIST(100)
      INTEGER LASTUSED(NNP,NNP),TNINT,MAXINT,BLKI(N),ERRCODE
      INTEGER TGRP(N),NINGRP(NG),NGROUPS,TREP(N),TR1,TR2
      REAL*8 VS(N,N),CI(NR),AVALS(N3),BESTA,OPTA,LAM(N3),BESTSDA
      REAL*8 CTMP(NNP*NNP),CX(NNP*NNP),ABESTAS(10),TMPAS(10),VGAMMA
      REAL*8 RAND1(1),RRAND(NQ)
      REAL*8 PCSTEP, RSTEPS
      INTEGER BESTTMPPX(NNP),ABESTPX(NNP),BESTPX(NNP),TMPPX(NNP),NPHS
      REAL*8 BESTTMP,ABESTA,WORKA,TOL,tmpr(3)
      REAL*8 U(NU),CV,CD,CM
      REAL*8 RSBAN,MOVAV,INCSB,DECSB
      INTEGER LASTJ,BSTOT,ITN,DNO,KK,COUNTI,J,FOUNDK,IND1,IND2,CORBNO(N)
      INTEGER INDXJ,BP1,BP2,NTEST,REPX,CHAOS,LENGTH,CYCMAX,NEXPT,BSWAP
      INTEGER STEPLEN,IURIND,POSJ(N),PRPX(NNP),NVSWAP,I97,J97
      LOGICAL CHGB,CHGW,CHGT,FIRSTEND,NOTTABU,ESCAPE,OK
      LOGICAL VCORRECT,ISOPT,ALLREPD,urswap,SWAPD
      INTEGER MAX_SWAP,S_INDEX,FREQUSED(NQ),SWAP_IN(100),BSTART(N4)
CCCCCCCC DECLARE INTEGER(REPX,CHAOS,CYCMAX),REAL(INCSB,DECSB)
      urswap=.false.
      NCR = TOTOBJ*NTRT*(NTRT+1)/2
      TOL = 1D-9
      ISOPT = .FALSE.
      TD0=TDESC
      TNINT=0
      NINTERCH=0
      MAX_SWAP = MAX(SWAPRPT,2)
      CALL VECCOPY(PX,BESTPX,NNP,NPD)
      CALL VECCOPY(PX,ABESTPX,NNP,NPD)
      CALL SWAPINIT(FREQUSED,NQ,NSWAP,SWAP_IN,100,TLEN,S_INDEX,
     +     MAX_SWAP)
      DO I=1,NSWAP
         PINDX(I)=I
      END DO
CD    Check if any treatments unreplicated- NREPT.eq.NPD and MINREP.eq.1
C      ALLREPD=.TRUE.
C      MINREP=TREP(1)
C      NREPT=TREP(1)
C      DO I=2,NTRT
C         IF (TREP(I).LT.MINREP) MINREP=TREP(I)
C         NREPT=NREPT+TREP(I)
C      END DO
C      IF ((NREPT.EQ.NPD).AND.(MINREP.EQ.1)) ALLREPD=.FALSE.
c      OPEN (8,FILE=OUTFILE,ACCESS='APPEND')                     !zzzzzzzzzz
c      write (8, '(6(3X, I4, 1X, I4))') ((PSWAP(I,J),J=1,2),I=1,NSWAP)
c      WRITE (8, '(A)') 'BLKI INFO'
c      WRITE (8, '(1X,15I4)') (BLKI(I),I=1,NPD)
c      CLOSE (UNIT=8)                                            !zzzzzzzzzz
c      stop
C      print*, 'in RTS: ALLREPD',ALLREPD
c      if (ALLREPD) then
c         call dblepr("RTS ALLREPD is TRUE",-1,avals,0)
c      else
c         call dblepr("RTS ALLREPD is FALSE",-1,avals,0)
c      endif
      BESTA=AVALS(TOTOBJ+1)
      ABESTA=AVALS(TOTOBJ+1)
      CALL RVCCOPY(AVALS,ABESTAS,N3,TOTOBJ+1)
C      INITA=AVALS(TOTOBJ+1)
      WORKA=AVALS(TOTOBJ+1)
      SBAN=SBAN0
      RSBAN=DFLOAT(SBAN)
      SSLSC=0
      MOVAV=0.D0
      CHAOTIC=0
      COUNTI=0
      LASTJ=0
      BSTOT=1
      ITN=0
      DNO=1
      DO I=1,TLEN
         DO J=1,NPD
            EXCLUDE(I,J)=0
         END DO
      END DO
      DO I=1,NPD
         DO J=1,NTRT
            LASTUSED(I,J)=-1024
         END DO
      END DO
      DO I=1,NPD
         EXCLUDE(DNO,I)=BESTPX(I)
      END DO
      TIMEDES(DNO)=1
      REPDES(DNO)=1
      DLIST(DNO)=DNO
C      WRITE(*,100) BSTOT,0,0,BESTA,BESTA,BESTA,DNO,ITN,0,
C     +     SSLSC,SBAN,0

ct      WRITE(*,'(A)') 'Phs    Swaps       Best    Current  Desc D'//
ct     + ' SCode  Pl1  Tr1  Pl2  Tr2  B  Rpt'
ct      WRITE(*,101) NPHS,0,BESTA,BESTA,ITN,'  ',0,0,0,0,0,SBAN,0
ct      OPEN (8,FILE=OUTFILE,ACCESS='APPEND')
ct      WRITE(8,*) ' '
C      WRITE(8,*) ' Visited         Best  Unique  Desc   Swap',
C     +     '        Swaps'
C      WRITE(8,*) '  Design      A-value     DNo    No    Ban',
C     +     '       Tested'
C      WRITE(8,111) BSTOT,ABESTA,DNO,ITN,SBAN,COUNTI
ct      WRITE(8,*) ' SEARCH     SWAPS ACCEPTED        BEST  UNIQUE',
ct     +           '  DESC   SWAP'
ct      WRITE(8,*) '  PHASE    TESTED   DESIGN     A-VALUE     DNO',
ct     +           '    NO    BAN'
ct      WRITE(8,112) NPHS,COUNTI,BSTOT,ABESTA,DNO,ITN,SBAN
ct      CLOSE (UNIT=8)
      FIRSTEND=.FALSE.
      NTEST = MAX(1,NSWAP*PCTEST/100)
      STEPLEN = MAX(1,INT(DFLOAT(NSWAP)*PCSTEP/100.D0))
C      STEPLEN = MAX(1,NSWAP*PCSTEP/100)
      KK=1
c     num was number of descent step - not used as stop mechanism now
c      DO WHILE ((KK.LE.NUM).AND.(.NOT.ISOPT))
      DO WHILE (.NOT.ISOPT)
         NVSWAP=0
         IF (BESTA.GT.0D0) THEN
            BESTTMP=1D2*BESTA
         ELSE
            BESTTMP=-1D2*BESTA
         ENDIF
         BESTSDA=BESTA          ! Used for steepest descent improvements
         NOTTABU=.FALSE.
                                ! Get randomisation of all possible swaps

         IF (NSWAP.GT.1) THEN
            CALL RANMAR(RRAND,NSWAP,U,NU,CV,CD,CM,I97,J97)
            CALL SORT2(NSWAP,RRAND,PINDX)
         ELSE
            PINDX(1)=1
         ENDIF
         ITN = ITN + 1
cccccccccccccccccccccccccccccccccccccccccccccc
         IF (TYPE.EQ.1) SSLSC = SSLSC + 1
         CHGB=.FALSE.
         CHGW=.FALSE.
         CHGT=.FALSE.
         OK=.FALSE.
         SWAPD=.FALSE.
         JJ=0
         DO WHILE (.NOT. OK)
            JJ=JJ+1
            IND1=1+STEPLEN*(JJ-1)
            IF (.NOT.SWAPD) THEN
               IND2=STEPLEN*JJ
            ELSE
               IND2=NSWAP
            ENDIF
            IF (IND2.GE.NTEST) THEN
               IND2=MIN(IND2,NSWAP)
               OK = .TRUE.
            ENDIF
            I = IND1
            DO WHILE ((I.LE.IND2).AND.(.NOT. ISOPT))
               urswap = .FALSE.
               J=PINDX(I)
               P1=PSWAP(J,1)
               P2=PSWAP(J,2)
               T1=PX(P1)
               T2=PX(P2)
               TR1=TREP(T1)
               TR2=TREP(T2)
c               if ((tr1.eq.tr2).and.(tr1.eq.1)) print*,
c     +              p1,t1,tr1,tgrp(t1),'; ',p2,t2,tr2,tgrp(t2)
C               print 912, p1,t1,tr1,blki(p1),p2,t2,tr2,blki(p2)
C 912           format(4x,4i4,6x,4i4)
c problem when all interchanges tested for non-improve are single reps
               IF (.NOT. ALLREPD) THEN !Re-order swap to fix unrep problem
                  IF(TR1.EQ.1) THEN
                     T1 = T2
                     IF (TR2.GT.1) THEN
                        T2 = PX(P1)
                        P1 = P2
                        P2 = PSWAP(J,1)
c need to adjust for iurind .ne. 1
                     ELSE IF (NEXPT.EQ.1) THEN
                        if (tgrp(px(p1)).eq.tgrp(px(p2))) then
c     swap of 2 unrep treatments from the same group not allowed
                           if (.NOT.SWAPD) ind2 = min(ind2+1,nswap) ! ignore swap for counting % for non-improves
                        else if (iurind.eq.1) then !@@@@@
c     swap of 2 unrep treatments from different groups
                           t1 = px(p1)
                           urswap = .true.
                        END IF
                     END IF
                  END IF
               END IF
               FOUNDK=0
               IF (BSWAP.EQ.1) THEN
                  IF (BLKI(P1).EQ.BLKI(P2)) T2 = T1
               END IF
               IF ((T1.EQ.0).OR.(T2.EQ.0)) T2 = T1
               IF (T1.NE.T2) THEN
                  NVSWAP=NVSWAP+1
                  COUNTI=COUNTI+1
                  TNINT=TNINT+1
                  CALL RVCCOPY(CI,CX,NR,NCR)
                  CALL VECCOPY(PX,TMPPX,NNP,NPD)
c                  print*, urswap, p1, t1, p2, t2  !mill
                  if (urswap) then
c                     print*, 'calling URGSWAP'
                     CALL URGSWAP(TMPPX,NNP,P1,T1,P2,T2,CX,NTRT,
     +                    NNP*NNP,NOBJ)
c     swap rows of reduced cmat instead of update
c This should be a subroutine  ???more than 1 objective!!!!
                  else
                     IF (NMISSING.EQ.0) THEN
C     333333333333333333333eeeeeeeeeeeeeeeeeeeeeeeeeeeee
                        PE0  = BSTART(CORBNO(P1))
                        PEN  = BSTART(CORBNO(P1)+1)
C     333333333333333333333eeeeeeeeeeeeeeeeeeeeeeeeeeeee
                        CALL UPDAM(VS,TMPPX,NNP,P1,T2,CX,NTRT,NNP*NNP,
     +                       PE0,PEN,NOBJ,NEXPT)
C     333333333333333333333eeeeeeeeeeeeeeeeeeeeeeeeeeeee
                        PE0  = BSTART(CORBNO(P2))
                        PEN  = BSTART(CORBNO(P2)+1)
C     333333333333333333333eeeeeeeeeeeeeeeeeeeeeeeeeeeee
                        CALL UPDAM(VS,TMPPX,NNP,P2,T1,CX,NTRT,NNP*NNP,
     +                       PE0,PEN,NOBJ,NEXPT)
                     ELSE
c                        PE0  = 0
                        PEN  = NOCC
                        CALL UPDAMM(VS,TMPPX,NNP,P1,T2,CX,NTRT,NNP*NNP,
     +                       PEN,NOBJ,IPOSD,IPOSV)
c                        PE0  = 0
                        PEN  = NOCC
                        CALL UPDAMM(VS,TMPPX,NNP,P2,T1,CX,NTRT,NNP*NNP,
     +                       PEN,NOBJ,IPOSD,IPOSV)
                     ENDIF
                  end if
                  CALL AVALIT2(NTRT,NNP*NNP,CX,AVALS,VCORRECT,TOTOBJ,
     +                 LAM,10,IURIND,TGRP,NINGRP,NG,NGROUPS,VGAMMA)
                                ! Check if best, avoid rounding error problem
                                ! by testing against current best
C     If a scavenging descent is allowed then accept any move that improves
C     the best design or the working design
ct 221              FORMAT(1X,7F11.7)
                  IF (MOD(TDESC,2) .EQ. 0) THEN !Scavenging descent
                     IF ((WORKA-AVALS(TOTOBJ+1)).GT.TOL) THEN
                        IF ((BESTA-AVALS(TOTOBJ+1)).GT.TOL) THEN
                           CHGB=.TRUE.
                           SWAPD=.TRUE.
                           FOUNDK=0
                           CALL SAVEDES(AVALS(TOTOBJ+1),TMPPX,CX,P1,P2,
     +                          J,WORKA,PX,
     +                          CI,BP1,BP2,LASTJ,N,NPD,NR,NCR)
                           CALL UPDHIST(BSTOT,LASTUSED,N,NR,P1,P2,T1,T2,
     +                          DNO,TLEN,EXCLUDE,100,PX,NPD,
     +                          TIMEDES,REPDES,DLIST)
                           CALL SWAPHIST(FREQUSED,NQ,SWAP_IN,
     +                          100,TLEN,S_INDEX,LASTJ)
                           CALL VECCOPY(TMPPX,BESTPX,NNP,NPD)
                           BESTA = AVALS(TOTOBJ+1)
                           IF ((ABESTA-AVALS(TOTOBJ+1)).GT.TOL) THEN
                              ABESTA=AVALS(TOTOBJ+1)
                              CALL RVCCOPY(AVALS,ABESTAS,N3,TOTOBJ+1)
                              CALL VECCOPY(BESTPX,ABESTPX,NNP,NPD)
                              NINTERCH=COUNTI
CT                              OPEN (8,FILE=OUTFILE,ACCESS='APPEND')
ct                              WRITE(8,112) NPHS,COUNTI,BSTOT,ABESTA,
ct     +                             DNO,ITN,SBAN
C                              WRITE(8,111) BSTOT,ABESTA,DNO,ITN,
C     +                             SBAN,NINTERCH
CT                              CLOSE (UNIT=8)
                              IF ((ABESTA-OPTA).LE.TOL) THEN
                                 ISOPT = .TRUE.
                                 OK = .TRUE.
                              ENDIF
                           ENDIF
C                           WRITE(*,100) BSTOT,P1,P2,WORKA,BESTA,ABESTA,
C     +                          DNO,ITN,J,SSLSC,SBAN,FOUNDK
ct                           WRITE(*,101) NPHS,COUNTI,ABESTA,WORKA,ITN,
ct     +                          ' #',J,P1,T1,P2,T2,SBAN,FOUNDK
c                           print*, (avals(i),i=1,3) !Mill
                        ELSEIF ((FREQUSED(J) .LT. MAX_SWAP) .AND.
     +                          (LASTUSED(P1,PX(P2)) .LT. BSTOT-SBAN
     +                          .AND.
     +                          LASTUSED(P2,PX(P1)).LT.BSTOT-SBAN)) THEN
                                ! Move is not tabu
                                ! Check if already visited, update if new
                           CALL CHKRPT(FOUNDK,EXCLUDE,N,NPD,TMPPX,DNO,
     +                          TLEN)
                           IF (FOUNDK .EQ. 0) THEN ! Descent step
                              CHGW=.TRUE.
                              SWAPD=.TRUE.
                              CALL SAVEDES(AVALS(TOTOBJ+1),TMPPX,CX,P1,
     +                             P2,J,WORKA,PX,CI,BP1,BP2,LASTJ,
     +                             N,NPD,NR,NCR)
                              CALL UPDHIST(BSTOT,LASTUSED,N,NR,P1,P2,T1,
     +                             T2,DNO,TLEN,EXCLUDE,100,PX,NPD,
     +                             TIMEDES,REPDES,DLIST)
                              CALL SWAPHIST(FREQUSED,NQ,
     +                             SWAP_IN,100,TLEN,S_INDEX,LASTJ)
C                              WRITE(*,200) BSTOT,P1,P2,WORKA,BESTA,
C     +                             ABESTA,DNO,ITN,J,SSLSC,SBAN,FOUNDK
ct                              WRITE(*,101) NPHS,COUNTI,ABESTA,WORKA,
ct     +                             ITN,' +',J,P1,T1,P2,T2,SBAN,FOUNDK
c                              print*, (avals(i),i=1,3) !Mill
                           END IF
                        ELSE
C                           ISTABU = .TRUE.
                        END IF
                     END IF
                  END IF        !End of scavenging descent code
C     PRINT CURRENT DESIGN IN digdsgn.log, TO CATCH A DESIGN IF THE JOB IS TOO SLOW every MAXINT/10
                  IF ((MOD(TNINT,MAX(1,MAXINT/10)).EQ.0).OR.ISOPT) THEN
                     CALL RESORT(ABESTPX,PRPX,POSJ,NNP,NPD)
ct                     CALL PRINTIT2(PRPX,NNP,NEXPT,NRBD,NCBD,ABESTAS,
ct     +                    NINTERCH,TNINT,LOGFILE,LSTFILE,10,
ct     +                    TOTOBJ,LAM,PXREP,VNO,ID,VGAMMA,NPHS,IURIND)
ct                     WRITE(*,'(I3,A,I8,A)') 100*TNINT/MAXINT,'%',TNINT,
ct     +                    ' --.log and .lst files updated -------------'
                     tmpr(2)=dble(100*tnint/maxint)
                     tmpr(1)=dble(nphs)
                     tmpr(3)=abestas(totobj+1)
                     call dblepr(" ",0,tmpr,3)
                  ENDIF
                  IF (.NOT.(CHGB .OR. CHGW)) THEN
                     IF ((BESTA-AVALS(TOTOBJ+1)).GT.TOL) THEN !only case if steepest descent
                        CALL SAVEDES(AVALS(TOTOBJ+1),TMPPX,CX,P1,P2,J,
     +                       BESTTMP,BESTTMPPX,CTMP,BP1,BP2,
     +                       INDXJ,N,NPD,NNP,NCR)
                        BESTA = AVALS(TOTOBJ+1) !NEW"""""""
                        NOTTABU = .TRUE.
c insert
                        CALL RVCCOPY(AVALS,TMPAS,N3,TOTOBJ+1)
                        CHGT = .TRUE.
                        SWAPD=.TRUE.
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
                        IF ((AVALS(TOTOBJ+1)-OPTA).LE.TOL) THEN
                           NINTERCH=COUNTI
                           ISOPT = .TRUE.
                           OK = .TRUE.
                        ENDIF
ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
                     ELSE
                        IF (.NOT.SWAPD) THEN !can choose non improve move
                           IF ((FREQUSED(J) .LT. MAX_SWAP) .AND.
     +                          (LASTUSED(P1,T2).LT. BSTOT-SBAN .AND.
     +                          LASTUSED(P2,T1).LT.BSTOT-SBAN)) THEN !not a tabu move
                              IF (.NOT. NOTTABU) THEN !replace tabu with non tabu
                                 SWAPD=.TRUE.
                                 CALL SAVEDES(AVALS(TOTOBJ+1),TMPPX,CX,
     +                                P1,P2,J,
     +                                BESTTMP,BESTTMPPX,CTMP,BP1,BP2,
     +                                INDXJ,N,NPD,NNP,NCR)
                                 CALL RVCCOPY(AVALS,TMPAS,N3,TOTOBJ+1)
                                 NOTTABU = .TRUE.
                              ELSE IF ((BESTTMP-AVALS(TOTOBJ+1)).GT.TOL) !replace non-tabu by better non-tabu
     +                                THEN
                                 SWAPD=.TRUE.
                                 CALL SAVEDES(AVALS(TOTOBJ+1),TMPPX,CX,
     +                                P1,P2,J,
     +                                BESTTMP,BESTTMPPX,CTMP,BP1,BP2,
     +                                INDXJ,N,NPD,NNP,NCR)
                                 CALL RVCCOPY(AVALS,TMPAS,N3,TOTOBJ+1)
                              END IF
                           ELSEIF ( .NOT. NOTTABU ) THEN ! this a tabu move
                              IF ((BESTTMP-AVALS(TOTOBJ+1)).GT.TOL) THEN
                                 SWAPD=.TRUE.
                                 CALL SAVEDES(AVALS(TOTOBJ+1),TMPPX,CX,
     +                                P1,P2,J,
     +                                BESTTMP,BESTTMPPX,CTMP,BP1,BP2,
     +                                INDXJ,N,NPD,NNP,NCR)
                                 CALL RVCCOPY(AVALS,TMPAS,N3,TOTOBJ+1)
                              ENDIF
                           END IF
                        END IF
                     ENDIF
                  ENDIF
                  IF (TNINT.GE.MAXINT) THEN
                     ISOPT=.TRUE.
                     OK = .TRUE.
                  ENDIF
               ENDIF
               I = I+1
            END DO
         END DO                 ! End of descent step
c         call intpr("EndDesc Valid Swaps= ",-1,NVSWAP,1)
         IF (NVSWAP.EQ.0) THEN
            ERRCODE=48   !No valid treatment swaps were found
            GO TO 9999 !CALL ERRSUB(ERRCODE,ERRTYPE,OUTFILE,OUTFILE)
         ENDIF
         IF (TDESC .EQ. 2) TDESC=1 ! Only 1 scavenging descent with this option
         ESCAPE=.FALSE.
         IF (.NOT.(CHGB .OR. CHGW)) THEN
            IF (.NOT. FIRSTEND .AND. .NOT. CHGT) THEN
                                !(BESTA-BESTTMP).LE. TOL) THEN
C               FIRSTA=BESTA     ! Record first descent value
               FIRSTEND=.TRUE.
            ENDIF
C     Update the work design, history
            CALL SAVEDES(BESTTMP,BESTTMPPX,CTMP,BP1,BP2,INDXJ,WORKA,
     +           PX,CI,P1,P2,LASTJ,N,NPD,NR,NCR)
            CALL RVCCOPY(TMPAS,AVALS,N3,TOTOBJ+1)
C     CCC
            CALL SWAPHIST(FREQUSED,NQ,SWAP_IN,
     +           100,TLEN,S_INDEX,LASTJ)
C     Needs BSTOT=BSTOT+1 here so add in next line
c     NEW""""""""""""""""""""""""""""""
c            IF ((ABESTA-AVALS(TOTOBJ+1)).GT.TOL) THEN
c               ABESTA=AVALS(TOTOBJ+1)
c               CALL RVCCOPY(AVALS,ABESTAS,N3,TOTOBJ+1)
c               CALL VECCOPY(BESTPX,ABESTPX,950,NPD)
c               CALL VECCOPY(BESTTMPPX,ABESTPX,950,NPD)
c               NINTERCH=COUNTI
c               OPEN (6,FILE=OUTFILE,STATUS='APPEND')
c               WRITE(6,111) BSTOT,ABESTA,DNO,ITN,
c     +              SBAN,NINTERCH
c               CLOSE (UNIT=6)
c               IF ((ABESTA-OPTA).LE.TOL) THEN
c                  ISOPT = .TRUE.
c                  OK = .TRUE.
c               ENDIF
c            ENDIF
            CALL CHKRPT(FOUNDK,EXCLUDE,N,NPD,PX,DNO,TLEN)
            ESCAPE = .FALSE.
            IF (FOUNDK.EQ.0) THEN
C ?????????????? WHY PX AND NOT BSTTMPPX OR SIMILAR ??????????????
               CALL UPDHIST(BSTOT,LASTUSED,N,NR,P1,P2,PX(P2),PX(P1),
     +              DNO,TLEN,EXCLUDE,100,PX,NPD,TIMEDES,REPDES,DLIST)
c               IF ((BESTA-BESTTMP).GT. TOL) THEN
               IF ((BESTSDA-BESTTMP).GT. TOL) THEN
                  CALL VECCOPY(BESTTMPPX,BESTPX,NNP,NPD)
                  BESTA = BESTTMP
                  IF ((ABESTA-BESTTMP).GT.TOL) THEN
                     ABESTA=BESTTMP
                     CALL RVCCOPY(AVALS,ABESTAS,N3,TOTOBJ+1)
                     CALL VECCOPY(BESTPX,ABESTPX,NNP,NPD)
                     NINTERCH=COUNTI
ct                     OPEN (8,FILE=OUTFILE,ACCESS='APPEND')
ct                     WRITE(8,112) NPHS,COUNTI,BSTOT,ABESTA,DNO,ITN,SBAN
C                     WRITE(8,111) BSTOT,ABESTA,DNO,ITN,SBAN,NINTERCH
ct                     CLOSE (UNIT=8)
C                     WRITE(*,100) BSTOT,P1,P2,WORKA,BESTA,ABESTA,
C     +                    DNO,ITN,LASTJ,SSLSC,SBAN,FOUNDK !@@
ct                     WRITE(*,101) NPHS,COUNTI,ABESTA,WORKA,ITN,' #',J,
ct     +                    P1,BESTPX(P1),P2,BESTPX(P2),SBAN,FOUNDK
c                     print*, (avals(i),i=1,3) !Mill
ct                  ELSE
C                     WRITE(*,100) BSTOT,P1,P2,WORKA,BESTA,ABESTA,
C     +                    DNO,ITN,LASTJ,SSLSC,SBAN,FOUNDK
ct                     WRITE(*,101) NPHS,COUNTI,ABESTA,WORKA,ITN,' ~',J,
ct     +                    P1,BESTPX(P1),P2,BESTPX(P2),SBAN,FOUNDK
c                     print*, (avals(i),i=1,3) !Mill
                  END IF
ct               ELSE
C                  WRITE(*,200) BSTOT,P1,P2,WORKA,BESTA,ABESTA,
C     +                 DNO,ITN,LASTJ,SSLSC,SBAN,FOUNDK
ct                  WRITE(*,101) NPHS,COUNTI,ABESTA,WORKA,
ct     +                 ITN,' -',J,P1,PX(P1),P2,PX(P2),SBAN,FOUNDK
c                  print*, (avals(i),i=1,3) !Mill
               END IF
            ELSE
               BSTOT=BSTOT+1
               LASTUSED(P1,PX(P2))=BSTOT-1
               LASTUSED(P2,PX(P1))=BSTOT-1
               IF (TYPE .EQ. 1) THEN
                  LENGTH=BSTOT-TIMEDES(FOUNDK)
                  TIMEDES(FOUNDK) = BSTOT
                  REPDES(FOUNDK) = REPDES(FOUNDK) + 1
                  IF (REPDES(FOUNDK).GT.REPX) THEN !  REPX orig = 3
                     CHAOTIC = CHAOTIC + 1
                     IF (CHAOTIC .GT. CHAOS) THEN ! CHAOS orig = 3
                        CHAOTIC=0
                        ESCAPE=.TRUE.
                     ENDIF
                  ENDIF
                                ! CYCLE_MAX = 25,   INCREASE = 1.1 INCSB
                  IF ((LENGTH .LT. CYCMAX) .AND. (.NOT. ESCAPE)) THEN
                     MOVAV=0.1D0*DFLOAT(LENGTH) + 0.9D0*MOVAV
                     RSBAN = MAX(RSBAN*INCSB,DFLOAT(SBAN+1))
                     SBAN = INT(RSBAN)
                     SSLSC = 0
                  ENDIF
               ENDIF
               FOUNDK=DLIST(FOUNDK) ! Change FOUNDK to the design no
c !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
C               WRITE(*,200) BSTOT,P1,P2,WORKA,BESTA,ABESTA,
C     +              FOUNDK,ITN,LASTJ,SSLSC,SBAN,FOUNDK
ct               WRITE(*,101) NPHS,COUNTI,ABESTA,WORKA,
ct     +              ITN,' -',LASTJ,P1,PX(P1),P2,PX(P2),SBAN,FOUNDK
c               print*, (avals(i),i=1,3) !Mill
            ENDIF
         END IF
         IF (TYPE.EQ.1) THEN
            IF (CHGB) CHAOTIC = 0 !No penalty if return to dsgn => improvement
            IF ((SSLSC.GT.INT(MOVAV)) .AND. (.NOT. ESCAPE)) THEN
               RSBAN = MIN(RSBAN*DECSB,DFLOAT(SBAN-1)) ! DECREASE = 0.9 DECSB
               SBAN = INT(RSBAN)
               IF (SBAN .LT. FLOAT(SBAN0)) THEN
                  SBAN=SBAN0
                  RSBAN=DFLOAT(SBAN)
               ENDIF
               SSLSC=0
            ENDIF
            IF ( ESCAPE ) THEN
               CALL SWAPINIT(FREQUSED,NQ,NSWAP,SWAP_IN,100,
     +              TLEN,S_INDEX,MAX_SWAP)
               DNO = 0
               CALL RANMAR(RAND1,1,U,NU,CV,CD,CM,I97,J97)
               RSTEPS = (1D0+(1D0+RAND1(1))*MOVAV/2.D0)
               STEPS = INT(RSTEPS)
               CALL RANMAR(RRAND,STEPS,U,NU,CV,CD,CM,I97,J97)
ct               PRINT*, ' '
ct               PRINT*, '     ', STEPS, ' random interchanges.'
               DO I=1,STEPS
                  URSWAP = .FALSE.
                  RJ=SNGL(RRAND(I))*FLOAT(NSWAP)
                  J=INT(RJ)
                  IF (RJ.GT.FLOAT(J)) J=J+1
                  P1=PSWAP(J,1)
                  T1=PX(P1)
                  P2=PSWAP(J,2)
                  T2=PX(P2)
                  TR1=TREP(T1)
                  TR2=TREP(T2)
                  IF (.NOT. ALLREPD) THEN !Re-order swap to fix unrep problem
                     IF(TR1.EQ.1) THEN
                        T1 = T2
                        IF (TR2.GT.1) THEN
                           T2 = PX(P1)
                           P1 = P2
                           P2 = PSWAP(J,1)
                        ELSE IF (NEXPT.EQ.1) THEN
                           IF(TGRP(PX(P1)).EQ.TGRP(PX(P2))) THEN
                              IF (.NOT.SWAPD) IND2=MIN(IND2+1,NSWAP)
                           ELSE IF (IURIND.EQ.1) then
                              T1 = PX(P1)
                              URSWAP=.TRUE.
                           END IF
                        END IF
                     END IF
                  END IF
c                  IF (IURIND.GT.1) THEN
c                     IF(TR1.EQ.0) THEN
c                        T1 = T2
c                        IF (TR2.GT.1) T2 = PX(P1)
c                     END IF
c                  END IF
                  IF (BSWAP.EQ.1) THEN
                     IF (BLKI(P1).EQ.BLKI(P2)) T2 = T1
                  END IF
                  IF ((T1.EQ.0).OR.(T2.EQ.0)) T2 = T1
                  IF (T1.NE.T2) THEN
                     TNINT=TNINT+1
                     COUNTI=COUNTI+1
                     CALL RVCCOPY(CI,CX,NR,NCR)
                     CALL VECCOPY(PX,TMPPX,NNP,NPD)
                     if (urswap) then
c                        print*, 'urgswap called'
                        CALL URGSWAP(TMPPX,NNP,P1,T1,P2,T2,CX,NTRT,
     +                       NNP*NNP,NOBJ)
c     swap rows of reduced cmat instead of update
c This should be a subroutine  ???more than 1 objective!!!!
                     else
                        IF (NMISSING.EQ.0) THEN
C     333333333333333333333eeeeeeeeeeeeeeeeeeeeeeeeeeeee
                           PE0  = BSTART(CORBNO(P1))
                           PEN  = BSTART(CORBNO(P1)+1)
C     333333333333333333333eeeeeeeeeeeeeeeeeeeeeeeeeeeee
                           CALL UPDAM(VS,TMPPX,NNP,P1,T2,CX,NTRT,
     +                          NNP*NNP,PE0,PEN,NOBJ,NEXPT)
C     333333333333333333333eeeeeeeeeeeeeeeeeeeeeeeeeeeee
                           PE0  = BSTART(CORBNO(P2))
                           PEN  = BSTART(CORBNO(P2)+1)
C     333333333333333333333eeeeeeeeeeeeeeeeeeeeeeeeeeeee
                           CALL UPDAM(VS,TMPPX,NNP,P2,T1,CX,NTRT,
     +                          NNP*NNP,PE0,PEN,NOBJ,NEXPT)
                        ELSE
c                           PE0  = 0
                           PEN  = NOCC
                           CALL UPDAMM(VS,TMPPX,NNP,P1,T2,CX,NTRT,
     +                          NNP*NNP,PEN,NOBJ,IPOSD,IPOSV)
c                           PE0  = 0
                           PEN  = NOCC
                           CALL UPDAMM(VS,TMPPX,NNP,P2,T1,CX,NTRT,
     +                          NNP*NNP,PEN,NOBJ,IPOSD,IPOSV)
                        ENDIF
                     ENDIF
                     CALL AVALIT2(NTRT,NNP*NNP,CX,AVALS,VCORRECT,TOTOBJ,
     +                    LAM,10,IURIND,TGRP,NINGRP,NG,NGROUPS,VGAMMA)
                     CALL RVCCOPY(CX,CI,NR,NCR)
                     CALL VECCOPY(TMPPX,PX,NNP,NPD)
                     BSTOT = BSTOT+1
                     DNO = DNO+1
                     DO II=1,NPD
                        EXCLUDE(DNO,II)=PX(II)
                     END DO
                     TIMEDES(DNO)=BSTOT
                     REPDES(DNO)=1 ! Small chance of repeat here!!
                     LASTUSED(P1,PX(P2))=BSTOT-1
                     LASTUSED(P2,PX(P1))=BSTOT-1
                     BESTA=AVALS(TOTOBJ+1)
                     CALL VECCOPY(PX,BESTPX,NNP,NPD)
                     CALL SWAPHIST(FREQUSED,NQ,SWAP_IN,100,
     +                    TLEN,S_INDEX,J)
                     IF ((ABESTA-BESTA) .GT. TOL) THEN
                        ABESTA=BESTA
                        CALL RVCCOPY(AVALS,ABESTAS,N3,TOTOBJ+1)
                        CALL VECCOPY(BESTPX,ABESTPX,NNP,NPD)
                        NINTERCH=COUNTI
ct                        OPEN (8,FILE=OUTFILE,ACCESS='APPEND')
ct                        WRITE(8,112) NPHS,COUNTI,BSTOT,ABESTA,DNO,
ct     +                       ITN,SBAN
C                        WRITE(8,111) BSTOT,ABESTA,DNO,ITN,SBAN,NINTERCH
ct                        CLOSE (UNIT=8)
                     ENDIF
C                     WRITE(*,200) BSTOT,P1,P2,AVALS(TOTOBJ+1),BESTA,
C     +                    ABESTA,DNO,ITN,J,SSLSC,SBAN,0
ct                     WRITE(*,101) NPHS,COUNTI,ABESTA,AVALS(TOTOBJ+1),
ct     +                    ITN,' -',J,P1,PX(P1),P2,PX(P2),SBAN,-1 !Changed FOUNDK
c                     print*, (avals(i),i=1,3) !Mill
                  ELSE
                     STEPS=STEPS+1
                  END IF
               END DO
               WORKA=AVALS(TOTOBJ+1)
            END IF
         END IF
         KK=KK+1
c         call intpr("Valid Swaps= ",-1,NVSWAP,1)
        IF (NVSWAP.EQ.0) THEN
            ERRCODE=48   !No valid treatment swaps were found
            GO TO 9999 !CALL ERRSUB(ERRCODE,ERRTYPE,OUTFILE,OUTFILE)
         ENDIF
      END DO
      KK=KK-1
ct      PRINT 300, INITA,FIRSTA,ABESTA
ct 101  FORMAT(1X,I2,I9,2F11.6,I6,A2,I6,4I5,I3,I5)
ct 112  FORMAT(1X,I7,I10,I9,F12.6,I8,I6,I7)
ct 300  FORMAT(1X,3F10.5)
      CALL VECCOPY(ABESTPX,PX,NNP,NPD)
      CALL RVCCOPY(ABESTAS,AVALS,N3,TOTOBJ+1)
ct      PRINT 221, (AVALS(II),II=1,TOTOBJ+1)
      TDESC=TD0
 9999 CONTINUE
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE SWAPINIT(FREQUSED,MAXSWAP,NSWAP,SWAP_IN,MAXREC,
     +     TLEN,S_INDEX,MAX_SWAP)
      INTEGER MAXSWAP,NSWAP,MAXREC,TLEN,S_INDEX,MAX_SWAP
      INTEGER FREQUSED(MAXSWAP),SWAP_IN(MAXREC)
      MAX_SWAP = MAX(MAX_SWAP,2)
      DO I = 1,NSWAP
         FREQUSED(I)=0
      END DO
      DO I= 1,TLEN
         SWAP_IN(I)=0
      END DO
      S_INDEX=0
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE SWAPHIST(FREQUSED,MAXSWAP,SWAP_IN,MAXREC,
     +     TLEN,S_INDEX,SWAP_NO)
      INTEGER MAXSWAP,MAXREC,TLEN,S_INDEX,SWAP_NO
      INTEGER FREQUSED(MAXSWAP),SWAP_IN(MAXREC)
      S_INDEX = S_INDEX + 1
      IF (S_INDEX .GT. TLEN) THEN
         S_INDEX = 1
      END IF
      IF (SWAP_IN(S_INDEX) .GT. 0) THEN
         FREQUSED(SWAP_IN(S_INDEX)) = FREQUSED(SWAP_IN(S_INDEX)) - 1
      END IF
      SWAP_IN(S_INDEX) = SWAP_NO
      FREQUSED(SWAP_NO) = FREQUSED(SWAP_NO) + 1
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE CHKRPT(KF,EXC,N,NPD,TSTPX,DN,TL)
C     Check the rows of matrix MAT(N,M) for a match with vector
      PARAMETER (NNP = 1500)
      INTEGER USEDPX(NNP),K
      INTEGER KF,EXC(100,N),N,TSTPX(N),DN,TL
      LOGICAL ENDLOOP,VECCOMP   !MATCH@
      KF=0
      ENDLOOP=.FALSE.
      K=1
      DO WHILE (.NOT. ENDLOOP)
         DO II=1,NPD
            USEDPX(II)=EXC(K,II)
         END DO
C         IF (MATCH@(USEDPX,TSTPX,N*4)) THEN
         IF (VECCOMP(USEDPX,TSTPX,N,NPD)) THEN
            KF=K
            ENDLOOP=.TRUE.
         END IF
         K=K+1
         IF (K .GT. MIN(DN,TL)) THEN
            ENDLOOP=.TRUE.
         END IF
      END DO
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE SAVEDES(A,VEC,MAT,B1,B2,J,SA,SVEC,SMAT,SB1,SB2,SJ,
     +     N,NP,M,MPR)
      INTEGER VEC(N),SVEC(N),B1,B2,SB1,SB2,N,M,J,SJ
      REAL*8 A,SA,MAT(M),SMAT(M)
      SA=A
      CALL VECCOPY(VEC,SVEC,N,NP)
      CALL RVCCOPY(MAT,SMAT,M,MPR)
      SB1=B1
      SB2=B2
      SJ=J
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE UPDHIST(BSTOT,LASTUSED,N,NR,P1,P2,T1,T2,DNO,TLEN,
     +     EXCLUDE,NX,PX,NPD,TIMEDES,REPDES,DLIST)

      INTEGER BSTOT,N,NR,P1,P2,T1,T2,DNO,TLEN,NX,NPD
      INTEGER LASTUSED(N,NR),EXCLUDE(NX,N),PX(N)
      INTEGER TIMEDES(NX),REPDES(NX),DLIST(NX)

      BSTOT = BSTOT + 1
      LASTUSED(P1,T1)=BSTOT-1
      LASTUSED(P2,T2)=BSTOT-1
      DNO=DNO+1
      MAXDNO=MOD(DNO,TLEN)
      IF (MAXDNO .EQ. 0) MAXDNO=TLEN
      DO II=1,NPD
         EXCLUDE(MAXDNO,II)=PX(II)
      END DO
      TIMEDES(MAXDNO)=BSTOT
      REPDES(MAXDNO)=1
      DLIST(MAXDNO)=DNO
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      LOGICAL FUNCTION VECCOMP(V,W,N,NP)
      INTEGER V(N),W(N),N,NP
      LOGICAL ENDVEC
      ENDVEC = .FALSE.
      VECCOMP = .TRUE.
      I = 1
      DO WHILE (VECCOMP .AND. (.NOT. ENDVEC))
         IF (V(I) .NE. W(I)) THEN
            VECCOMP = .FALSE.
         END IF
         I = I + 1
         IF (I.GT.NP) THEN
            ENDVEC = .TRUE.
         END IF
      END DO
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE UPDAM(VS,PX,N,P1,T2,CX,NTRT,M,PE0,PEN,
     +     NOBJ,NEXPT)
      PARAMETER (NNP = 1500)
      REAL*8 VS(N,N),CX(M),D(NNP),DW(NNP),DWE(NNP)
      REAL*8 CXW(NNP,NNP),DIVC,G11,CXWE(NNP,NNP),DIVCE
      INTEGER PX(N),NEXPT,NCLEN
      INTEGER P1,T1,T2,NTRT,PE0,PEN,V0
      INTEGER PE1,NPV,PV1,PVI,NOBJ,IOB,COFFSET,EOFFSET
C     On entry, (PE0,PEN) are (first plot -1, last plot) of corr block
C               (V0,VN) are (first-1,last) position of corr block
c     1. identify the treatment, and which block of PX it is
      NCLEN = NTRT*(NTRT+1)/2
      T1 = PX(P1)
      PE1 = P1-PE0
      NPV = PEN-PE0             !(VN-V00)/NOBJ
      IF (NEXPT.EQ.1) THEN
         DO IOB=1,NOBJ
            COFFSET = NCLEN*(IOB-1)
            V0=NPV*(IOB-1)
                                !Which plot relative to vblock
            PV1 = MOD(PE1,NPV)
            IF (PV1.EQ.0) PV1=NPV
            G11 = SQRT( VS(PV1+V0,PV1) )
            DO I=1,NTRT
               D(I) = 0
               DW(I) = 0
            END DO
            DO I=PE0+1,PEN
               IF (I .NE. P1) THEN
                  PVI = MOD(I-PE0,NPV)
                  IF (PVI .EQ. 0) PVI = NPV
                  D( PX(I) ) = D( PX(I) ) + VS(PVI+V0,PV1)/G11
               ELSE
                  D( T1 ) = D( T1 ) + G11
               END IF
            END DO
            DW(1) = DW(1) + CX(COFFSET+1)*D(1)
            DO I=2,NTRT
               DW(I) = DW(I) + CX(COFFSET+I*(I+1)/2)*D(I)
               DO J=1,I-1
                  DW(I) = DW(I) + CX(COFFSET+I*(I-1)/2+J)*D(J)
                  DW(J) = DW(J) + CX(COFFSET+I*(I-1)/2+J)*D(I)
               END DO
            END DO
            DIVC = -1
            DO I=1,NTRT
               DIVC = DIVC + D(I)*DW(I)
            END DO
            DO I=1,NTRT-1
               DO J=I+1,NTRT
                  CXW(I,J) = DW(I)*DW(J)
                  CXW(J,I) = CXW(I,J)
               END DO
               CXW(I,I) = DW(I)*DW(I)
            END DO
            CXW(NTRT,NTRT) = DW(NTRT)*DW(NTRT)
            CX(COFFSET+1) = CX(COFFSET+1) - CXW(1,1)/DIVC
            DO I=2,NTRT
               DO J=1,I-1
                  CX(COFFSET+I*(I-1)/2+J) = CX(COFFSET+I*(I-1)/2+J)-
     +                 CXW(I,J)/DIVC
               END DO
               CX(COFFSET+I*(I+1)/2) = CX(COFFSET+I*(I+1)/2)-
     +              CXW(I,I)/DIVC
            END DO
            D( T1 ) = D( T1 ) - G11
            D( T2 ) = D( T2 ) + G11
            DO I=1,NTRT
               DW(I) = 0
            END DO
            DW(1) = DW(1) + CX(COFFSET+1)*D(1)
            DO I=2,NTRT
               DW(I) = DW(I) + CX(COFFSET+I*(I+1)/2)*D(I)
               DO J=1,I-1
                  DW(I) = DW(I) + CX(COFFSET+I*(I-1)/2+J)*D(J)
                  DW(J) = DW(J) + CX(COFFSET+I*(I-1)/2+J)*D(I)
               END DO
            END DO
            DIVC = 1
            DO I=1,NTRT
               DIVC = DIVC + D(I)*DW(I)
            END DO
            DO I=1,NTRT-1
               DO J=I+1,NTRT
                  CXW(I,J) = DW(I)*DW(J)
                  CXW(J,I) = CXW(I,J)
               END DO
               CXW(I,I)=DW(I)*DW(I)
            END DO
            CXW(NTRT,NTRT) = DW(NTRT)*DW(NTRT)
            CX(COFFSET+1) = CX(COFFSET+1) - CXW(1,1)/DIVC
            DO I=2,NTRT
               DO J=1,I-1
                  CX(COFFSET+I*(I-1)/2+J) = CX(COFFSET+I*(I-1)/2+J)-
     +                 CXW(I,J)/DIVC
               END DO
               CX(COFFSET+I*(I+1)/2) = CX(COFFSET+I*(I+1)/2)-
     +              CXW(I,I)/DIVC
            END DO
         END DO
      ELSE
         DO IOB=1,NOBJ
            COFFSET = NCLEN*(IOB-1)
            EOFFSET = NCLEN*NEXPT*NOBJ + NCLEN*(IOB-1)
            V0=NPV*(IOB-1)
                                !Which plot relative to vblock
            PV1 = MOD(PE1,NPV)
            IF (PV1.EQ.0) PV1=NPV
            G11 = SQRT( VS(PV1+V0,PV1) )
            DO I=1,NTRT
               D(I) = 0
               DW(I) = 0
               DWE(I) = 0
            END DO
            DO I=PE0+1,PEN
               IF (I .NE. P1) THEN
                  PVI = MOD(I-PE0,NPV)
                  IF (PVI .EQ. 0) PVI = NPV
                  D( PX(I) ) = D( PX(I) ) + VS(PVI+V0,PV1)/G11
               ELSE
                  D( T1 ) = D( T1 ) + G11
               END IF
            END DO
            DW(1) = DW(1) + CX(COFFSET+1)*D(1)
            DWE(1) = DWE(1) + CX(EOFFSET+1)*D(1)
            DO I=2,NTRT
               DW(I) = DW(I) + CX(COFFSET+I*(I+1)/2)*D(I)
               DWE(I) = DWE(I) + CX(EOFFSET+I*(I+1)/2)*D(I)
               DO J=1,I-1
                  DW(I) = DW(I) + CX(COFFSET+I*(I-1)/2+J)*D(J)
                  DW(J) = DW(J) + CX(COFFSET+I*(I-1)/2+J)*D(I)
                  DWE(I) = DWE(I) + CX(EOFFSET+I*(I-1)/2+J)*D(J)
                  DWE(J) = DWE(J) + CX(EOFFSET+I*(I-1)/2+J)*D(I)
               END DO
            END DO
            DIVC = -1
            DIVCE = -1
            DO I=1,NTRT
               DIVC = DIVC + D(I)*DW(I)
               DIVCE = DIVCE + D(I)*DWE(I)
            END DO
            DO I=1,NTRT-1
               DO J=I+1,NTRT
                  CXW(I,J) = DW(I)*DW(J)
                  CXW(J,I) = CXW(I,J)
                  CXWE(I,J) = DWE(I)*DWE(J)
                  CXWE(J,I) = CXWE(I,J)
               END DO
               CXW(I,I) = DW(I)*DW(I)
               CXWE(I,I) = DWE(I)*DWE(I)
            END DO
            CXW(NTRT,NTRT) = DW(NTRT)*DW(NTRT)
            CXWE(NTRT,NTRT) = DWE(NTRT)*DWE(NTRT)
            CX(COFFSET+1) = CX(COFFSET+1)-CXW(1,1)/DIVC
            CX(EOFFSET+1) = CX(EOFFSET+1)-CXWE(1,1)/DIVCE
            DO I=2,NTRT
               DO J=1,I-1
                  CX(COFFSET+I*(I-1)/2+J) = CX(COFFSET+I*(I-1)/2+J)-
     +                 CXW(I,J)/DIVC
                  CX(EOFFSET+I*(I-1)/2+J) = CX(EOFFSET+I*(I-1)/2+J)-
     +                 CXWE(I,J)/DIVCE
               END DO
               CX(COFFSET+I*(I+1)/2) = CX(COFFSET+I*(I+1)/2)-
     +              CXW(I,I)/DIVC
               CX(EOFFSET+I*(I+1)/2) = CX(EOFFSET+I*(I+1)/2)-
     +              CXWE(I,I)/DIVCE
            END DO
            D( T1 ) = D( T1 ) - G11
            D( T2 ) = D( T2 ) + G11
            DO I=1,NTRT
               DW(I) = 0
               DWE(I) = 0
            END DO
            DW(1) = DW(1) + CX(COFFSET+1)*D(1)
            DWE(1) = DWE(1) + CX(EOFFSET+1)*D(1)
            DO I=2,NTRT
               DW(I) = DW(I) + CX(COFFSET+I*(I+1)/2)*D(I)
               DWE(I) = DWE(I) + CX(EOFFSET+I*(I+1)/2)*D(I)
               DO J=1,I-1
                  DW(I) = DW(I) + CX(COFFSET+I*(I-1)/2+J)*D(J)
                  DW(J) = DW(J) + CX(COFFSET+I*(I-1)/2+J)*D(I)
                  DWE(I) = DWE(I) + CX(EOFFSET+I*(I-1)/2+J)*D(J)
                  DWE(J) = DWE(J) + CX(EOFFSET+I*(I-1)/2+J)*D(I)
               END DO
            END DO
            DIVC = 1
            DIVCE = 1
            DO I=1,NTRT
               DIVC = DIVC + D(I)*DW(I)
               DIVCE = DIVCE + D(I)*DWE(I)
            END DO
            DO I=1,NTRT-1
               DO J=I+1,NTRT
                  CXW(I,J) = DW(I)*DW(J)
                  CXW(J,I) = CXW(I,J)
                  CXWE(I,J) = DWE(I)*DWE(J)
                  CXWE(J,I) = CXWE(I,J)
               END DO
               CXW(I,I)=DW(I)*DW(I)
               CXWE(I,I)=DWE(I)*DWE(I)
            END DO
            CXW(NTRT,NTRT) = DW(NTRT)*DW(NTRT)
            CXWE(NTRT,NTRT) = DWE(NTRT)*DWE(NTRT)
            CXW(NTRT,NTRT) = DW(NTRT)*DW(NTRT)
            CXWE(NTRT,NTRT) = DWE(NTRT)*DWE(NTRT)
            CX(COFFSET+1) = CX(COFFSET+1)-CXW(1,1)/DIVC
            CX(EOFFSET+1) = CX(EOFFSET+1)-CXWE(1,1)/DIVCE
            DO I=2,NTRT
               DO J=1,I-1
                  CX(COFFSET+I*(I-1)/2+J) = CX(COFFSET+I*(I-1)/2+J)-
     +                 CXW(I,J)/DIVC
                  CX(EOFFSET+I*(I-1)/2+J) = CX(EOFFSET+I*(I-1)/2+J)-
     +                 CXWE(I,J)/DIVCE
               END DO
               CX(COFFSET+I*(I+1)/2) = CX(COFFSET+I*(I+1)/2)-
     +              CXW(I,I)/DIVC
               CX(EOFFSET+I*(I+1)/2) = CX(EOFFSET+I*(I+1)/2)-
     +              CXWE(I,I)/DIVCE
            END DO
         END DO
      END IF
      PX(P1)=T2
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE INDXSU(NRBD,NCBD,NRBV,NCBV,BNO,N,
     +     BSTART,M2,NBLK)
      INTEGER BNO(N),BSTART(M2),NBLK
      INTEGER NRBD,NCBD,NRBV,NCBV,BI
      NPD = NRBD*NCBD
      NPV = NRBV*NCBV
      NVREP = NPD/NPV
      BI = BSTART(NBLK)
      DO I=1,NVREP
         DO J=1,NPV
            BI = BI + 1
            BNO(BI) = NBLK
         END DO
         NBLK=NBLK+1
         BSTART(NBLK) = BI
      END DO
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE ZZDASH(VS,N,NRPB,NCPB,GBLK,NRBV,NCBV,BLKI,FRSTPLOT)
      INTEGER N,NRPB,NCPB,NRBV,NCBV,NRBLK,BLKI(N)
      INTEGER FRSTPLOT
      REAL*8 VS(N,N),GBLK

      NPV = NRBV*NCBV
      IF ((NRPB.EQ.1).AND.(NCPB.EQ.1)) THEN
         DO I = 1,NRBV*NCBV
            VS(I,I) = VS(I,I) + GBLK
         END DO
      ELSE
c     allow for unequal block sizes left after standard blocks allocated
         NRBLK = NRBV/NRPB
         IF (MOD(NRBV,NRPB).NE.0) NRBLK = NRBLK + 1
         DO I=1,NPV
            IR = MOD(I,NRBV)
            IF (IR.EQ.0) IR = NRBV
            IRBLK = IR/NRPB
            IF (MOD(IR,NRPB).NE.0) IRBLK = IRBLK + 1
            IC = I/NRBV
            IF (MOD(I,NRBV).NE.0) IC = IC + 1
            ICBLK = IC/NCPB
            IF (MOD(IC,NCPB).NE.0) ICBLK = ICBLK + 1
            BLKI(FRSTPLOT+I) = IRBLK + NRBLK*(ICBLK-1)
         END DO
         CALL ZZGXE(VS,N,BLKI,NPV,0,GBLK)
      ENDIF
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE ZZGXE(VS,N,PX,NPD,OFFSET,GXE)
      INTEGER PX(N),OFFSET,NPD
      REAL*8 VS(N,N),GXE
C     Problem: if correlation is less than exp area!!!!!!
      DO I=1,(NPD-1)
         T1 = PX(I+OFFSET)
C         IV = MOD(I,NPV)
C         IF (IV .EQ. 0) IV = NPV
         DO J=(I+1),NPD
            T2 = PX(J+OFFSET)
C            JV = MOD(J,NPV)
C            IF (JV .EQ. 0) JV = NPV
            IF (T1.EQ.T2) THEN
               VS(I,J) = VS(I,J) + GXE
               VS(J,I) = VS(I,J)
            ENDIF
         ENDDO
         VS(I,I) = VS(I,I) + GXE
      ENDDO
      VS(NPD,NPD) = VS(NPD,NPD) + GXE
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE URGSWAP(PX,N,P1,T1,P2,T2,CX,NTRT,M,NOBJ)
      REAL*8 CX(M),TMP
      INTEGER PX(N),P1,P2,T1,T2,NTRT,NOBJ,NCLEN,LTI,LTJ,COFFSET
C     This subroutine to swap the rows and columns of the cmatrix CX
C       - used when only 1 experiment
C       - used to swap 2 unreplicated treatments belonging to different
C         groups
      NCLEN = NTRT*(NTRT+1)/2
      IF (T1.LT.T2) THEN
         LTI = T1
         LTJ = T2
      ELSE
         LTI = T2
         LTJ = T1
      END IF
      DO J = 1,NOBJ
         COFFSET = NCLEN*(J-1)
         DO K=1,NTRT
            IF (K.LT.LTI) THEN
c     swap (lti,k) with (ltj,k)  ok
               TMP = CX(COFFSET+LTJ*(LTJ-1)/2+K) !ok
               CX(COFFSET+LTJ*(LTJ-1)/2+K) =     !ok
     +              CX(COFFSET+LTI*(LTI-1)/2+K)  !ok
               CX(COFFSET+LTI*(LTI-1)/2+K) = TMP !ok
            ELSE IF (K.GT.LTJ) THEN
c     swap (k,lti) with (k,ltj)  ok
               TMP = CX(COFFSET+K*(K-1)/2+LTJ)
               CX(COFFSET+K*(K-1)/2+LTJ) = CX(COFFSET+K*(K-1)/2+LTI)
               CX(COFFSET+K*(K-1)/2+LTI) = TMP
            ELSE IF ((K.NE.LTI).AND.(K.NE.LTJ)) THEN  !changed k>lti & k<ltj
c     swap (k,lti) with (ltj,k)  ok
               TMP = CX(COFFSET+LTJ*(LTJ-1)/2+K)
               CX(COFFSET+LTJ*(LTJ-1)/2+K) =
     +              CX(COFFSET+K*(K-1)/2+LTI)
               CX(COFFSET+K*(K-1)/2+LTI) = TMP
            END IF
         END DO
         TMP = CX(COFFSET+LTJ*(LTJ+1)/2)
         CX(COFFSET+LTJ*(LTJ+1)/2) = CX(COFFSET+LTI*(LTI+1)/2)
         CX(COFFSET+LTI*(LTI+1)/2) = TMP
      END DO
      PX(P1)=T2
      PX(P2)=T1
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE SUBMAT(N,VS,IPOSV,NOCC)
      INTEGER IPOSV(N),NOCC
      REAL*8 VS(N,N)
C              ,VR(N,N)
C     Overwrites the first NOCCxNOCC elements of VS with the rows and
C     columns from VS NPDxNPD corresponding to non-zero treatments
C
      VS(1,1) = VS(IPOSV(1),IPOSV(1))
      DO I=2,NOCC
         DO J=1,I-1
            VS(I,J) = VS(IPOSV(I),IPOSV(J))
            VS(J,I) = VS(I,J)
         ENDDO
         VS(I,I) = VS(IPOSV(I),IPOSV(I))
      ENDDO
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE SUBCOV(XMAT,N,M,IPOSV,NOCC,XLIM)
      INTEGER IPOSV(N),NOCC,XLIM
      REAL*8 XMAT(N,M)
C     Overwrites the first NOCC rows of XMAT with the rows of XMAT
C     corresponding to non-zero treatments
C
      DO I=1,NOCC
         DO J=1,XLIM
            XMAT(I,J) = XMAT(IPOSV(I),J)
         ENDDO
      ENDDO
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE UPDAMM(VS,PX,N,P1,T2,CX,NTRT,M,PEN,
     +     NOBJ,IPOSD,IPOSV)
      PARAMETER (NNP = 1500)
      REAL*8 VS(N,N),CX(M),D(NNP),DW(NNP)
      REAL*8 CXW(NNP,NNP),DIVC,G11
      INTEGER PX(N),NCLEN,IPOSD(N),IPOSV(N)
      INTEGER P1,T1,T2,NTRT,PEN,V0
      INTEGER NPV,PV1,PVI,NOBJ,IOB,COFFSET
C     On entry, (PE0,PEN) are (0,NOCC)
C               (V0,VN) are (0,NOCC
c     1. identify the treatment, and which block of PX it is
      NCLEN = NTRT*(NTRT+1)/2
      T1 = PX(P1)
      PV1 = IPOSD(P1) !index of P1 in VS
      NPV = PEN             !(VN-V00)/NOBJ
      DO IOB=1,NOBJ
         COFFSET = NCLEN*(IOB-1)
         V0=NPV*(IOB-1)
                                !Which plot relative to vblock
c         PV1 = PE1
         G11 = SQRT( VS(PV1+V0,PV1) )
         DO I=1,NTRT
            D(I) = 0
            DW(I) = 0
         END DO
         DO I=1,PEN
            IF (I .NE. PV1) THEN
               PVI = I
               D( PX(IPOSV(I)) ) = D( PX(IPOSV(I)) ) +
     +              VS(PVI+V0,PV1)/G11
            ELSE
               D( T1 ) = D( T1 ) + G11
            END IF
         END DO
         DW(1) = DW(1) + CX(COFFSET+1)*D(1)
         DO I=2,NTRT
            DW(I) = DW(I) + CX(COFFSET+I*(I+1)/2)*D(I)
            DO J=1,I-1
               DW(I) = DW(I) + CX(COFFSET+I*(I-1)/2+J)*D(J)
               DW(J) = DW(J) + CX(COFFSET+I*(I-1)/2+J)*D(I)
            END DO
         END DO
         DIVC = -1
         DO I=1,NTRT
            DIVC = DIVC + D(I)*DW(I)
         END DO
         DO I=1,NTRT-1
            DO J=I+1,NTRT
               CXW(I,J) = DW(I)*DW(J)
               CXW(J,I) = CXW(I,J)
            END DO
            CXW(I,I) = DW(I)*DW(I)
         END DO
         CXW(NTRT,NTRT) = DW(NTRT)*DW(NTRT)
         CX(COFFSET+1) = CX(COFFSET+1) - CXW(1,1)/DIVC
         DO I=2,NTRT
            DO J=1,I-1
               CX(COFFSET+I*(I-1)/2+J) = CX(COFFSET+I*(I-1)/2+J)-
     +              CXW(I,J)/DIVC
            END DO
            CX(COFFSET+I*(I+1)/2) = CX(COFFSET+I*(I+1)/2)-
     +           CXW(I,I)/DIVC
         END DO
         D( T1 ) = D( T1 ) - G11
         D( T2 ) = D( T2 ) + G11
         DO I=1,NTRT
            DW(I) = 0
         END DO
         DW(1) = DW(1) + CX(COFFSET+1)*D(1)
         DO I=2,NTRT
            DW(I) = DW(I) + CX(COFFSET+I*(I+1)/2)*D(I)
            DO J=1,I-1
               DW(I) = DW(I) + CX(COFFSET+I*(I-1)/2+J)*D(J)
               DW(J) = DW(J) + CX(COFFSET+I*(I-1)/2+J)*D(I)
            END DO
         END DO
         DIVC = 1
         DO I=1,NTRT
            DIVC = DIVC + D(I)*DW(I)
         END DO
         DO I=1,NTRT-1
            DO J=I+1,NTRT
               CXW(I,J) = DW(I)*DW(J)
               CXW(J,I) = CXW(I,J)
            END DO
            CXW(I,I)=DW(I)*DW(I)
         END DO
         CXW(NTRT,NTRT) = DW(NTRT)*DW(NTRT)
         CX(COFFSET+1) = CX(COFFSET+1) - CXW(1,1)/DIVC
         DO I=2,NTRT
            DO J=1,I-1
               CX(COFFSET+I*(I-1)/2+J) = CX(COFFSET+I*(I-1)/2+J)-
     +              CXW(I,J)/DIVC
            END DO
            CX(COFFSET+I*(I+1)/2) = CX(COFFSET+I*(I+1)/2)-
     +           CXW(I,I)/DIVC
         END DO
      END DO
      PX(P1)=T2
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE FORMCAM(NOCC,NP,MP,NVAR,VMAT,CM,IDES,FRSTPLOT,
     +     LASTV,NCMAT,VGAMMA,IPOSV)
      PARAMETER (NQ = 1500)
      REAL*8 VMAT(NP,NP),CM(MP),VMI(NQ,NQ),CMULT,VGAMMA,VGAMMAI
      INTEGER IDES(NP),NVAR,P1,P2,T1,T2,FRSTPLOT,LASTV
      INTEGER COFFSET,IPOSV(NP)
C        THIS SUBROUTINE IS SUPPOSED TO FORM THE NVAR x NVAR
C        VARCOV MATRIX D'VD
C        FIRST ZERO CM BEFORE SUMMING THE PARTS OF VMAT PICKED OUT
C        BY THE DESIGN
C      CALL ZEROMAT(CM,MP,MP)
C     On entry: VMAT = partitioned corrected vcov matrix NPVi x NPVi
C                 CM = partitioned info matrix NTRTi x NTRT
C               IDES = full design so far
c      call zerovec(cm,mp)
      COFFSET = NVAR*(NVAR+1)/2*(NCMAT-1)
      DO I=1,NOCC-1
         DO J=I+1,NOCC
            VMI(I,J) = VMAT(LASTV+I,J)
            VMI(J,I) = VMI(I,J)
         END DO
         VMI(I,I) = VMAT(LASTV+I,I)
      END DO
      VMI(NOCC,NOCC) = VMAT(LASTV+NOCC,NOCC)
      DO J=1,NOCC
         P1=IPOSV(FRSTPLOT+J)
         T1=IDES(P1)
         DO K=1,NOCC
            CMULT=1D0
            P2=IPOSV(FRSTPLOT+K)
            T2=IDES(P2)
C              ########## CMULT used to zero plots outside dsgn
C               IF ((T2.GT.MAXT).OR.(T1.GT.MAXT)) CMULT=0D0 !changed from 1D0
            IF ((T2.EQ.0).OR.(T1.EQ.0)) then
               CMULT=0D0        !changed from 1D0
               ICPOS=0
            else
               IF (T1.GT.T2) THEN
                  ICPOS = COFFSET+T1*(T1-1)/2+T2
                  CM(ICPOS)=CM(ICPOS)+CMULT*VMI(J,K)/2D0
               ELSE IF (T1.EQ.T2) THEN
                  ICPOS = COFFSET+T1*(T1+1)/2
                  CM(ICPOS)=CM(ICPOS)+CMULT*VMI(J,K)
               ELSE
                  ICPOS = COFFSET+T2*(T2-1)/2+T1
                  CM(ICPOS)=CM(ICPOS)+CMULT*VMI(J,K)/2D0
               ENDIF
            end if
         END DO
      END DO
      IF (VGAMMA.GT.1D-9) THEN
         VGAMMAI=1D0/VGAMMA
         DO I=1,NVAR
            CM(COFFSET+I*(I+1)/2) = CM(COFFSET+I*(I+1)/2) + VGAMMAI
         END DO
      END IF
      RETURN
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC
      SUBROUTINE BLCKX2(XMAT,N,M,XLIM,NRPB,NCPB,NRBD,NCBD,BLKI,frstplot,
     +     ERRCODE)
c      SUBROUTINE BLOCKX(XMAT,N,M,XLIM,NRPB,NCPB,NRBD,NCBD,BLKI)
      INTEGER N,M,XLIM,NRPB,NCPB,NRBD,NCBD
      REAL*8 XMAT(N,M)
      INTEGER NCBLK,NRBLK,BLKNO,BLKI(N),frstplot,ERRCODE
CT      CHARACTER*60 OUTFILE
      NPD = NRBD*NCBD
      NRBLK = NRBD/NRPB
      IF (MOD(NRBD,NRPB).NE.0) NRBLK = NRBLK + 1
      NCBLK = NCBD/NCPB
      IF (MOD(NCBD,NCPB).NE.0) NCBLK = NCBLK + 1
      IF (XLIM+NCBLK*NRBLK.GT.100) THEN
         ERRCODE=30   !too many fixed blk levels
         GOTO 9999 !CALL ERRSUB(ERRCODE,ERRTYPE,OUTFILE,OUTFILE)
      ENDIF
      DO I=1,NPD
         IR = MOD(I,NRBD)
         IF (IR.EQ.0) IR = NRBD
         IRBLK = IR/NRPB
         IF (MOD(IR,NRPB).NE.0) IRBLK = IRBLK + 1
         IC = I/NRBD
         IF (MOD(I,NRBD).NE.0) IC = IC + 1
         ICBLK = IC/NCPB
         IF (MOD(IC,NCPB).NE.0) ICBLK = ICBLK + 1
         BLKNO = IRBLK + NRBLK*(ICBLK-1)
         BLKI(FRSTPLOT+I) = BLKNO
         XMAT(I,XLIM+BLKNO)=1
      END DO
      XLIM=XLIM+NCBLK*NRBLK
 9999 CONTINUE
      END
C     CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC

