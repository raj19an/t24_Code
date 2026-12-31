* Version 6 02/06/00  GLOBUS Release No. G10.2.01 25/02/00
*-----------------------------------------------------------------------------
* <Rating>296</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE IN2.D (N1, T1)
REM "IN2.D",850625-001
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_GTS.COMMON             ;* GLOBUS_BG_100006363
$INSERT I_F.OFS.SOURCE              ;* GLOBUS_BG_100006363
*
* Incoming: N1 = a) Number of maximum char. (including mask char.)
*                b) '.', c) Number of minimum char.
*           T1 = Field 1 = '.D'
*                Field 2 = "" or '1000' (Year < 1950)
*                Field 5 = "" or 'R' (when right adjusted)
*                          or 'C' (= 'R' + Converting space to zero)
*                Field 6 =  used in the insert routine for using machine
*                           date as base.
*
*           COMI
*           TODAY = Today's date
*           T.REMTEXT(19) = Month's text table
*
* Outgoing: COMI = may be modified
*           DISPLAY = masked COMI
*
*************************************************************************
*MODIFICATIONS:
*
* 08/03/04 - GLOBUS_BG_100006363
*          Added the following inserts I_GTS.COMMON and I_F.OFS.SOURCE.  They are used by the 
*          insert I_CHECK.DATE
*
************************************************************************
*
*
      ETEXT = "" ; V$DISPLAY = ""
      CONVERT " " TO "" IN COMI
* cancel space (not needed blanks)
   LOOP WHILE COMI[1,1] = "0" DO COMI = COMI[2,99] ; REPEAT
* cancel leading zeros
      IF COMI = "" THEN
         IF FIELD(N1,".",2) <> "" THEN ETEXT = "EB.RTN.INP.MISS.1"
         RETURN
      END
      YMAX = FIELD(N1,".",1)-14
*
* Check part 1: NO.
*
      COMI2 = FIELD(COMI,".",ID.T<7>,99) ; COMI = FIELD(COMI,".",1,ID.T<7>-1)
      IF COMI = "" THEN ETEXT = "EB.RTN.MISS" ; RETURN
      YLEN = LEN(COMI) ; IF YLEN > YMAX THEN
         ETEXT ="EB.RTN.NO..TOO.MANY.CHARACTERS" ; RETURN
      END
      FOR X = 1 TO YLEN
         IF COMI[X,1] < "0" OR COMI[X,1] > "9" THEN
            ETEXT ="EB.RTN.NO..INVALID.NUMERIC.CHAR" ; RETURN
         END
      NEXT X
*
* Check part 2: Date
*
      COMI1 = COMI ; COMI = COMI2
*
*========================================================================
$INSERT I_CHECK.DATE
*========================================================================
*
      IF T1<5> = "" THEN
         V$DISPLAY = COMI1
      END ELSE
         V$DISPLAY = FMT(COMI1,YMAX:"R")
         IF T1<5> = "C" THEN CONVERT " " TO "0" IN V$DISPLAY
      END
      V$DISPLAY = V$DISPLAY:" . ":COMI[7,2]:" ":FIELD(T.REMTEXT(19)," ",COMI[5,2]):" ":COMI[1,4]
      COMI = COMI1:".":COMI ; RETURN
*
*************************************************************************
   END
