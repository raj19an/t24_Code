*-----------------------------------------------------------------------------
* <Rating>848</Rating>
*-----------------------------------------------------------------------------
* Version 4 02/06/00  GLOBUS Release No. 200508 30/06/05
* Version 9.1.0A released on 29/09/89
      SUBROUTINE RE.ACCT.OPEN.BAL
REM "RE.ACCT.OPEN.BAL",850622-001,"MAINPGM"
* Version 1 released on 16/08/85
*
*
* 20/09/02 - EN_10001177
*            Conversion of error messages to error codes.
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.CURRENCY
*************************************************************************
REM "DEFINE PGM NAME (BY USING 'C/RE.ACCT.OPEN.BAL/.../G9999')
*========================================================================
      MAT F = "" ; MAT N = "" ; MAT T = "" ; ID.T = ""
      MAT CHECKFILE = "" ; MAT CONCATFILE = ""
      ID.CHECKFILE = "" ; ID.CONCATFILE = ""
*========================================================================
REM "DEFINE PARAMETERS - SEE 'I_RULES'-DESCRIPTION:
      ID.F = "ACCOUNT.NUMBER" ; ID.N = 16.2 ; ID.T<1> = 'ANT'
      ID.CONCATFILE = "AR"
      Z = 1
      F(Z) = "BAL.DATE" ; N(Z) = "11" ; T(Z) = 'D'
      Z += 1 ; F(Z) = "CURRENCY" ; N(Z) = "03.1" ; T(Z) = 'CCY'
      CHECKFILE(Z) = "CURRENCY":FM:EB.CUR.CCY.NAME:FM:'L.A'
      Z += 1 ; F(Z) = "OPEN.BAL" ; N(Z) = "19" ; T(Z)<1> = 'AMT' ; T(Z)<2> = '-':VM:'2'
      V = Z ; PREFIX = ""
*========================================================================
      IF LEN(V$FUNCTION) > 1 THEN RETURN
* RETURN when pgm used to get parameters only
*------------------------------------------------------------------------
      CALL MATRIX.UPDATE
*------------------------------------------------------------------------
ID.INPUT:
      CALL RECORDID.INPUT
      IF MESSAGE = "RET" THEN RETURN
* return to PGM.SELECTION
      IF MESSAGE = "NEW FUNCTION" THEN
*========================================================================
REM "CHECK FUNCTION:
         IF V$FUNCTION = "V" THEN
            E = "RE.RTN.NO.FUNT.APP" ; V$FUNCTION = ""
ID.ERROR:
            CALL ERR ; GOTO ID.INPUT
         END
*========================================================================
         IF V$FUNCTION = "E" OR V$FUNCTION = "L" THEN
            CALL FUNCTION.DISPLAY ; V$FUNCTION = ""
         END
         GOTO ID.INPUT
      END
*========================================================================
REM "CHECK ID OR CHANGE STANDARD ID:
*========================================================================
      CALL RECORD.READ
      IF MESSAGE = "REPEAT" THEN GOTO ID.INPUT
      CALL MATRIX.ALTER
*========================================================================
REM "SPECIAL CHECKS OR CHANGE FIELDS AFTER READING RECORD(S):
*========================================================================
FIELD.DISPLAY.OR.INPUT:
      IF SCREEN.MODE = "MULTI" THEN CALL FIELD.MULTI.DISPLAY
         ELSE CALL FIELD.DISPLAY
*------------------------------------------------------------------------
      GOTO ID.INPUT
*************************************************************************
   END

