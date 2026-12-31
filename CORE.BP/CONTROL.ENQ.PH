* Version 3 02/06/00  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>1748</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE CONTROL.ENQ.PH
REM "CONTROL.ENQ.PH.UPDATE",840822-001,"MAINPGM"
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.CONTROL.ENQ.PH
*******************************************************************
* 02/09/02 - GLOBUS_EN_10000971
*          Conversion Of all Error Messages to Error Codes
      *******************************************************************
REM "DEFINE PGM NAME (BY USING 'C/CONTROL.ENQ.PH.UPDATE/.../G9999')
      *===============================================================
      MAT F = "" ; MAT N = "" ; MAT T = "" ; ID.T = ""
      MAT CHECKFILE = "" ; MAT CONCATFILE = ""
      ID.CHECKFILE = "" ; ID.CONCATFILE = ""
      *===============================================================
REM "DEFINE PARAMETERS - SEE 'I_RULES'-DESCRIPTION:
      *
* assign maximums permitted *
*
      MAX.PHTMS = 25                     ; * max nbr of Phantoms per user
      MAX.ACTIVE.PHTMS = 5               ; * max nbr of ACTIVE Phantoms permitted per user
      *
      ID.F = "Terminal number" ; ID.N= "3.1" ; ID.T=""
      ID.CONCATFILE = "AR"
      F(1) = "MAX PHTMS" ; N(1) = "2.1.C" ; T(1)=""          ; * 2 Numeric
      F(2) = "MAX ACTIVE PHTMS" ; N(2) = "2.1.C" ; T(2)=""   ; * AR or AL
      F(3) = "LAST ENQ RUN NBR" ; N(3) = "5" ; T(3)<1> = "" ; T(3)<3> = 'EXTERN'
      F(4) = "XX<ENQUIRY NAME" ; N(4) = "15" ; T(4)<1> = "A" ; T(4)<3> = 'EXTERN'
      F(5) = "XX-BGN TIME*DATE" ; N(5) = "20" ; T(5)<1> = "A" ; T(5)<3> = 'EXTERN'
      F(6) = "XX-END TIME*DATE" ; N(6) = "20" ; T(6)<1> = "A" ; T(6)<3> = 'EXTERN'
      F(7) = "XX-STATUS" ; N(7) = "5" ; T(7)<1> = "A" ; T(7)<3> = 'EXTERN'
      F(8) = "XX-CTRL MSG" ; N(8) = "5" ; T(8)<1> = "A" ; T(8)<3> = 'EXTERN'
      F(9) = "XX-PAGES BUILT" ; N(9) = "5" ; T(9)<1> = "A" ; T(9)<3> = 'EXTERN'
      F(10) = "XX-NBR VARIABLES" ; N(10) = "5" ; T(10)<1> = "" ; T(10)<3> = 'EXTERN'
      F(11) = "XX-NOTIFICATION" ; N(11) = "5" ; T(11)<1> = "A" ; T(11)<3> = 'EXTERN'
      F(12) = "XX-PHTM USER NBR" ; N(12) = "5" ; T(12)<1> = "" ; T(12)<3> = 'EXTERN'
      F(13) = "XX-PHTM COMO NAME" ; N(13) = "25" ; T(13)<1> = "A" ; T(13)<3> = 'EXTERN'
      F(14) = "XX>ENQUIRY LEVEL" ; N(14) = "" ; T(14)<1> = "" ; T(14)<3> = 'EXTERN'
      F(15) = "XX>SLCTN NAMES" ; N(15) = "35" ; T(15)<1> = "A" ; T(15)<3> = 'EXTERN'
      F(16) = "XX>OPERANDS" ; N(16) = "35" ; T(16)<1> = "A" ; T(16)<3> = 'EXTERN'
      F(17) = "XX>DATA LISTS" ; N(17) = "35" ; T(17)<1> = "A" ; T(17)<3> = 'EXTERN'
      V = 26 ; PREFIX = ""
      *===============================================================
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
         *===============================================================
REM "CHECK FUNCTION:
         IF V$FUNCTION = "V" THEN
            E = "EB.CEP.NO.FUNT.APP" ; V$FUNCTION = ""
ID.ERROR:
            CALL ERR ; GOTO ID.INPUT
         END
         *===============================================================
         IF V$FUNCTION = "E" OR V$FUNCTION = "L" THEN
            CALL FUNCTION.DISPLAY ; V$FUNCTION = ""
         END
         GOTO ID.INPUT
      END
      *===============================================================
REM "CHECK ID OR CHANGE STANDARD ID:
      *===============================================================
      CALL RECORD.READ
      IF MESSAGE = "REPEAT" THEN GOTO ID.INPUT
      CALL MATRIX.ALTER
      *===============================================================
REM "SPECIAL CHECKS OR CHANGE FIELDS AFTER READING RECORD(S):
      *===============================================================
FIELD.DISPLAY.OR.INPUT:
      BEGIN CASE
            CASE SCREEN.MODE = "MULTI" ; IF FILE.TYPE = "I" THEN CALL FIELD.MULTI.INPUT ; ELSE CALL FIELD.MULTI.DISPLAY
         CASE FILE.TYPE = "I" ; CALL FIELD.INPUT
         CASE OTHERWISE ; CALL FIELD.DISPLAY
      END CASE
      *------------------------------------------------------------------------
HANDLE.MESSAGE:
      BEGIN CASE
         CASE MESSAGE = ""
            *===========================================================
REM "DEFINE SPECIAL FIELD CHECKS:
REM AF = FIELD.NO ; AV = MULTIVALUE NO
            *===========================================================
            *
            * Now do the validation on the fields
            *
            BEGIN CASE
                  *
               CASE AF EQ 1
                  IF COMI GT MAX.PHTMS THEN
                     E ='EB.CEP.LESS.THAN':FM:MAX.PHTMS + 1
                  END
                  *
               CASE AF EQ 2
                  *
                  IF COMI GT MAX.ACTIVE.PHTMS THEN
                     E ='EB.CEP.LESS.THAN':FM:MAX.ACTIVE.PHTMS + 1
                  END
*
            END CASE
            *
            IF E THEN T.SEQU='IFLD' ; CALL ERR ; E=''        ; * Error so go to last field again
            IF T.SEQU <> "" THEN T.SEQU<-1> = A+1  ; * Setup next field
            GOTO FIELD.DISPLAY.OR.INPUT
            *------------------------------------------------------------------------
         CASE MESSAGE = "VAL"
            MESSAGE = ""
            IF V$FUNCTION = "D" OR V$FUNCTION = "R" THEN
               *========================================================
REM "HANDLING REVERSAL:
               *========================================================
               NULL
            END ELSE
               *===========================================================
REM "HANDLING 'VAL'-CHECKS:
               *===========================================================
REM "HANDLE AUTOM. CALCULATED FIELDS (BEGINNING WITH OVERRIDE):
               *===========================================================
REM "HANDLING UPDATE SPECIAL FILES:
               *===========================================================
            END
            CALL UNAUTH.RECORD.WRITE
            IF MESSAGE = "ERROR" THEN GOTO FIELD.DISPLAY.OR.INPUT
            IF MESSAGE = "AUT" THEN GOTO HANDLE.MESSAGE
         CASE MESSAGE = "AUT"
            *===========================================================
REM "DEFINE FINAL CHECKS BEFORE STORING AUTHORISED LIFE FILE RECORD:
            *===========================================================
            * reversal sometimes after special checks only
            CALL AUTH.RECORD.WRITE
            IF MESSAGE = "ERROR" THEN GOTO FIELD.DISPLAY.OR.INPUT
      END CASE
      GOTO ID.INPUT
      *************************************************************
   END
