* Version 10 02/06/00  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>3271</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE CAPTL.INCREASE.TYP
*
*
* PIF GB9200967; Changed SC.CIT.ADVICE field to be null or numeric rather
* than 'YES' or 'NO'. (pete 30/10/92). Also made fields 'WITH.RIGHTS' and
* 'DEFAULT.TO.SEC.NO' mutually exclusive.
*
*
* 23/09/02 - EN_10001200
*            Conversion of error messages to error codes.
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.CAPTL.INCREASE.TYP
*************************************************************************
*
*========================================================================
      MAT F = "" ; MAT N = "" ; MAT T = "" ; ID.T = ""
      MAT CHECKFILE = "" ; MAT CONCATFILE = ""
      ID.CHECKFILE = "" ; ID.CONCATFILE = ""
*========================================================================
REM "DEFINE PARAMETERS - SEE 'I_RULES'-DESCRIPTION:
* FIELD DEFINITIONS FOR CAPTL.INCREASE.TYP
*
      ID.F = 'REQUEST.TYPE'
      ID.N = '5'
      ID.T<1> = 'S'
      ID.CHECKFILE = ''
      ID.CONCATFILE = 'AR'
*
      F(1) = 'XX.LL.DESCRIPTION' ; N(1) = '35.1'
      F(2) = 'XX.LL.SHORT.NAME' ; N(2) = '15.1'
      F(3) = 'CALCULATE.RIGHT' ; N(3) = '2..C'
      F(4) = 'POSTING' ; N(4) = '2..C'
      F(5) = 'WITH.RIGHTS' ; N(5) = '2..C'
      F(6) = 'DEFAULT.TO.SEC.NO' ; N(6) = '2..C'
      F(7) = 'CALC.SUBS.DETAILS' ; N(7) = '2..C'
      F(8) = 'ACCOUNT.CREDIT' ; N(8) = '2..C'
      F(9) = "ACCOUNT.DEBIT" ; N(9) = '2..C'
      F(10) = 'ADVICE' ; N(10) = '5..'
      F(11) = 'ORIG.REQ.TYPE' ; N(11) = '5..C'
      F(12) = 'CREDIT.SHORT' ; N(12) = '2..C'
*
      T(1)<1> = 'A'
      T(2)<1> = 'A'
      T(3)<1> = '' ; T(3)<2> = 'Y_NO'
      T(4)<1> = '' ; T(4)<2> = 'Y_NO'
      T(5)<1> = '' ; T(5)<2> = 'Y_NO'
      T(6)<1> = '' ; T(6)<2> = 'Y_NO'
      T(7)<1> = '' ; T(7)<2> = 'Y_NO'
      T(8)<1> = '' ; T(8)<2> = 'Y_NO'
      T(9)<1> = '' ; T(9)<2> = 'Y_NO'
      T(10)<1> = ''
      T(11) = 'S'
      T(12)<1> = '' ; T(12)<2> = 'Y_NO'
*
      CHECKFILE(11) = 'CAPTL.INCREASE.TYP':FM:SC.CIT.DESCRIPTION:FM:'L'
*
      V = 21                             ; * number of fields
*
*========================================================================
      IF LEN(V$FUNCTION) > 1 THEN RETURN
* RETURN when pgm used to get parameters only
*------------------------------------------------------------------------
      CALL MATRIX.UPDATE
*------------------------------------------------------------------------
ID.INPUT:
      CALL RECORDID.INPUT
      IF MESSAGE = "RET" THEN
         RETURN
      END
* return to PGM.SELECTION
      IF MESSAGE = "NEW FUNCTION" THEN
*========================================================================
REM "CHECK FUNCTION:
         IF V$FUNCTION = "V" OR V$FUNCTION = "R" THEN
            E = "SC.CIT.NO.FUNT.APP" ; V$FUNCTION = ""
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
      BEGIN CASE
         CASE SCREEN.MODE = "MULTI" ; IF FILE.TYPE = "I" THEN CALL FIELD.MULTI.INPUT ELSE CALL FIELD.MULTI.DISPLAY
         CASE FILE.TYPE = "I" ; CALL FIELD.INPUT
         CASE OTHERWISE ; CALL FIELD.DISPLAY
      END CASE
*------------------------------------------------------------------------
HANDLE.MESSAGE:
      BEGIN CASE
         CASE MESSAGE = ""
*========================================================================
REM "DEFINE SPECIAL FIELD CHECKS:
*========================================================================
            BEGIN CASE
               CASE AF = SC.CIT.ORIG.REQ.TYPE
                  IF COMI = '' THEN
                     IF R.NEW(SC.CIT.ADVICE) THEN
                        E ='SC.CIT.INP.MISS'
                        T.SEQU = 'IFLD' ; CALL ERR
                        GOTO FIELD.DISPLAY.OR.INPUT
                     END
                  END ELSE
                     IF R.NEW(SC.CIT.ADVICE) = '' THEN
                        E ='SC.CIT.INP.NOT.ALLOW.IF.ADVICE.EQ.'
                        T.SEQU = 'IFLD' ; CALL ERR
                        GOTO FIELD.DISPLAY.OR.INPUT
                     END ELSE
                        IF COMI = ID.NEW THEN
                           E ='SC.CIT.INVALID.REQUEST.TYPE'
                           T.SEQU = 'IFLD' ; CALL ERR
                           GOTO FIELD.DISPLAY.OR.INPUT
                        END
                     END
                  END
               CASE AF > SC.CIT.SHORT.NAME
                  IF COMI = "" THEN
                     T.SEQU = "IFLD"
                     INPUT.BUFFER = "NO"
                     GOTO FIELD.DISPLAY.OR.INPUT
                  END
            END CASE
            IF T.SEQU <> "" THEN T.SEQU<-1> = A + 1
            GOTO FIELD.DISPLAY.OR.INPUT
*------------------------------------------------------------------------
         CASE MESSAGE = "VAL"
            MESSAGE = ""
            IF V$FUNCTION = "D" OR V$FUNCTION = "R" THEN
*========================================================================
REM "HANDLING REVERSAL:
*========================================================================
               NULL
            END ELSE
*========================================================================
REM "HANDLING 'VAL'-CHECKS:
*========================================================================
REM "HANDLE AUTOM. CALCULATED FIELDS (BEGINNING WITH OVERRIDE):
*
* CHECK FOR DEFAULT VALUES
*
               FOR I = 3 TO 9
                  IF R.NEW(I) = "" THEN R.NEW(I) = "NO"
               NEXT I
               IF R.NEW(12) = "" THEN
                  R.NEW(12) = "NO"
               END
               E = ''
*
               AF = SC.CIT.WITH.RIGHTS
               IF R.NEW(SC.CIT.WITH.RIGHTS) = 'Y' AND R.NEW(SC.CIT.DEFAULT.TO.SEC.NO) = 'Y' THEN
                  E ='SC.CIT.WITH.RIGHTS.DEFAULT.TO.SEC.NO.CANT.BOTH.YES'
               END
               IF E THEN ETEXT = E ; CALL STORE.END.ERROR
               E = ''
               AF = SC.CIT.ORIG.REQ.TYPE
               IF R.NEW(AF) = '' THEN
                  IF R.NEW(SC.CIT.ADVICE) THEN
                     E ='SC.CIT.INP.MISS'
                  END
               END ELSE
                  IF R.NEW(SC.CIT.ADVICE) = '' THEN
                     E ='SC.CIT.INP.NOT.ALLOW.IF.ADVICE.EQ.'
                  END ELSE
                     IF R.NEW(AF) = ID.NEW THEN
                        E ='SC.CIT.INVALID.REQUEST.TYPE'
                     END
                  END
               END
               IF E THEN ETEXT = E ; CALL STORE.END.ERROR
               E = ''
*
               AF = SC.CIT.CREDIT.SHORT
               IF R.NEW(AF) = 'Y' THEN
                  IF R.NEW(SC.CIT.ACCOUNT.CREDIT) NE 'Y' THEN
                     E ='SC.CIT.AC.CR.EQ.YES'
                  END
               END
*
               IF E THEN ETEXT = E ; CALL STORE.END.ERROR
*========================================================================
REM "HANDLING UPDATE SPECIAL FILES:
*========================================================================
            END
            CALL UNAUTH.RECORD.WRITE
            IF MESSAGE = "ERROR" THEN GOTO FIELD.DISPLAY.OR.INPUT
            IF MESSAGE = "AUT" THEN GOTO HANDLE.MESSAGE
         CASE MESSAGE = "AUT"
*========================================================================
REM "DEFINE FINAL CHECKS BEFORE STORING AUTHORISED LIFE FILE RECORD:
            CALL AUTH.RECORD.WRITE
            IF MESSAGE = "ERROR" THEN GOTO FIELD.DISPLAY.OR.INPUT
      END CASE
      GOTO ID.INPUT
*************************************************************************
   END
