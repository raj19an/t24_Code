* Version 6 02/06/00  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>2425</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE ARCHIVES.INIT.TAPE
REM "ARCHIVES.INIT.TAPE",871113-001,"MAINPGM with Working file"
*
* 20/02/03 - GLOBUS_BG_100003483
*            Converted '$' to '_' in routine name.
*
* 04/06/03 - GLOBUS_BG_100004358
*            Conversion "$" & "_"  to "."  in routine name.
*            (overwrite/ignore the previous conversion of  "$" to "_").
*            This is to ensure that routines will compile and work in
*            jBASE 4.1 and on non ASCII platforms.
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_SCREEN.VARIABLES
*************************************************************************
REM "DEFINE PGM NAME (BY USING 'C/ARCHIVES.INIT.TAPE/.../G9999')
*
* Handle Phantom run:
      IF PHNO THEN CALL ARCHIVES.INIT.TAPE.RUN ; RETURN
*
*========================================================================
      MAT F = "" ; MAT N = "" ; MAT T = "" ; ID.T = ""
      MAT CHECKFILE = "" ; MAT CONCATFILE = ""
      ID.CHECKFILE = "" ; ID.CONCATFILE = ""
*========================================================================
REM "DEFINE PARAMETERS - SEE 'I_RULES'-DESCRIPTION:
      ID.F = "KEY" ; ID.N = "14.1" ; ID.T = "S"
      ID.CONCATFILE = "AL"
      F(1) = "XX.XX.DESCRIPTION" ; N(1) = "35" ; T(1) = "A"
      F(2) = "TAPE.UNIT" ; N(2) = "1"
      F(3) = "LOGICAL.TAPE.NO" ; N(3) = "1"
      F(4) = "DENSITY" ; N(4) = "4"
      T(4)<2> = "800_1600_3200_6250"
      V = 13 ; PREFIX = "ARC.INI"
*========================================================================
      IF LEN(V$FUNCTION) > 1 THEN
         R(2) = "No input = unit 0"
         R(3) = "No input = logical no. 1":FM
         R(3) := "Caution: Other input requires a tape which contains "
         R(3) := "this no. minus 1 and a WEOF-mark":FM
         R(3) := "E.g. input = '2' and logical no. 1 ends on a physical "
         R(3) := "2nd tape: 2nd tape has to be used"
         R(4) := "Input defines tape drive density in bpi"
         RETURN
* RETURN when pgm used to get parameters only
      END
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
         FUNCTION.SAVE = V$FUNCTION
         IF INDEX("ABDEFQ",V$FUNCTION,1) THEN
            E = "EB.AIT.NO.FUNT.APP" ; V$FUNCTION = ""
ID.ERROR:
            CALL ERR ; GOTO ID.INPUT
         END
*========================================================================
         IF V$FUNCTION = "V" THEN
            FILE.TYPE = "I"
         END ELSE
            IF V$FUNCTION = "L" THEN CALL FUNCTION.DISPLAY ; V$FUNCTION = ""
         END
         GOTO ID.INPUT
      END
*========================================================================
REM "CHECK ID OR CHANGE STANDARD ID:
      PRINT @(0,L1ST-3):S.CLEAR.EOL:
* clear 2nd line (may be occupied by output text)
*========================================================================
      CALL RECORD.READ
      IF MESSAGE = "REPEAT" THEN GOTO ID.INPUT
      CALL MATRIX.ALTER
*========================================================================
REM "SPECIAL CHECKS OR CHANGE FIELDS AFTER READING RECORD(S):
*========================================================================
FIELD.DISPLAY.OR.INPUT:
      BEGIN CASE
            CASE SCREEN.MODE = "MULTI" ; IF FILE.TYPE = "I" THEN CALL FIELD.MULTI.INPUT ; ELSE CALL FIELD.MULTI.DISPLAY
         CASE FILE.TYPE = "I" ; CALL FIELD.INPUT
         CASE OTHERWISE ; CALL FIELD.DISPLAY
      END CASE
*------------------------------------------------------------------------
      BEGIN CASE
         CASE MESSAGE = ""
*========================================================================
REM "DEFINE SPECIAL FIELD CHECKS:
*========================================================================
            IF T.SEQU <> "" THEN T.SEQU<-1> = A+1
            GOTO FIELD.DISPLAY.OR.INPUT
*------------------------------------------------------------------------
         CASE MESSAGE = "VAL" OR MESSAGE = "VER"
            MESSAGE = ""
            IF V$FUNCTION = "V" THEN IF END.ERROR = "" THEN
               YWRITE = 0 ; A = 1
               LOOP UNTIL A > V OR YWRITE DO
                  IF R.NEW(A) <> R.OLD(A) THEN YWRITE = 1 ELSE A += 1
               REPEAT
               IF YWRITE = 0 THEN GOTO CALL.OVERLAY.ROUTINE
* Call overlay pgm. immediately - no checks for no change of record
            END
*-----------------------------------------------------------------------
            IF V$FUNCTION = "R" THEN
               END.ERROR = ""
            END ELSE
*========================================================================
REM "HANDLING 'VAL'-CHECKS:
*========================================================================
REM "HANDLE AUTOM. CALCULATED FIELDS (BEGINNING WITH OVERRIDE):
*========================================================================
REM "HANDLING UPDATE SPECIAL FILES:
*========================================================================
            END
            IF END.ERROR THEN
               IF END.ERROR = "Y" THEN
                  P = 0 ; A = 1
               LOOP UNTIL T.ETEXT<A> <> "" DO A = A+1 ; REPEAT
                  T.SEQU = A
                  IF SCREEN.MODE = "SINGLE" THEN
                     PRINT S.BELL:
                     IF INPUT.BUFFER = C.F THEN
                        INPUT.BUFFER = INPUT.BUFFER[3,99]
* cancel C.F-function after C.W-key usage
                     END
                  END ELSE
                     E = T.ETEXT<A> ; CALL ERR
                  END
               END ELSE
                  T.SEQU = "ACTION" ; E = END.ERROR ; L = 22 ; CALL ERR
               END
               PRINT @(63,21): S.CLEAR.EOL: ; VAL.TEXT = ""
               GOTO FIELD.DISPLAY.OR.INPUT
            END
*========================================================================
REM "DEFINE FINAL CHECKS BEFORE STORING AUTHORISED LIFE FILE RECORD:
*========================================================================
            CALL AUTH.RECORD.WRITE
            IF MESSAGE NE 'ERROR' THEN
               IF V$FUNCTION = "V" THEN
CALL.OVERLAY.ROUTINE:
                  V$FUNCTION = FUNCTION.SAVE ; CALL ARCHIVES.INIT.TAPE.RUN
                  IF V$FUNCTION = "B" THEN V$FUNCTION = "V"
               END
            END
*-----------------------------------------------------------------------
      END CASE
      GOTO ID.INPUT
*************************************************************************
   END
