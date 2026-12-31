*-----------------------------------------------------------------------------
* <Rating>1311</Rating>
*-----------------------------------------------------------------------------
* Version 9 15/11/00  GLOBUS Release No. 200508 30/06/05

      SUBROUTINE AM.COMPOSITE.ARC

*************************************************************************
* EN10000526    - Back Value Composite Performance Recalculation.
* Author        - Am team Chennai.
* Date Created  - 2002.05.22
*               - Archive tabe to store AM.COMPOSITE periodically.
*
*
* 26/09/02 - GLOBUS_EN_10001220
*          Conversion Of all Error Messages to Error Codes
*
*************************************************************************


$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.AM.COMPOSITE.ARC
$INSERT I_F.CURRENCY
$INSERT I_F.INVESTMENT.PROGRAM
$INSERT I_F.AM.COMPOSITE
$INSERT I_F.AM.COMPOSITE.PORTFOLIO
$INSERT I_F.DATES

*************************************************************************

      GOSUB DEFINE.PARAMETERS

      IF LEN(V$FUNCTION) GT 1 THEN
         GOTO V$EXIT
      END

      CALL MATRIX.UPDATE

      GOSUB INITIALISE                   ; * Special Initialising

*************************************************************************

* Main Program Loop

      LOOP

         CALL RECORDID.INPUT

      UNTIL (MESSAGE EQ 'RET')

         V$ERROR = ''

         IF MESSAGE EQ 'NEW FUNCTION' THEN

            GOSUB CHECK.FUNCTION         ; * Special Editing of Function

            IF V$FUNCTION EQ 'E' OR V$FUNCTION EQ 'L' THEN
               CALL FUNCTION.DISPLAY
               V$FUNCTION = ''
            END

         END ELSE

            GOSUB CHECK.ID               ; * Special Editing of ID
            IF V$ERROR THEN GOTO MAIN.REPEAT

            CALL RECORD.READ

            IF MESSAGE EQ 'REPEAT' THEN
               GOTO MAIN.REPEAT
            END

            CALL MATRIX.ALTER

            GOSUB CHECK.RECORD           ; * Special Editing of Record
            IF V$ERROR THEN GOTO MAIN.REPEAT

            LOOP
               GOSUB PROCESS.FIELDS      ; * ) For Input
               GOSUB PROCESS.MESSAGE     ; * ) Applications
            WHILE (MESSAGE EQ 'ERROR') REPEAT

         END

MAIN.REPEAT:
      REPEAT

V$EXIT:
      RETURN                             ; * From main program

*************************************************************************
*                      S u b r o u t i n e s                            *
*************************************************************************

PROCESS.FIELDS:

* Input or display the record fields.

      LOOP
         IF SCREEN.MODE EQ 'MULTI' THEN
            IF FILE.TYPE EQ 'I' THEN
               CALL FIELD.MULTI.INPUT
            END ELSE
               CALL FIELD.MULTI.DISPLAY
            END
         END ELSE
            IF FILE.TYPE EQ 'I' THEN
               CALL FIELD.INPUT
            END ELSE
               CALL FIELD.DISPLAY
            END
         END

      WHILE NOT(MESSAGE)

         GOSUB CHECK.FIELDS              ; * Special Field Editing

         IF T.SEQU NE '' THEN T.SEQU<-1> = A + 1

      REPEAT

      RETURN

*************************************************************************

PROCESS.MESSAGE:

* Processing after exiting from field input (PF5)

      IF MESSAGE = 'DEFAULT' THEN
         MESSAGE = 'ERROR'               ; * Force the processing back
         IF V$FUNCTION <> 'D' AND V$FUNCTION <> 'R' THEN
            GOSUB CROSS.VALIDATION
         END
      END

      IF MESSAGE = 'PREVIEW' THEN
         MESSAGE = 'ERROR'               ; * Force the processing back
         IF V$FUNCTION <> 'D' AND V$FUNCTION <> 'R' THEN
            GOSUB CROSS.VALIDATION
            IF NOT(V$ERROR) THEN
REM >               GOSUB DELIVERY.PREVIEW   ; * Activate print preview
            END
         END
      END

      IF MESSAGE EQ 'VAL' THEN
         MESSAGE = ''
         BEGIN CASE
            CASE V$FUNCTION EQ 'D'
               GOSUB CHECK.DELETE        ; * Special Deletion checks
            CASE V$FUNCTION EQ 'R'
               GOSUB CHECK.REVERSAL      ; * Special Reversal checks
            CASE OTHERWISE
               GOSUB CROSS.VALIDATION    ; * Special Cross Validation
               IF NOT(V$ERROR) THEN
                  GOSUB OVERRIDES
               END
         END CASE
         IF NOT(V$ERROR) THEN
            GOSUB BEFORE.UNAU.WRITE      ; * Special Processing before write
         END
         IF NOT(V$ERROR) THEN
            CALL UNAUTH.RECORD.WRITE
            IF MESSAGE NE "ERROR" THEN
               GOSUB AFTER.UNAU.WRITE    ; * Special Processing after write
            END
         END

      END

      IF MESSAGE EQ 'AUT' THEN
         GOSUB AUTH.CROSS.VALIDATION     ; * Special Cross Validation
         IF NOT(V$ERROR) THEN
            GOSUB BEFORE.AUTH.WRITE      ; * Special Processing before write
         END

         IF NOT(V$ERROR) THEN

            CALL AUTH.RECORD.WRITE

            IF MESSAGE NE "ERROR" THEN
               GOSUB AFTER.AUTH.WRITE    ; * Special Processing after write
            END
         END

      END

      RETURN

*************************************************************************
*                      Special Tailored Subroutines                     *
*************************************************************************

CHECK.ID:

* Validation and changes of the ID entered.  Set ERROR to 1 if in error.

      IF E THEN V$ERROR = 1

      RETURN

*************************************************************************

CHECK.RECORD:

* Validation and changes of the Record.  Set ERROR to 1 if in error.


      RETURN

*************************************************************************

CHECK.FIELDS:
REM > CALL XX.CHECK.FIELDS
      IF E THEN
         T.SEQU = "IFLD"
         CALL ERR
      END

      RETURN

*************************************************************************

CROSS.VALIDATION:

*
      V$ERROR = ''
      ETEXT = ''
      TEXT = ''
*
REM > CALL XX.CROSSVAL
*
* If END.ERROR has been set then a cross validation error has occurred
*
      IF END.ERROR THEN
         A = 1
      LOOP UNTIL T.ETEXT<A> <> "" DO A = A+1 ; REPEAT
         T.SEQU = A
         V$ERROR = 1
         MESSAGE = 'ERROR'
      END
      RETURN                             ; * Back to field input via UNAUTH.RECORD.WRITE

*************************************************************************

OVERRIDES:
*
*  Overrides should reside here.
*
      V$ERROR = ''
      ETEXT = ''
      TEXT = ''
REM > CALL XX.OVERRIDE
*

*
      IF TEXT = "NO" THEN                ; * Said NO to override
         V$ERROR = 1
         MESSAGE = "ERROR"               ; * Back to field input

      END
      RETURN

*************************************************************************

AUTH.CROSS.VALIDATION:


      RETURN

*************************************************************************

CHECK.DELETE:


      RETURN

*************************************************************************

CHECK.REVERSAL:


      RETURN

*************************************************************************
DELIVERY.PREVIEW:

      RETURN

*************************************************************************

BEFORE.UNAU.WRITE:
*
*  Contract processing code should reside here.
*
REM > CALL XX.         ;* Accounting, Schedule processing etc etc

      IF TEXT = "NO" THEN                ; * Said No to override
         CALL TRANSACTION.ABORT          ; * Cancel current transaction
         V$ERROR = 1
         MESSAGE = "ERROR"               ; * Back to field input
         RETURN
      END

*
* Additional updates should be performed here
*
REM > CALL XX...



      RETURN

*************************************************************************

AFTER.UNAU.WRITE:


      RETURN

*************************************************************************

AFTER.AUTH.WRITE:


      RETURN

*************************************************************************

BEFORE.AUTH.WRITE:

      BEGIN CASE
         CASE R.NEW(V-8)[1,3] = "INA"    ; * Record status
REM > CALL XX.AUTHORISATION
         CASE R.NEW(V-8)[1,3] = "RNA"    ; * Record status
REM > CALL XX.REVERSAL

      END CASE

      RETURN

*************************************************************************

CHECK.FUNCTION:

* Validation of function entered.  Set FUNCTION to null if in error.

      IF INDEX('V',V$FUNCTION,1) THEN
         E ='AM.RTN.FUNT.NOT.ALLOWED.APP.2'
         CALL ERR
         V$FUNCTION = ''
      END

      RETURN

*************************************************************************

INITIALISE:

      RETURN

*************************************************************************

DEFINE.PARAMETERS:* SEE 'I_RULES' FOR DESCRIPTIONS *

*
*
*
      MAT F = "" ; MAT N = "" ; MAT T = ""
      MAT CHECKFILE = "" ; MAT CONCATFILE = ""
      ID.CHECKFILE = "" ; ID.CONCATFILE = ""
*
      ID.F = "KEY" ; ID.N = "18..C" ; ID.T = "A"
*
*
      Z = 0
*
*
      Z += 1 ; F(Z) = "XX.LL.DESCRIPTION" ; N(Z) = "35.1" ; T(Z) = "A" ; T(Z)<3> = 'NOINPUT'
*
      Z += 1 ; F(Z) = "XX.COMPOSITE.NARR" ; N(Z) = "35..C" ; T(Z) = "A" ; T(Z)<3> = 'NOINPUT'
*
      Z += 1 ; F(Z) = 'START.DATE' ; N(Z) = "11..C" ; T(Z) = "D" ; T(Z)<3> = 'NOINPUT'
*
      Z += 1 ; F(Z) = 'CLOSE.DATE' ; N(Z) = "11..C" ; T(Z) = "D" ; T(Z)<3> = 'NOINPUT'
*
      Z += 1 ; F(Z) = "XX.CLOSE.NARR" ; N(Z) = "35..C" ; T(Z) = "A" ; T(Z)<3> = 'NOINPUT'
*
      Z += 1 ; F(Z) = 'CURRENCY.REF' ; N(Z) = "3.1.C" ; T(Z) = "CCY" ; T(Z)<3> = 'NOINPUT'
*
      Z += 1 ; F(Z) = "INVESTMENT.PROGRAM" ; N(Z) = "5.1.C" ; T(Z) = "A" ; T(Z)<3> = 'NOINPUT'
*
      Z += 1 ; F(Z) = "MINIMUM.PTF.VALUE" ; N(Z) = "18..C" ; T(Z) = 'AMT' ; T(Z)<3> = 'NOINPUT'
*
      Z += 1 ; F(Z) = "MAXIMUM.PTF.VALUE" ; N(Z) = "18..C" ; T(Z) = 'AMT' ; T(Z)<3> = 'NOINPUT'
*
      Z += 1 ; F(Z) = "VALUE.TOLERANCE" ; N(Z) = "8..C" ; T(Z) = 'R' ; T(Z)<3> = 'NOINPUT'
*
      Z += 1 ; F(Z) = "EXCL.VAL.DUR" ; N(Z) = "1..C" ; T(Z)<3> = 'NOINPUT'
*
      Z += 1 ; F(Z) = "CASHFLOW.TOLERANCE" ; N(Z) = "8..C" ; T(Z)<3> = 'NOINPUT'
*
      Z += 1 ; F(Z) = "EXCL.CASHFLOW.DUR" ; N(Z) = "1..C" ; T(Z)<3> = 'NOINPUT'
*
      Z += 1 ; F(Z) = "ELIGIBILITY.PERIOD" ; N(Z) = "2..C" ; T(Z)<3> = 'NOINPUT'
      Z += 1 ; F(Z) = 'LAST.LAUNCH.DATE' ; N(Z) = "11..C" ; T(Z) = "D" ; T(Z)<3> = 'NOINPUT'
*
      Z +=1 ; F(Z) = 'XX.SP.EXCL.CODE' ; N(Z) = "35..C" ; T(Z)<1> = 'A' ; T(Z)<3> = 'NOINPUT'
*
      Z +=1 ; F(Z) = 'XX.SP.EXCL.P1.V' ; N(Z) = "35..C" ; T(Z)<1> = 'A' ; T(Z)<3> = 'NOINPUT'
*
      Z +=1 ; F(Z) = 'XX.SP.EXCL.P2.V' ; N(Z) = "35..C" ; T(Z)<1> = 'A' ; T(Z)<3> = 'NOINPUT'
*
      Z +=1 ; F(Z) = 'XX.SP.EXCL.P3.V' ; N(Z) = "35..C" ; T(Z)<1> = 'A' ; T(Z)<3> = 'NOINPUT'
*
      Z +=1 ; F(Z) = 'XX.SP.EXCL.DUR' ; N(Z) = "1..C" ; T(Z) = 'N' ; T(Z)<3> = 'NOINPUT'
*
      Z +=1 ; F(Z) = 'BENCHMARK' ; N(Z) = "20..C" ; T(Z)<3> = 'NOINPUT'
*
      Z +=1 ; F(Z) = 'RESERVED.5' ; N(Z) = '' ; T(Z)<1> = 'A' ; T(Z)<3> = 'NOINPUT'
*
      Z +=1 ; F(Z) = 'RESERVED.4' ; N(Z) = '' ; T(Z)<1> = 'A' ; T(Z)<3> = 'NOINPUT'
*
      Z +=1 ; F(Z) = 'RESERVED.3' ; N(Z) = '' ; T(Z)<1> = 'A' ; T(Z)<3> = 'NOINPUT'
*
      Z +=1 ; F(Z) = 'RESERVED.2' ; N(Z) = '' ; T(Z)<1> = 'A' ; T(Z)<3> = 'NOINPUT'
*
      Z +=1 ; F(Z) = 'RESERVED.1' ; N(Z) = '' ; T(Z)<1> = 'A' ; T(Z)<3> = 'NOINPUT'
*
      Z +=1 ; F(Z) = 'XX.LOCAL.REF' ; N(Z) = "30" ; T(Z)<1> = 'A' ; T(Z)<3> = 'NOINPUT'
*
      Z +=1 ; F(Z) = 'XX.OVERRIDE' ; N(Z) = "35" ; T(Z)<1> = 'A' ; T(Z)<3> = 'NOINPUT'
*
      V = Z + 9 ; PREFIX = "AM.COMP.ARC"
*
REM > CALL XX.FIELD.DEFINITIONS

      RETURN

*************************************************************************

   END
