*-----------------------------------------------------------------------------
* <Rating>561</Rating>
*-----------------------------------------------------------------------------
* Version 4 02/06/00  GLOBUS Release No. 200508 30/06/05

      SUBROUTINE RE.STAT.LINE.BAL


*
*************************************************************************
*
* 29/05/97 - GB9700611
*            New file to record the balances for a line by currency and
*            date.
*
*
*
* 20/09/02 - EN_10001177
*            Conversion of error messages to error codes.
*
* 21/03/03 - EN_10001832
*            allow company code in key
*
*************************************************************************
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.RE.STAT.LINE.BAL

*************************************************************************

      GOSUB DEFINE.PARAMETERS

      IF LEN(V$FUNCTION) GT 1 THEN
         GOTO V$EXIT
      END

      CALL MATRIX.UPDATE

REM > GOSUB INITIALISE                ;* Special Initialising

*************************************************************************

* Main Program Loop

      LOOP

         CALL RECORDID.INPUT

      UNTIL MESSAGE = 'RET' DO

         V$ERROR = ''

         IF MESSAGE = 'NEW FUNCTION' THEN

            GOSUB CHECK.FUNCTION         ; * Special Editing of Function

            IF V$FUNCTION EQ 'E' OR V$FUNCTION EQ 'L' THEN
               CALL FUNCTION.DISPLAY
               V$FUNCTION = ''
            END

         END ELSE

REM >       GOSUB CHECK.ID                  ;* Special Editing of ID
REM >       IF ERROR THEN GOTO MAIN.REPEAT

            CALL RECORD.READ
*
            GOSUB CHECK.RECORD

            IF MESSAGE = 'REPEAT' THEN
               GOTO MAIN.REPEAT
            END

            CALL MATRIX.ALTER

            GOSUB PROCESS.DISPLAY        ; * For Display applications

         END

MAIN.REPEAT:
      REPEAT

V$EXIT:
      RETURN                             ; * From main program

*************************************************************************
*                      S u b r o u t i n e s                            *
*************************************************************************

PROCESS.DISPLAY:

* Display the record fields.

      IF SCREEN.MODE EQ 'MULTI' THEN
         CALL FIELD.MULTI.DISPLAY
      END ELSE
         CALL FIELD.DISPLAY
      END

      RETURN

*************************************************************************
*                      Special Tailored Subroutines                     *
*************************************************************************

CHECK.ID:

* Validation and changes of the ID entered.  Set ERROR to 1 if in error.


      RETURN
*
************************************************************************
CHECK.RECORD:
*
      CCY = ID.NEW['-',3,1]
*
      FOR YI = RE.SLB.OPEN.BAL TO RE.SLB.CLOSING.BAL STEP 2
         T(YI) = 'AMT':FM:'-':VM:CCY
      NEXT YI
*
      RETURN


*************************************************************************

CHECK.FUNCTION:

* Validation of function entered.  Set FUNCTION to null if in error.

      IF INDEX('V',V$FUNCTION,1) THEN
         E ='RE.RTN.FUNT.NOT.ALLOW.APP.8'
         CALL ERR
         V$FUNCTION = ''
      END

      RETURN

*************************************************************************

INITIALISE:


      RETURN

*************************************************************************

DEFINE.PARAMETERS:* SEE 'I_RULES' FOR DESCRIPTIONS *


      MAT F = "" ; MAT N = "" ; MAT T = ""
      MAT CHECKFILE = "" ; MAT CONCATFILE = ""
      ID.CHECKFILE = "" ; ID.CONCATFILE = ""

      ID.F = "LINE.CCY.DATE" ; ID.N = "59" ; ID.T = "A"      ; * 10001832
      Z = 1 ; F(Z) = "OPEN.BAL" ; N(Z) = "19" ; T(Z) = "AMT"
      Z += 1 ; F(Z) = "OPEN.BAL.LCL" ; N(Z) = "19" ; T(Z) = "AMT":FM:'-':VM:LCCY
      Z += 1 ; F(Z) = "CR.MOVEMENT" ; N(Z) = "19" ; T(Z) = "AMT"
      Z += 1 ; F(Z) = "CR.MVMT.LCL" ; N(Z) = "19" ; T(Z) = "AMT":FM:'-':VM:LCCY
      Z += 1 ; F(Z) = "DB.MOVEMENT" ; N(Z) = "19" ; T(Z) = "AMT"
      Z += 1 ; F(Z) = "DB.MVMT.LCL" ; N(Z) = "19" ; T(Z) = "AMT":FM:'-':VM:LCCY
      Z += 1 ; F(Z) = "CLOSING.BAL" ; N(Z) = "19" ; T(Z) = "AMT"
      Z += 1 ; F(Z) = "CLOSING.BAL.LCL" ; N(Z) = "19" ; T(Z) = "AMT":FM:'-':VM:LCCY
      Z += 1 ; F(Z) = "MVMT.A.SPLIT" ; N(Z) = "7" ; T(Z) = ""
      Z += 1 ; F(Z) = "MVMT.P.SPLIT" ; N(Z) = "7" ; T(Z) = ""
      Z += 1 ; F(Z) = "MVMT.R.SPLIT" ; N(Z) = "7" ; T(Z) = ""
      Z += 1 ; F(Z) = "CR.MVMT.YTD" ; N(Z) = "19" ; T(Z) = "AMT"
      Z += 1 ; F(Z) = "CR.MVMT.MTH" ; N(Z) = "19" ; T(Z) = "AMT"
      Z += 1 ; F(Z) = "CR.MVMT.YTD.LCL" ; N(Z) = "19" ; T(Z) = "AMT"
      Z += 1 ; F(Z) = "CR.MVMT.MTH.LCL" ; N(Z) = "19" ; T(Z) = "AMT"
      Z += 1 ; F(Z) = "DB.MVMT.YTD" ; N(Z) = "19" ; T(Z) = "AMT"
      Z += 1 ; F(Z) = "DB.MVMT.MTH" ; N(Z) = "19" ; T(Z) = "AMT"
      Z += 1 ; F(Z) = "DB.MVMT.YTD.LCL" ; N(Z) = "19" ; T(Z) = "AMT"
      Z += 1 ; F(Z) = "DB.MVMT.MTH.LCL" ; N(Z) = "19" ; T(Z) = "AMT"

      V = Z

      RETURN

*************************************************************************

   END

