*-----------------------------------------------------------------------------
* <Rating>393</Rating>
*-----------------------------------------------------------------------------
* Version 6 06/02/01  GLOBUS Release No. 200508 30/06/05

      SUBROUTINE ACCR.ACCT.TRAN.CH

************************************************************************
*
* 27/02/96 - GB9500240
*            Ensure AMT fields are defined as 18 or 19 characters
*
* 24/01/97 - GB9700045
*            Remove the date part from the id field. Only
*            one current record must be held per account
*            File to be renamed as ACCR.ACCT.TRAN.CH
*
* 04/08/97 - GB9700885
*             Entry id's now longer, DDDDDUUUUUTTTTT.NN
*             D = Date
*             U = @USERNO
*             T = Time
*             N = Sequence Number
*
* 18/09/02 - GLOBUS_EN_10001159
*          Conversion Of all Error Messages to Error Codes
************************************************************************

$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_SCREEN.VARIABLES
$INSERT I_F.ACCOUNT
$INSERT I_F.TRANSACTION
$INSERT I_F.TRANSACTION.CHARGE
$INSERT I_F.ACCR.ACCT.TRAN.CH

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

      RETURN
*
***************************************************************************
CHECK.RECORD:
*
      ACCT.CCY = ""
      CALL DBR("ACCOUNT":FM:AC.CURRENCY, ID.NEW, ACCT.CCY)
*
      T(IC.ACTC.CHARGE.AMT) = "AMT":FM:"-":VM:ACCT.CCY
      T(IC.ACTC.SUB.TOTAL) = "AMT":FM:"-":VM:ACCT.CCY
      T(IC.ACTC.CHRG.TOT) = "AMT":FM:"-":VM:ACCT.CCY

      RETURN

*************************************************************************

CHECK.FUNCTION:

* Validation of function entered.  Set FUNCTION to null if in error.

      IF INDEX('V',V$FUNCTION,1) THEN
         E ='IC.RTN.FUNT.NOT.ALLOWED.APP'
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

      ID.F = "ACCOUNT.ID" ; ID.N = "16.8" ; ID.T = "ACC"
      ID.T<4> = "R################"
      Z = 0
      Z+=1 ; F(Z) = "XX<STMT.ENTRY.ID" ; N(Z) = "25" ; T(Z) = 'A'
      Z+=1 ; F(Z) = "XX-SYSTEM.DATE" ; N(Z) = "11" ; T(Z) = "D"
      Z+=1 ; F(Z) = "XX-XX<TRANS.CHARGE" ; N(Z) = "20" ; T(Z) = 'A'
      CHECKFILE(Z) = "TRANSACTION.CHARGE":FM:IC.TCH.DESCRIPTION:FM:'L.A'
      Z+=1 ; F(Z) = "XX>XX>CHARGE.AMT" ; N(Z) = "16" ; T(Z) = 'A'
      Z+=1 ; F(Z) = "XX<TRANSACTION.ID" ; N(Z) = "3" ; T(Z) = 'A'
      CHECKFILE(Z) = "TRANSACTION":FM:AC.TRA.NARRATIVE:FM:'L.A'
      Z+=1 ; F(Z) = "XX-QUANTITY" ; N(Z) = "6" ; T(Z) = 'AMT'
      Z+=1 ; F(Z) = "XX>SUB.TOTAL" ; N(Z) = "19" ; T(Z) = 'AMT'
      Z+=1 ; F(Z) = "XX.STMT.ID.TOTAL" ; N(Z) = "17" ; T(Z) = 'A'
      Z+=1 ; F(Z) = "XX<TRANS.CHRG.ID" ; N(Z) = "8" ; T(Z) = "A"
      Z+=1 ; F(Z) = "XX-XX<YR.MTH" ; N(Z) = "6" ; T(Z) = ""
      Z+=1 ; F(Z) = "XX>XX>CHRG.TOT" ; N(Z) = "19" ; T(Z) = "AMT"

      V = Z


      RETURN

*************************************************************************

   END
