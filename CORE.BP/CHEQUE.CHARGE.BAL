* Version 5 23/03/01  GLOBUS Release No. 200511 31/10/05
*-----------------------------------------------------------------------------
* <Rating>648</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE CHEQUE.CHARGE.BAL


* 20/09/02 - EN_10001178
*            Conversion of error messages to error codes.

*-----------------------------------------------------------------------------

$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.ACCOUNT            ;* Other Inserts required for Checkfiles, etc.
$INSERT I_F.CUSTOMER
$INSERT I_F.FT.COMMISSION.TYPE
$INSERT I_F.FT.CHARGE.TYPE
$INSERT I_F.TAX
$INSERT I_F.CHEQUE.CHARGE.BAL

*-----------------------------------------------------------------------------

      GOSUB INITIALISE                   ; * Special Initialising

      GOSUB DEFINE.PARAMETERS

      IF LEN(V$FUNCTION) GT 1 THEN
         GOTO V$EXIT
      END

      CALL MATRIX.UPDATE


*-----------------------------------------------------------------------------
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

            GOSUB CHECK.ID               ; * Special Editing of ID
            IF V$ERROR THEN GOTO MAIN.REPEAT

            CALL RECORD.READ

            IF MESSAGE = 'REPEAT' THEN
               GOTO MAIN.REPEAT
            END

            CALL MATRIX.ALTER

            GOSUB CHECK.RECORD

            GOSUB PROCESS.DISPLAY        ; * For Display applications

         END

MAIN.REPEAT:
*-----------
      REPEAT

V$EXIT:
*------
      RETURN                             ; * From main program
*-----------------------------------------------------------------------------


*-----------------------------------------------------------------------------
*                      S u b r o u t i n e s                                 *
*-----------------------------------------------------------------------------


*-----------------------------------------------------------------------------
PROCESS.DISPLAY:
*---------------

* Display the record fields.

      IF SCREEN.MODE EQ 'MULTI' THEN
         CALL FIELD.MULTI.DISPLAY
      END ELSE
         CALL FIELD.DISPLAY
      END

      RETURN
*-----------(Process.Display)
*-----------------------------------------------------------------------------



*-----------------------------------------------------------------------------
*                      Special Tailored Subroutines                          *
*-----------------------------------------------------------------------------

CHECK.ID:
*--------
* Validation and changes of the ID entered.  Set ERROR to 1 if in error.


      RETURN
*-----------(Check.Id)
*-----------------------------------------------------------------------------


*-----------------------------------------------------------------------------
CHECK.FUNCTION:
*--------------
* Validation of function entered.  Set FUNCTION to null if in error.

      IF INDEX('V',V$FUNCTION,1) THEN
         E ='ST.RTN.FUNT.NOT.ALLOW.APP.1'
         CALL ERR
         V$FUNCTION = ''
      END

      RETURN
*-----------(Check.Function)
*-----------------------------------------------------------------------------

INITIALISE:
*----------
* Define often used checkfile variables
*


      RETURN
*-----------(Initialise)
*-----------------------------------------------------------------------------


*-----------------------------------------------------------------------------
DEFINE.PARAMETERS:* SEE 'I_RULES' FOR DESCRIPTIONS *
*-----------------

      CALL CHEQUE.CHARGE.BAL.FIELD.DEFINITIONS

      RETURN
*-----------(Define.Parameters)
*-----------------------------------------------------------------------------



*-----------------------------------------------------------------------------
CHECK.RECORD:
*------------
      CTR2 = DCOUNT(R.NEW(CC.BAL.CHEQUE.STATUS),VM)
      FOR J.CNT = 1 TO CTR2

         COUNTER1 = DCOUNT(R.NEW(CC.BAL.CHRG.CODE)<1,J.CNT>,SM)
         JS.X = 0
         FOR JS.X = 1 TO COUNTER1
            CHG.ID = ''
            CHG.ID = R.NEW(CC.BAL.CHRG.CODE)<1,J.CNT,JS.X>
            ENRI = ''
            CALL DBR('FT.CHARGE.TYPE':FM:FT5.SHORT.DESCR:FM:'L.A.S',CHG.ID,ENRI)
            IF ETEXT THEN CALL DBR('FT.COMMISSION.TYPE':FM:FT4.SHORT.DESCR:FM:'L.A.S',CHG.ID,ENRI)
            GOSUB SET.ENRICH
         NEXT JS.X
         CHG.ID = ''

         COUNTER2 = DCOUNT(R.NEW(CC.BAL.TAX.CODE)<1,J.CNT>,SM)
         JS.X = 0
         FOR JS.X = 1 TO COUNTER2
            TAX.ID = ''
            TAX.ID = R.NEW(CC.BAL.TAX.CODE)<1,J.CNT,JS.X>
            ENRI = ''
            CALL DBR('TAX':FM:EB.TAX.SHORT.DESCR:FM:'L.A.S',TAX.ID,ENRI)
            GOSUB SET.ENRICH
         NEXT JS.X
      NEXT J.CNT

      RETURN
*-----------(Check.Record)
*-----------------------------------------------------------------------------


*-----------------------------------------------------------------------------
SET.ENRICH:
*----------
      BEGIN CASE
         CASE CHG.ID NE ''
            FLD = CC.BAL.CHRG.CODE:".":J.CNT:".":JS.X
         CASE TAX.ID NE ''
            FLD = CC.BAL.TAX.CODE:".":J.CNT:".":JS.X
      END CASE
      LOCATE FLD IN T.FIELDNO<1> SETTING J ELSE GOTO SET.ENRICH.EXIT

      T.ENRI<J,-1> = ENRI
*
SET.ENRICH.EXIT:
*---------------

      RETURN
*-----------(Set.Enrich)
*-----------------------------------------------------------------------------


   END

