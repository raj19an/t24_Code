*-----------------------------------------------------------------------------
* <Rating>409</Rating>
*-----------------------------------------------------------------------------
* Version 9 15/11/00  GLOBUS Release No. G14.0.00 11/06/03

    SUBROUTINE REV.GROUP.CP
*
*************************************************************************
* Reverse a previous days pool.                                         *
*************************************************************************
*   MODIFICATIONS
*  ---------------
*
* 13/09/01 - EN_100000013
*            New Program - Paul Gibbons
*
* 28/04/02 - EN_10000529
*            Agregate balances on cash pool records not being reversed
*
* 28/08/02 - BG_100001898
*            Earlier this live template was written with the GLOBUS
*            routine TEMPLATE as the base. But this being a LIVE-FILE
*            has now been changed with the GLOBUS routine TEMPLATE.L as
*            the base. Apart from this change, no other change has been
*            made to the template as such.
*
* 18/10/02 - GLOBUS_EN_10001417
*            Conversion Of all Error Messages to Error Codes
*
* 15/11/02 - BG_100002702
*            Bug Fixes - Change the 4th spare parameter(S2) to ERROR.TABLE
*            in AC.CP.GROUP.REVERSAL to display the errors captured.
*
*            The template crashes on verifying as this is a live template
*            but verify function is used . Hence Call to Record read &
*            Matrix alter are commented.
*
* 21/11/02 - GLOBUS_BG_100002835
*            Further changes to the fix done in BG_100002702 to call
*            MATRIX.ALTER for 'V' function and to call RECORD.READ for
*            all functions other than 'V'.
*
* 21/07/03 - BG_100004838
*            Amend call to AC.CP.GROUP.REVERSAL for parameter change
*
* 27/01/06 - EN_10002758
*            Modified to check the cash pool group parameter record is
*            not in the Euro conversion process.
*
* 06/10/08 - BG_100020271
*            made the changes to browser compatible.
*
*************************************************************************
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ACCOUNT       ;* Other Inserts required for Checkfiles, etc.
    $INSERT I_F.CUSTOMER
    $INSERT I_F.SEC.ACC.MASTER
*
    $INSERT I_CASH.POOL.COMMON
    $INSERT I_F.REV.GROUP.CP
    $INSERT I_F.DATES
    $INSERT I_F.AC.CP.GROUP.PARAM       ;* EN_10002758 S/E

*************************************************************************

    GOSUB INITIALISE          ;* Special Initialising

    GOSUB DEFINE.PARAMETERS

    IF LEN(V$FUNCTION) GT 1 THEN
        GOTO V$EXIT
    END

    CALL MATRIX.UPDATE


*************************************************************************

* Main Program Loop

    LOOP

        CALL RECORDID.INPUT

    UNTIL MESSAGE = 'RET' DO

        V$ERROR = ''

        IF MESSAGE = 'NEW FUNCTION' THEN

            GOSUB CHECK.FUNCTION        ;* Special Editing of Function

            IF V$FUNCTION EQ 'E' OR V$FUNCTION EQ 'L' THEN
                CALL FUNCTION.DISPLAY
                V$FUNCTION = ''
            END

        END ELSE

*            CALL RECORD.READ             ; * BG_100002702 S/E

* BG_100002835 - s
* After REV.GROUP.CP is verified, the record cannot be viewed again
* by using 'S' function as RECORD.READ is commented above.
* So, call RECORD.READ for all functions other than 'V'.

            IF V$FUNCTION NE 'V' THEN
                CALL RECORD.READ
            END ELSE
                GOSUB CHECK.ID
            END

            IF V$ERROR THEN GOTO MAIN.REPEAT

* BG_100002835 - e

            IF MESSAGE = 'REPEAT' THEN
                GOTO MAIN.REPEAT
            END

*            CALL MATRIX.ALTER            ; * BG_100002702 S/E

* BG_100002835 - s
* When REV.GROUP.CP is verified, the record doesn't get built as the
* call to MATRIX.ALTER is commented above.  So, call MATRIX.ALTER only
* for the 'V' function

            IF V$FUNCTION EQ 'V' THEN
                CALL MATRIX.ALTER
            END
* BG_100002835 - e

            IF V$FUNCTION NE 'V' THEN GOSUB PROCESS.DISPLAY       ;* For Display applications

        END

MAIN.REPEAT:
    REPEAT

    V$EXIT:
    RETURN          ;* From main program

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

* BG_100004838 -s
    IF INDEX('V',V$FUNCTION,1) THEN

        ER = ''
        CALL F.MATREAD('F.':APPLICATION,ID.NEW,MAT R.NEW,500,F.FILE,ER)

* EN_10002758 S
        IF NOT(ER) THEN
            R.AC.CP.GROUP.PARAM = ''
            CALL F.READ(FN.AC.CP.GROUP.PARAM, ID.NEW, R.AC.CP.GROUP.PARAM, F.AC.CP.GROUP.PARAM, ER)
            IF NOT(ER) THEN
                IF R.AC.CP.GROUP.PARAM<AC.GP.EUCC.PROCESS> # "" THEN
                    ER = "EU.RTN.ACCP.GROUP.UNDER.CONVERSION"
                END
            END
        END
* EN_10002758 E

        IF ER = '' THEN
            REV.GROUP = ID.NEW
            CALL AC.CP.GROUP.REVERSAL (REV.GROUP, ER)
        END

        IF ER THEN
            E = ER
            CALL ERR
            MESSAGE = 'REPEAT'
            V$ERROR = 1
        END ELSE
            MESSAGE = 'RET'
            CALL JOURNAL.UPDATE(EB.DAT.TODAY)
        END
    END
* BG_100004838 -e

    RETURN


*************************************************************************

CHECK.FUNCTION:

* Validation of function entered.  Set FUNCTION to null if in error.
*
    RETURN

*************************************************************************

INITIALISE:
*
* Define often used checkfile variables
*
    CHK.ACCOUNT = "ACCOUNT":FM:AC.SHORT.TITLE:FM:"L"
    CHK.CUSTOMER = "CUSTOMER":FM:EB.CUS.SHORT.NAME:FM:'.A'
    CHK.CUSTOMER.SECURITY = "CUSTOMER.SECURITY":FM:0:FM:'':FM:"CUSTOMER":FM:EB.CUS.SHORT.NAME:FM:'..S'
    CHK.SAM = "SEC.ACC.MASTER":FM:SC.SAM.ACCOUNT.NAME:FM:'..S'

* BG_100004838 - removed all OPF sts

* EN_10002758 S
    FN.AC.CP.GROUP.PARAM = 'F.AC.CP.GROUP.PARAM'
    F.AC.CP.GROUP.PARAM = ''
    CALL OPF(FN.AC.CP.GROUP.PARAM,F.AC.CP.GROUP.PARAM)
* EN_10002758 E

    RETURN

*************************************************************************

DEFINE.PARAMETERS:

    CALL REV.GROUP.CP.FIELD.DEFINITIONS

    RETURN

*************************************************************************

END

