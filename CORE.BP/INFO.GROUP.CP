*-----------------------------------------------------------------------------
* <Rating>482</Rating>
*-----------------------------------------------------------------------------
* Version 9 15/11/00  GLOBUS Release No. G11.0.00 29/06/00

    SUBROUTINE INFO.GROUP.CP
*
*************************************************************************
* Display only application that displays the results of on online sweep *
* for a specified group without doing any of the updates.               *
*                                                                       *
*************************************************************************
*   MODIFICATIONS                                                       *
*  ---------------                                                      *
*                                                                       *
* 11/05/01 - GB0101310                                                  *
*            EN0000000                                                  *
*            New Program - P Dougherty                                  *
*                                                                       *
* 26/08/02 - BG_100001898                                               *
*            Earlier this live template was written with the GLOBUS     *
*            routine TEMPLATE as the base. But this being a LIVE-FILE   *
*            has now been changed with the GLOBUS routine TEMPLATE.L as *
*            the base. Apart from this change, no other change has been *
*            made to the template as such.                              *
*                                                                       *
* 18/10/02 - GLOBUS_EN_10001417
*          Conversion Of all Error Messages to Error Codes
*
* 18/11/02 - BG_100002702
*            The template crashes on Verifying, as this is a live template
*            but verify function is used . Hence Call to Record read &
*            Matrix alter are commented.
*
* 21/11/02 - GLOBUS_BG_100002835
*            Further changes to the fix done in BG_100002702 to call
*            MATRIX.ALTER for 'V' function and to call RECORD.READ for
*            all functions other than 'V'.
*
* 29/09/03 - BG_100004969 - Forward fix of CI_10010938
*            - Display the errors encountered while manipulating the
*              sweep info.
*            - Removing the changes of BG_100002702, BG_100002835
*              and just having the check that Call to RECORD.READ
*              need not be done when V$FUNCTION = 'V'
*
* 27/01/06 - EN_10002758
*            Modified to check the cash pool group parameter record is
*            not in the Euro conversion process.
*
* 21/08/08 - CI_10057164
*            made the changes to browser compatible
*
*************************************************************************
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ACCOUNT       ;* Other Inserts required for Checkfiles, etc.
    $INSERT I_F.CUSTOMER
    $INSERT I_F.SEC.ACC.MASTER
    $INSERT I_F.DATES         ;* CI_10010938 -s/e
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

            IF V$ERROR THEN GOTO MAIN.REPEAT

            IF V$FUNCTION NE 'V' THEN   ;* Check introduced to avoid any crash - CI_10010938 -s/e
                CALL RECORD.READ
            END ELSE    ;* CI_10010938 -s/e
                GOSUB CHECK.ID
            END

            IF MESSAGE = 'REPEAT' THEN
                GOTO MAIN.REPEAT
            END

            CALL MATRIX.ALTER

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
    IF INDEX('V',V$FUNCTION,1) THEN
        CALL F.MATREAD('F.':APPLICATION,ID.NEW,MAT R.NEW,500,F.FILE,ER)
        IF ER THEN
            E ="AC.RTN.REC.MISS"        ;* CI_10010938
        END ELSE
* EN_10002758 S
            R.AC.CP.GROUP.PARAM = ''
            ER = ''
            CALL F.READ(FN.AC.CP.GROUP.PARAM, ID.NEW, R.AC.CP.GROUP.PARAM, F.AC.CP.GROUP.PARAM, ER)
            IF ER THEN
                E = "AC.RTN.REC.MISS"
            END ELSE
                IF R.AC.CP.GROUP.PARAM<AC.GP.EUCC.PROCESS> # "" THEN
                    E = "EU.RTN.ACCP.GROUP.UNDER.CONVERSION"
                END ELSE
                    MAT R.NEW = ''
                    CALL AC.CP.INFO.SWEEP
                END
            END
* EN_10002758 E
        END

* CI_10010938 -s
        IF E THEN
            CALL ERR
            MESSAGE = 'REPEAT'
            V$ERROR = 1
        END ELSE
            MESSAGE = 'RET'
            CALL JOURNAL.UPDATE(EB.DAT.TODAY)
        END
    END
* CI_10010938 -e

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

* EN_10002758 S
    FN.AC.CP.GROUP.PARAM = 'F.AC.CP.GROUP.PARAM'
    F.AC.CP.GROUP.PARAM = ''
    CALL OPF(FN.AC.CP.GROUP.PARAM,F.AC.CP.GROUP.PARAM)
* EN_10002758 E

    RETURN

*************************************************************************

DEFINE.PARAMETERS:  * SEE 'I_RULES' FOR DESCRIPTIONS *

    CALL INFO.GROUP.CP.FIELD.DEFINITIONS

    RETURN

*************************************************************************

END

