*-----------------------------------------------------------------------------
* <Rating>157</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE EU.CCY.CONV.BUILD
*_______________________________________________________________________________
*
* EU.CCY.CONV.BUILD
* -----------------
* This routine builds the work file 'EU.CONV.BASE.WORK' for currency conversion.
* To build it, this routine reads EU.PARAMETER file and gets the ids of
* EU.CONVERSION.PROCESS file from the field LCCY.CONV.REC.
*
* Read the EU.CONVERSION.PROCESS file and get ids of EU.CONVERSION.PARAM. Build
* the work with id ID.COMPANY as below for each EU.CONVERSION.PROCESS ID with
* EU.CONVERSION.PARAM IDs.
*
* EU.CONVERSION.PROCESS.ID**EU.CONVERSION.PARAM.ID<FM>...
*
* Modification logs:
* ------------------
* 21/12/2005 - GLOBUS_EN_10002720
*              New routine to build EU.CONV.BASE.WORK file.
*              Ref: SAR-2005-10-04-0001
*
*_______________________________________________________________________________

*--- Insert files
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.EU.PARAMETER
    $INSERT I_F.EU.CONVERSION.PROCESS
*_______________________________________________________________________________

*--- Subroutines

    GOSUB INITIALISE
    IF CONV.LIST THEN
        GOSUB BUILD.CONV.WORK.FILE
    END

    IF CCY.CONV.BUILD.LIST THEN
        GOSUB WRITE.WORK.FILE
    END

    RETURN
*_______________________________________________________________________________

INITIALISE:
*----------

    F.EU.ACCOUNT.CONTROL = ''
    FN.EU.ACCOUNT.CONTROL = "F.EU.ACCOUNT.CONTROL"

    F.EU.CONVERSION.PROCESS = ''
    FN.EU.CONVERSION.PROCESS = 'F.EU.CONVERSION.PROCESS'

    F.AC.CCY.CONVERSION = ''
    FN.AC.CCY.CONVERSION = 'F.AC.CCY.CONVERSION'

    F.EU.CONV.BASE.WORK = ''
    FN.EU.CONV.BASE.WORK = 'F.EU.CONV.BASE.WORK'

    F.EU.PARAMETER = ''
    FN.EU.PARAMETER = 'F.EU.PARAMETER'

    CALL OPF(FN.EU.ACCOUNT.CONTROL, F.EU.ACCOUNT.CONTROL)
    CALL OPF(FN.EU.CONVERSION.PROCESS, F.EU.CONVERSION.PROCESS)
    CALL OPF(FN.EU.CONV.BASE.WORK, F.EU.CONV.BASE.WORK)
    CALL OPF(FN.AC.CCY.CONVERSION, F.AC.CCY.CONVERSION)
    CALL OPF(FN.EU.PARAMETER,F.EU.PARAMETER)

    CLEARFILE F.EU.CONV.BASE.WORK

    CCY.CONV.BUILD.LIST = ''
    R.EU.PARAM = ''
    ER = ''
    CALL F.READ(FN.EU.PARAMETER, ID.COMPANY, R.EU.PARAM, F.EU.PARAMETER, ER)

    IF ER THEN
        TEXT = "NO EU.PARAMETER FOR COMPANY ":ID.COMPANY
        GOTO FATAL.ERROR
    END

    CONV.LIST = RAISE(R.EU.PARAM<EUP.LCCY.CONV.REC>)

    LOCATE 'CURRENCY' IN CONV.LIST<1> SETTING Y.POS THEN
        IF Y.POS NE 1 THEN
            CONV.LIST = DELETE(CONV.LIST, Y.POS)
            CONV.LIST = 'CURRENCY':CONV.LIST
        END
    END

    RETURN
*_______________________________________________________________________________

BUILD.CONV.WORK.FILE:
*--------------------
*--- Prepare the base ccy conversion list.

    Y.CNT = DCOUNT(CONV.LIST, FM)
    Y.IDX = 0
    LOOP
        Y.IDX += 1
    WHILE Y.IDX <= Y.CNT
        Y.EU.CONV.PROCESS.ID = CONV.LIST<Y.IDX>
        IF Y.EU.CONV.PROCESS.ID THEN
            ER = '' ; R.EU.CONV.PROCESS = ''
            CALL F.READ(FN.EU.CONVERSION.PROCESS,Y.EU.CONV.PROCESS.ID,R.EU.CONV.PROCESS,F.EU.CONVERSION.PROCESS,ER)
            IF ER THEN
                TEXT = 'UNABLE TO READ EU.CONVERSION.PROCESS RECORD &':FM:Y.EU.CONV.PROCESS.ID
                GOSUB FATAL.ERROR
            END
            CONV.PROCESS.REC = RAISE(R.EU.CONV.PROCESS<EU.CPR.CONV.RECORD>)
            LOOP
                REMOVE Y.CONV.PROCESS.ID FROM CONV.PROCESS.REC SETTING POS
            WHILE Y.CONV.PROCESS.ID:POS
                BUILD.LIST = Y.EU.CONV.PROCESS.ID :'**':Y.CONV.PROCESS.ID
                IF CCY.CONV.BUILD.LIST THEN
                    CCY.CONV.BUILD.LIST := @FM:BUILD.LIST
                END ELSE
                    CCY.CONV.BUILD.LIST = BUILD.LIST
                END
            REPEAT
        END
    REPEAT

    RETURN
*_______________________________________________________________________________

WRITE.WORK.FILE:
*--------------

*---Write the euro ccy conversion base list with ID.COMPANY as id.
    CALL F.WRITE(FN.EU.CONV.BASE.WORK, ID.COMPANY, CCY.CONV.BUILD.LIST)

    RETURN
*_______________________________________________________________________________

FATAL.ERROR:
*-----------

    CALL FATAL.ERROR("EU.CCY.CONV.BUILD")

END
