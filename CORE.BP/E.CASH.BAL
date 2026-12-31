*-----------------------------------------------------------------------------
* <Rating>-13</Rating>
*-----------------------------------------------------------------------------
* Version 3 29/09/00  GLOBUS Release No. G11.0.00 29/06/00
*************************************************************************
*
    SUBROUTINE E.CASH.BAL
*
*************************************************************************
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.ACCOUNT
    $INSERT I_AccountService_AvailableBalanceDetails
    $INSERT I_AccountService_WorkingBalance
*
*************************************************************************
*
* This routine is called by the enquiry 'NOSTRO.POS' which displays
* the nostro balances for the next five working days.
*
* The routine will calculate the next five working days based on the
* current account currency passed in R.RECORD and determine the
* balance for each day by analysing the value dated balance fields on
* the account record.
*
* The results will be passed back in the O.DATA string as :-
*
*  R.RECORD         =   Account record - from correct company
*  O.DATA<1,1>      =   VAL.DATE:SM:VAL.DATE:SM:... (5)
*  O.DATA<1,2>      =   BALANCE:SM:BALANCE:SM:... (5)
*
*************************************************************************
*MODIFICATION.HISTORY:
*=====================
* PIF GB9301840; Added Country code to call to CDT.
*
* 16/05/06 - GLOBUS_CI_10041102
*            The obsolete account fields should be changed
*
*
* 20/05/11 - Enhancement - 182581 / Task- 191536
*            Moving Balances to ECB from Account Balance Fields.
*
*
* 06/06/11 - ENHANCEMENT 182577 / Task 191523
*            Moving Balances from ACCOUNT to ECB
*    	     Moving Cashflow Management Fields to ECB
*
*************************************************************************
    GOSUB INITIALISE
    GOSUB PROCESS
    RETURN
*--------------------------------------------------------------------------
INITIALISE:
***********
    HOLD.RECORD = R.RECORD
    F.ACCOUNT = ""
    CALL OPF("F.ACCOUNT", F.ACCOUNT)
*
* Read account from correct company.
*
    CALL F.READ("F.ACCOUNT",O.DATA,R.RECORD,F.ACCOUNT,"")
*
* get balance using service routine.
    accountKey = O.DATA
    response.Details = ''
    workingBal = ''
    CALL  AccountService.getWorkingBalance(accountKey, workingBal, response.Details)
*
* ACCOUNT SERVICE FOR CASH POOL
    AC.AVAIL.BAL.DET=''
    CALL AccountService.getAvailableBalanceDetails(O.DATA,AC.AVAIL.BAL.DET,RESPONSE)

    RETURN
*--------------------------------------------------------------------------
PROCESS:
*********

    C.DATE = TODAY
    C.BAL = workingBal<Balance.workingBal>
    V.DATE = AC.AVAIL.BAL.DET<AvailableBalanceDetails.availableDate>
    D.MOV = AC.AVAIL.BAL.DET<AvailableBalanceDetails.avAuthDbMvmt>
    C.MOV = AC.AVAIL.BAL.DET<AvailableBalanceDetails.avAuthCrMvmt>
    V.BAL = AC.AVAIL.BAL.DET<AvailableBalanceDetails.availableBal>
    COUNTRY.CODE = R.RECORD<AC.CURRENCY>[1,2]
    REGION.CODE = COUNTRY.CODE:'00'
    V$DIV = 1000
    O.DATA = ''

    IF NOT(C.BAL) THEN
        C.BAL = 0
    END
    FOR I = 1 TO 5
        LOCATE C.DATE IN V.DATE<1,1> BY 'AL' SETTING POS THEN
            C.BAL = V.BAL<1,POS>
        END ELSE
            BEGIN CASE
                CASE V.DATE EQ ''
                    NULL
                CASE V.DATE<1,POS>
                    C.BAL = V.BAL<1,POS> - D.MOV<1,POS> - C.MOV<1,POS>
                CASE OTHERWISE
                    C.BAL = V.BAL<1,POS-1>
            END CASE
        END
        O.DATA<1,1,I> = C.DATE
        O.DATA<1,2,I> = C.BAL / V$DIV

        CALL CDT(REGION.CODE,C.DATE,'+1W')

    NEXT I

    R.RECORD = HOLD.RECORD
    RETURN
*
***************************************************************************
*
    END

