*-----------------------------------------------------------------------------
* <Rating>87</Rating>
*-----------------------------------------------------------------------------
* Version 3 29/09/00  GLOBUS Release No. G11.0.00 29/06/00
*
    SUBROUTINE SA.START.OF.YEAR.BAL(ACCOUNT.ID)
*
*------------------------------------------------------------------------
*
* End of day job run at the START of the year, to move the open cleared
* balance to the start of year balance field in the account record.
* Runs as the first 'financial' job during start of day.
*
* 09/05/91 - GB9100105
*            New program
*
* 28/04/03 - EN_10001725 - Multithreading
*            This routine is modfied to be the record routine of the m/t
*            job "SA.START.OF.YEAR.BAL". The init and select section have
*            moved to the .LOAD and .SELECT routines resp. The routine
*            accepts an argument(record Id to be processed.)
*
* 15/05/06 - EN_10002924
*            Use core routine and set the flag ENT.TODAY.UPDATE in
*            in ACCOUNT.PARAMETER to get OPEN.ACTUAL.BAL and OPEN.CLEARED.BAL
*            to avoid the usage of OPEN balances fields in ACCOUNT application
*            and hence allow removal of ACCT.ENT.TODAY .
*
* 19/05/11 - Enhancement - 182581 / Task- 191536
*            Moving Balances to ECB from Account Balance Fields.
*
*------------------------------------------------------------------------
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ACCOUNT
    $INSERT I_F.ACCOUNT.PARAMETER
    $INSERT I_SA.START.OF.YEAR.BAL.COMMON
    $INSERT I_AccountService_OpenClearedBalance
    $INSERT I_AccountService_OnlineClearedBalance
*
* Get balances as per the flag
    ENT.TODAY.UPD = 0
    IF R.ACCOUNT.PARAMETER<AC.PAR.ENT.TODAY.UPDATE>[1,1] NE "N" THEN
        ENT.TODAY.UPD = 1
    END
*
* Move the open (cleared) balance) - the balance as at the start of day
* and start of year - to the start of year balance field.
*
    READU R.ACCOUNT FROM F.ACCOUNT, ACCOUNT.ID ELSE
    TEXT = "CANNOT READ ACCOUNT RECORD &": @FM: ACCOUNT.ID
    GOTO PROGRAM.ABORT
    END
* Assign OPEN.CLEARED to ONLINE.CLEARED if flag is not set
    accountKey = ACCOUNT.ID
    response.Details = ''

    IF ENT.TODAY.UPD THEN
        openClearedBal = ''
        CALL  AccountService.getOpenClearedBalance(accountKey, openClearedBal, response)
        R.ACCOUNT<AC.START.YEAR.BAL> = openClearedBal<Balance.openClearedBal>
    END ELSE
        onlineClearedBal = ''
        CALL  AccountService.getOnlineClearedBalance(accountKey, onlineClearedBal, response)
        R.ACCOUNT<AC.START.YEAR.BAL> = onlineClearedBal<Balance.onlineClearedBal>
    END
*
    WRITE R.ACCOUNT TO F.ACCOUNT, ACCOUNT.ID
*
    RETURN
*
*------------------------------------------------------------------------

*
PROGRAM.ABORT:
*
    CALL FATAL.ERROR("SA.START.OF.YEAR.BAL")
*
*------------------------------------------------------------------------

    END

