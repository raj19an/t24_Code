*-----------------------------------------------------------------------------
* <Rating>-116</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE GET.WORKING.AVAIL.BAL(AF.DATE,ACCOUNT,MAT R.ACCOUNT,VDATE.BAL.CHECK,BALANCE,acCashFlow)
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ACCOUNT
    $INSERT I_F.DATES
    $INSERT I_AccountService_AvailableBalanceDetails
    $INSERT I_AccountService_WorkingBalance
**************************************************************************************
* Inward Param
* ===========
* AF.DATE:            The Value/Exposure date of the transaction
* R.ACCOUNT:          Account record
* VDATE.BAL.CHECK     The VDATE.BAL.CHECK field from ACCOUNT.PARAMETER
*
* Outward Param
* =============
* BALANCE:            Returns either the Working Balance, or today's Available Balance
*                     or the Available Balance on Value/Exposure date of transaction
*
* This routine will return the balance that may be used for credit checking.
* If Credit Checking is using Available Balance,
*             - It will return the Available Balance on the value date of the transaction.
*             - If there is no Available balance on that date, then the previous available
*               balance, or the Open Available Balance if any or the Open.Actual.Balance
* If Credit Checking is using Working Balance
*             - If VDATE.BAL.CHECK is set and there is an Available Balance for today,then
*               return today's available balance, otherwise return the Working.Balance.
*
**************************************************************************************
* 15/05/06 - EN_10002924
*            Use core routine and set the flag ENT.TODAY.UPDATE in
*            in ACCOUNT.PARAMETER to get OPEN.ACTUAL.BAL and OPEN.CLEARED.BAL
*            to avoid the usage of OPEN balances fields in ACCOUNT application
*            and hence allow removal of ACCT.ENT.TODAY .
*
* 14/06/06 - EN_10002965
*            Modified to return the correct balance for the new types of
*            credit check.
*
* 17/07/06 - BG_100011658
*            Bug fixes and code improvements as a result of code review.
*
* 03/08/06 - BG_100011815
*            Changes done to include an additional arguement for holding account
*
* 23/08/06 - BG_100011892
*            Need to get balance based on the ACCOUNTING.STAGE field in DATES
*
* 21/06/07 - BG_100014333 - TTS0706373
*            Avaialbe balance of the account is required while reducing the online
*            limit in case of future dated entreis irrespective of the parameter setting
*            To identify this case, use the unused varriable VDATE.BAL.CHECK and if set,
*            hard code CREDIT.CHECK as ‘AVAIALBLE’ irrespective of the parameter setting
*
* 22/07/09 - EN_10004199
*            Add extra argument to GET.CREDIT.CHECK to identify if Limit is used
*            in locked amount check.
*
* 11/02/10 - Task 21555 // SAR-2009-04-21-0009
*            An option to set which movement that has not updated the Available Balance
*            should be included in the Locked amount checking.
*
* 30/05/11 - Task 213515 / Defect 213187
*            Performance problem: When a debit account involved in the FT transaction
*            is attached with several other account which belong to the same credit line
*            under the limit, system causes delay in processing the transaction.
*
* 20/05/11 - Enhancement - 182581 / Task- 191536
*            Moving Balances to ECB from Account Balance Fields.
*
* 06/06/11 - ENHANCEMENT 182577 - Task 191523
*    Moving Balances from ACCOUNT to ECB
*    Moving Cashflow Management Fields to ECB
*
************************************************************************************
    GOSUB INITIALISE
    GOSUB MAIN.PROCESS

    RETURN
*************************************************************************************
INITIALISE:

    BALANCE = 0
    AC.POS = 0
    IF AF.DATE = '' THEN
        AF.DATE = TODAY
    END

*  To check if Credit checking is against Available of Working Balance.
    AVAIL.CHECK = ""          ;* EN_10002965 S/E
    IF VDATE.BAL.CHECK THEN
        AVAIL.CHECK = 'AVAILABLE'
    END ELSE
        AVAIL.BAL.UPD = ""
        LOCK.INC.MVMT = ""
        CALL GET.CREDIT.CHECK(AVAIL.CHECK,'', MAT R.ACCOUNT, '',AVAIL.BAL.UPD,LOCK.INC.MVMT)
    END

*If cash flow fields not passed get the values using get routine
    IF acCashFlow EQ '' THEN
        CALL AccountService.getAvailableBalanceDetails(ACCOUNT,acCashFlow,RESPONSE)
    END
    RETURN
**************************************************************************************
MAIN.PROCESS:

* EN_10002965 S
* Modified to handle new types of credit check
    BEGIN CASE
        CASE AVAIL.CHECK = "AVAILABLE"
            * Get and return available balance
            GOSUB GET.AVAIL.BAL
            BALANCE = AVAIL.BALANCE
        CASE AVAIL.CHECK = "AVAILWORK"
            * Get available and working balance and return that which is least
            GOSUB GET.AVAIL.BAL
            GOSUB GET.WORKING.BAL
            IF AVAIL.BALANCE < WORKING.BALANCE THEN
                BALANCE = AVAIL.BALANCE
            END ELSE
                BALANCE = WORKING.BALANCE
            END
        CASE AVAIL.CHECK = "AVAILFWD"
            * Get available and forward balance and return that which is least
            GOSUB GET.AVAIL.BAL
            GOSUB GET.FORWARD.BAL
            IF AVAIL.BALANCE < FORWARD.BALANCE THEN
                BALANCE = AVAIL.BALANCE
            END ELSE
                BALANCE = FORWARD.BALANCE
            END
        CASE AVAIL.CHECK = "WORKING"
            * Get and return working balance
            GOSUB GET.WORKING.BAL
            BALANCE = WORKING.BALANCE
        CASE AVAIL.CHECK = "FORWARD"
            * Get forward balance
            GOSUB GET.FORWARD.BAL
            BALANCE = FORWARD.BALANCE
    END CASE
* EN_10002965 E

    IF BALANCE EQ '' THEN
        BALANCE = 0
    END

    RETURN
******************************************************************************************
GET.ACCOUNT.BALANCES:
********************

* Get OPEN.ACTUAL.BAL using the core routine
    IF R.DATES(EB.DAT.ACCOUNTING.STAGE) THEN
        BALANCE.DATE = R.DATES(EB.DAT.TODAY)
    END ELSE
        BALANCE.DATE = R.DATES(EB.DAT.LAST.WORKING.DAY)
    END
    YBALANCE = ""
    CR.MVMT = ""
    DR.MVMT = ""
    ERR = ""
    MATBUILD R.ACCT FROM R.ACCOUNT
    CALL EB.GET.ACCT.BALANCE(ACCOUNT,R.ACCT,"BOOKING",BALANCE.DATE,"",YBALANCE,CR.MVMT,DR.MVMT,ERR)

    RETURN
****************************************************************************************************

*-----------------------------------------------------------------------------
* EN_10002965 S
* Created new internal routines to get the available balance, working
* balance, forward balance and forward movements

*** <region name= GET.AVAIL.BAL>
GET.AVAIL.BAL:
*** <desc>Get available balance</desc>
    IF acCashFlow<AvailableBalanceDetails.availableDate> THEN
        LOCATE AF.DATE IN acCashFlow<AvailableBalanceDetails.availableDate> BY 'AL' SETTING AC.POS THEN
            AVAIL.BALANCE = acCashFlow<AvailableBalanceDetails.availableBal,AC.POS>
        END ELSE
            IF AC.POS GT 1 THEN
                AVAIL.BALANCE = acCashFlow<AvailableBalanceDetails.availableBal,AC.POS-1>
            END ELSE
                * Get opening balance
                GOSUB GET.OPEN.BAL
            END
        END
    END ELSE
        * Get opening balance
        GOSUB GET.OPEN.BAL
    END
    RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= GET.OPEN.BAL>
GET.OPEN.BAL:
*** <desc>Get opening balance</desc>

    IF acCashFlow<AvailableBalanceDetails.openAvailableBal> <> '' THEN
        AVAIL.BALANCE = acCashFlow<AvailableBalanceDetails.openAvailableBal>
    END ELSE
        GOSUB GET.ACCOUNT.BALANCES      ;* Call to EB.GET.ACCT.BALANCE is made conditional i.e. only if OPEN.AVAILABLE.BAL is null
        AVAIL.BALANCE = YBALANCE
    END

    RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= GET.WORKING.BAL>
GET.WORKING.BAL:
*** <desc>Get working balance</desc>
*get balance using service routine.
    accountKey = ACCOUNT ;  response.Details = '' ; workingBal = ''
    CALL  AccountService.getWorkingBalance(accountKey, workingBal, response.Details)

    WORKING.BALANCE = workingBal<Balance.workingBal>
*
*
* EN_10002965 S
* Removed value dated balance check code
* EN_10002965 E

    RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= GET.FORWARD.BAL>
GET.FORWARD.BAL:
*** <desc>Get forward balance</desc>

* Get working balance and forward movements and add them together to get
* the forward balance
    GOSUB GET.WORKING.BAL
    GOSUB GET.FORWARD.MVMTS
    FORWARD.BALANCE = WORKING.BALANCE + FORWARD.MVMTS

    RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= GET.FORWARD.MVMTS>
GET.FORWARD.MVMTS:
*** <desc>Get forward movements</desc>

* If any available dates are present, find today in the list and get the
* forward movements otherwise set forward movements to zero
    FORWARD.MVMTS = 0
    IF acCashFlow<AvailableBalanceDetails.availableDate> THEN
        LOCATE TODAY IN acCashFlow<AvailableBalanceDetails.availableDate> BY 'AL' SETTING TODAY.POS THEN
            FORWARD.MVMTS = acCashFlow<AvailableBalanceDetails.forwardMvmts,TODAY.POS>
        END
    END

    RETURN
*** </region>

* EN_10002965 E

    END

