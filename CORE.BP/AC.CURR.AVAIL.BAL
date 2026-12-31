    SUBROUTINE AC.CURR.AVAIL.BAL(BALANCE,IN.DATA)
*-----------------------------------------------------------------------------
* <Rating>-12</Rating>
*************************************************************************
* Note:
* 15/05/06 - EN_10002924
*            Use core routine and set the flag ENT.TODAY.UPDATE in
*            in ACCOUNT.PARAMETER to get OPEN.ACTUAL.BAL and OPEN.CLEARED.BAL
*            to avoid the usage of OPEN balances fields in ACCOUNT application
*            and hence allow removal of ACCT.ENT.TODAY .
********************************************************************************
* Modification History:
* --------------------
* 08/11/06 - CI_10045362
*            New routine. This routine is called from AC.GET.AVAILABLE.AMOUNT, E.AC.CURR.AVAIL.BAL
*            to get the available balance. Moved this code from E.AC.CURR.AVAIL.BAL routine
*
* 01/12/06 - CI_10045823
*            Using RETURN statement for return the control from sub routine.
*
* 05/01/07 - BG_100012704
*            Invalid or uninitialised variable.
*
* 06/06/11 - ENHANCEMENT 182577 / Task 191523
*		     Moving Balances from ACCOUNT to ECB
*    		 Moving Cashflow Management Fields to ECB
*
********************************************************************************
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.DATES
    $INSERT I_F.ACCOUNT
    $INSERT I_AccountService_AvailableBalanceDetails

* Open Files
    FN.DATES = 'F.DATES'
    F.DATES = ''
    CALL OPF(FN.DATES, F.DATES)
*
    ACC.NO = IN.DATA<2>
    IN.DATA = IN.DATA<1>
    BALANCE = 0
    AC.POS = 0
    BEGIN CASE
        CASE IN.DATA = ''
            CHECK.DATE = TODAY
        CASE IN.DATA EQ 'SYSTEM'
            AC.COMP = @RECORD<AC.CO.CODE>
            READ DATES.REC FROM F.DATES, AC.COMP ELSE
                DATES.REC = ''
            END
            IF DATES.REC THEN
                CHECK.DATE = DATES.REC<EB.DAT.TODAY>
            END ELSE
                CHECK.DATE = TODAY
            END
        CASE OTHERWISE
            CHECK.DATE = IN.DATA
    END CASE
* Get balances
    GOSUB GET.ACCOUNT.BALANCES
    YOPEN.ACTUAL.BAL = YBALANCE
*
* ACCOUNT SERVICE FOR CASH POOL
    AC.AVAIL.BAL.DET=''
    CALL AccountService.getAvailableBalanceDetails(ACC.NO,AC.AVAIL.BAL.DET,RESPONSE)

    IF AC.AVAIL.BAL.DET<AvailableBalanceDetails.availableDate> THEN
        LOCATE CHECK.DATE IN AC.AVAIL.BAL.DET<AvailableBalanceDetails.availableDate> BY 'AL' SETTING AC.POS THEN
            BALANCE = AC.AVAIL.BAL.DET<AvailableBalanceDetails.availableBal,AC.POS>
        END ELSE
            IF AC.POS GT 1 THEN
                BALANCE = AC.AVAIL.BAL.DET<AvailableBalanceDetails.availableBal,AC.POS-1>
            END ELSE
                BALANCE = AC.AVAIL.BAL.DET<AvailableBalanceDetails.openAvailableBal>
            END
        END
    END ELSE
        IF AC.AVAIL.BAL.DET<AvailableBalanceDetails.openAvailableBal> <> '' THEN
            BALANCE = AC.AVAIL.BAL.DET<AvailableBalanceDetails.openAvailableBal>
        END ELSE
            BALANCE = YOPEN.ACTUAL.BAL
        END
    END

    RETURN
**************************************************************************************************
GET.ACCOUNT.BALANCES:
********************
* Get OPEN.ACTUAL.BAL using the core routine
    BALANCE.DATE = R.DATES(EB.DAT.LAST.WORKING.DAY)
    YBALANCE = ""
    CR.MVMT = ""
    DR.MVMT = ""
    ERR = ""
    CALL EB.GET.ACCT.BALANCE(ACC.NO,@RECORD,"BOOKING",BALANCE.DATE,"",YBALANCE,CR.MVMT,DR.MVMT,ERR)
    RETURN
****************************************************************************************************
    END

