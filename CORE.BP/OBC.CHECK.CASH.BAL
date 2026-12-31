*-----------------------------------------------------------------------------
* <Rating>44</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE OBC.CHECK.CASH.BAL
*-----------------------------------------------------------------------------
    !** Simple SUBROUTINE template
* @author dgearing@temenos.com
* @stereotype subroutine
* @package infra.eb
*!
*-----------------------------------------------------------------------------
* Modification History:
*
* 03/12/07 - BG_100016133
*            The following VERSIONs no longer work ORDER.BY.CUST,CASH, ORDER.BY.CUST,PURCHASE,
*            ORDER.BY.CUST,SELL, ORDER.BY.CUST,SWITCH.
*
* 16/06/08 - GLOBUS_BG_100018770 cgraf@temenos.com
*            VNA as it is using GROSS.AMOUNT and not OBC$GROSS.AMOUNT defigned in COMMON
*
* 25/05/11 - Enhancement - 182581 / Task- 191536
*            Moving Balances to ECB from Account Balance Fields.
*
*-----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ORDER.BY.CUST.VARS.COMMON
    $INSERT I_ORDER.BY.CUST.COMMON
    $INSERT I_F.SEC.ACC.MASTER
    $INSERT I_F.SC.PARAMETER
    $INSERT I_F.ACCOUNT
    $INSERT I_F.ORDER.BY.CUST
    $INSERT I_AccountService_OnlineActualBalance
*-----------------------------------------------------------------------------
    GOSUB INITIALISE
    GOSUB PROCESS
    OBC$TOT.ACCOUNT.BAL = TOT.ACCOUNT.BAL
    OBC$CALL.FROM.RETAIN.SAM = CALL.FROM.RETAIN.SAM
    OBC$GROSS.AMOUNT = GROSS.AMOUNT

    RETURN
*-----------------------------------------------------------------------------
PROCESS:
* The user has selected to check the cash availability for this order
* therefore we need to find out how much cash the portfolio has and
* whether this will be enough to satisfy the order.

    ACCOUNT.NOS.LIST = R.SEC.ACC.MASTER<SC.SAM.ACCOUNT.NOS>
    TOT.ACCOUNT.BAL = 0
    USABLE.BALANCE = 0
    LOOP
        REMOVE ACC.NO FROM ACCOUNT.NOS.LIST SETTING MORE.ACCS
    WHILE ACC.NO:MORE.ACCS
        R.ACCOUNT = '' ; ETEXT = ''
        GOSUB GET.ONLINE.ACTUAL.BALANCE
        CALL F.READ(FN.ACCOUNT,ACC.NO,R.ACCOUNT,F.ACCOUNT,ETEXT)
        ACC.CCY = R.ACCOUNT<AC.CURRENCY>
        IF R.SC.PARAMETER<SC.PARAM.AC.ORDER.BAL> = 'FORWARD' THEN
            IF R.ACCOUNT<AC.VALUE.DATED.BAL> THEN
                FWD.COUNT = COUNT(R.ACCOUNT<AC.VALUE.DATED.BAL>,VM) + 1
                ACCT.BAL = R.ACCOUNT<AC.VALUE.DATED.BAL,FWD.COUNT>
            END ELSE
                ACCT.BAL =  onlineActualBal<Balance.onlineActualBal>
            END
        END ELSE
            ACCT.BAL =  onlineActualBal<Balance.onlineActualBal>
        END
        * Convert to exchange
        IF ACC.CCY = R.NEW(SC.ORD.CASH.AVAIL.REQD) THEN
            TOT.ACCOUNT.BAL = TOT.ACCOUNT.BAL + ACCT.BAL
        END
        IF R.NEW(SC.ORD.CASH.AVAIL.REQD) = 'YES' THEN
            * We want the total balance of cash held by the portfolio.
            * Convert to Settlement Currency (Note; cash availability check is
            * only carried out for purchases.
            IF ACC.CCY NE R.NEW(SC.ORD.SETTLE.CCY.CR) THEN
                IF R.NEW(SC.ORD.SETTLE.CCY.CR) THEN
                    AMT1 = ACCT.BAL
                    CCY1 = ACC.CCY
                    CCY2 = R.NEW(SC.ORD.SETTLE.CCY.CR)
                    GOSUB CALL.EXCHRATE
                    ACCT.BAL = AMT2
                END ELSE
                    ACCT.BAL = 0
                END
            END
            TOT.ACCOUNT.BAL = TOT.ACCOUNT.BAL + ACCT.BAL
        END
    REPEAT

    IF TOT.ACCOUNT.BAL LT 0 THEN
        TOT.ACCOUNT.BAL = 0
    END

* GB9500706 - When appropriate, reserve a certain cash amount determined
* by SC.ORD.CASH.PCENT.LIMIT, and then update the TOT.ACCOUNT.BAL.
    IF R.NEW(SC.ORD.CASH.PCENT.LIMIT) NE '' THEN
        USABLE.BALANCE = (VALUATION.AMT * R.NEW(SC.ORD.CASH.PCENT.LIMIT)) / 100
        TOT.ACCOUNT.BAL = TOT.ACCOUNT.BAL - USABLE.BALANCE
    END

    IF NOT(CALL.FROM.RETAIN.SAM) THEN
        IF TOT.ACCOUNT.BAL THEN
            IF R.NEW(SC.ORD.CASH.AVAIL.REQD) = 'YES' THEN
                CALL SC.FORMAT.CCY.AMT(R.NEW(SC.ORD.SETTLE.CCY.CR),TOT.ACCOUNT.BAL)
            END ELSE
                CALL SC.FORMAT.CCY.AMT(R.NEW(SC.ORD.CASH.AVAIL.REQD),TOT.ACCOUNT.BAL)
            END
        END

        * EN_10003311        R.NEW(SC.ORD.CASH.BALANCE)<1,YY,X> = TOT.ACCOUNT.BAL
        IF GROSS.AMOUNT GT TOT.ACCOUNT.BAL THEN
            GROSS.AMOUNT = TOT.ACCOUNT.BAL
        END
    END ELSE
        CALL.FROM.RETAIN.SAM = 0
    END

    RETURN
*-----------------------------------------------------------------------------
GET.ONLINE.ACTUAL.BALANCE:
*-------------------------
*get Online actual balance using service routine.
    accountKey = ACC.NO
    response.Details = ''
    onlineActualBal = ''
    CALL AccountService.getOnlineActualBalance(accountKey,onlineActualBal,response.Details)

    RETURN
*--------------------------------------------------------------------------------
CALL.EXCHRATE:
* Call EXCHRATE routine

    AMT2 = '' ; Y1 = '' ; EX.RATE = '' ; Y2 = '' ; Y3 = '' ; RT.CODE = ''
    CALL EXCHRATE(1,CCY1,AMT1,CCY2,AMT2,Y1,EX.RATE,Y2,Y3,RT.CODE)

    RETURN
*-----------------------------------------------------------------------------
INITIALISE:
* Do nothing here, everything should be done once and loaded into
* the named common i_order.by.cust.common. This is loaded in order.by.cust
* or am.sc.movement.load

    R.SEC.ACC.MASTER = OBC$R.SEC.ACC.MASTER
    CALL.FROM.RETAIN.SAM = OBC$CALL.FROM.RETAIN.SAM
    VALUATION.AMT = OBC$VALUATION.AMT
    GROSS.AMOUNT = OBC$GROSS.AMOUNT

    FN.ACCOUNT = 'F.ACCOUNT'
    F.ACCOUNT = ''
    CALL OPF(FN.ACCOUNT,F.ACCOUNT)

    RETURN
*-----------------------------------------------------------------------------
    END

