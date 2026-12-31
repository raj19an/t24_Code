*-----------------------------------------------------------------------------
* <Rating>123</Rating>
*-----------------------------------------------------------------------------
* Version 6 12/02/01  GLOBUS Release No. G11.2.00 28/03/01
*
    SUBROUTINE AC.BUILD.DEFAULT.ACCT.CL(ACCOUNT.ID, R.ACCOUNT, SETTLE.ACCT.CLOSE)
*
************************************************************************
* Description:                                                         *
* ============                                                         *
* Account Closure                                                      *
*                                                                      *
* This subroutine is called to build the default ACCOUNT.CLOSURE record*
*                                                                      *
*                                                                      *
************************************************************************
* Modification Log:                                                    *
* =================                                                    *
*                                                                      *
* 09/04/98 - GB9800251                                                 *
*            Initial version                                           *
*                                                                      *
* 30/07/98 - GB9800828                                                 *
*            Hush select command                                       *
*                                                                      *
*24/06/99 - GB9900833
*          Move the End before call to CALC.CHARGES so that it is called
*     for foreign currency accounts too
*                                                                      *
* 10/01/00 - GB0000029                                                 *
*            Set CHARGEABLE.AMT to null if zero to prevent             *
*            EOD.ACCOUNTING failing                                    *
*                                                                      *
* 04/12/00 - GB0003034
*            Changes has been done so that charges on Account closure
*            are properly accounted.
*
* 23/01/01 - GB0003223
*            Bank cards in Foreign currency made to display.
*
* 15/05/06 - EN_10002924
*            Use core routine and set the flag ENT.TODAY.UPDATE in
*            in ACCOUNT.PARAMETER to get OPEN.ACTUAL.BAL and OPEN.CLEARED.BAL
*            to avoid the usage of OPEN balances fields in ACCOUNT application
*            and hence allow removal of ACCT.ENT.TODAY .
*
* 21/02/07 - EN_10003187
*            DAS - Retail Application changes
*
* 30/11/07 - CI_10052695
*            BANK.CARD information not displayed in ACCOUNT.CLOSURE record,
*            for  an account for which the customer is issued with card.
*
* 26/03/08 - CI_10054401
*            Online closure with closure charges doesnt work when interest
*            liquidation acct is given. So need to recalculate TOTAL.ACC.AMT
*            irrespective of liq acct, for closure related charges and tax.
*
* 13/06/08 - CI_10056063
*            Uninitialised variable during field level validation of
*            account.closure record.
*
* 22/07/08 - CI_10056881
*            missing end in rub if for cheques, get rid of display, don't
*            calculate interest and charges for internal account
*
* 10/01/10 - Task 100108 // DEFECT 99952
*            Calculate TOTAL.ACC.AMT by considering single and multiple interest and charge liquidation set up
*            in account record to avoid "BALANCE NOT ZERO" error during authorisation of online ACCOUNT.CLOSURE.
*
* 25/05/11 - Enhancement - 182581 / Task- 191536
*            Moving Balances to ECB from Account Balance Fields.
************************************************************************

* Inserts to go here

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ACCOUNT
    $INSERT I_F.ACCOUNT.CLOSURE
    $INSERT I_F.ACCT.AVAILABILITY
    $INSERT I_F.CARD.ISSUE
    $INSERT I_F.CHEQUE.REGISTER
    $INSERT I_F.GROUP.CAPITALISATION
    $INSERT I_F.ACCOUNT.PARAMETER
    $INSERT I_F.DATES
    $INSERT I_DAS.CHEQUE.TYPE ;* EN_10003187 S/E
    $INSERT I_AccountService_OnlineActualBalance
    $INSERT I_AccountService_OnlineClearedBalance
    $INSERT I_AccountService_OpenClearedBalance
*************************************************************************
*
    GOSUB INITIALISE
* If the date is less than today then cycle it forward.
    IF R.NEW(AC.ACL.CAPITAL.DATE) < TODAY THEN
        R.NEW(AC.ACL.CAPITAL.DATE) = TODAY
    END
***Get balances***
*---
    GOSUB GET.OPEN.ACTUAL.BAL
    R.NEW(AC.ACL.OPEN.ACTUAL.BAL) = YOPEN.ACTUAL.BAL
*---
    IF ENT.TODAY.UPD THEN
        GOSUB GET.OPEN.CLEARED.BAL
        R.NEW(AC.ACL.OPEN.CLEARED.BAL) = openClearedBal<Balance.openClearedBal>
    END ELSE
        GOSUB GET.ONLINE.CLEARED.BAL
        R.NEW(AC.ACL.OPEN.CLEARED.BAL) = onlineClearedBal<Balance.onlineClearedBal>
    END
*---
    GOSUB GET.ONLINE.ACTUAL.BAL
    R.NEW(AC.ACL.ONLINE.ACTUAL.BAL) = onlineActualBal<Balance.onlineActualBal>
    GOSUB GET.ONLINE.CLEARED.BAL
    R.NEW(AC.ACL.ONLINE.CLEARED.BAL) = onlineClearedBal<Balance.onlineClearedBal>
*---
    IF onlineActualBal<Balance.onlineActualBal> NE onlineClearedBal<Balance.onlineClearedBal> THEN
        R.NEW(AC.ACL.UNCLEARED.ENTRIES) = "YES"   ;* Entries fwd exposure
    END ELSE
        R.NEW(AC.ACL.UNCLEARED.ENTRIES) = "NO"
    END
********
* ReadV takes 2nd value as 1st value =next thus record may exist
* without current standing orders.
*
    READ R.STO.ACCOUNT.LIST FROM F.STO.ACCOUNT.LIST, ACCOUNT.ID ELSE
        R.STO.ACCOUNT.LIST = ''
    END
*
    IF R.STO.ACCOUNT.LIST<2> THEN
        R.NEW(AC.ACL.STANDING.ORDERS) = "YES"     ;* Standing orders set up
    END ELSE
        R.NEW(AC.ACL.STANDING.ORDERS) = "NO"
    END

    R.NEW(AC.ACL.ACCT.LIQU.CURRENCY) = R.ACCOUNT<AC.INTEREST.CCY>
    R.NEW(AC.ACL.CURRENCY) = R.ACCOUNT<AC.CURRENCY>
*
** Determine if there are any outstanding cheques or cards (only if
** cheque ad card control is installed).
*
    Y.CHEQUES.OS = "NO" ; Y.BANK.CARDS = "NO"
* GB9800828
    IF NOT(RUNNING.UNDER.BATCH) THEN    ;* GB0003223 S/E
        CHEQUE.TYPE.LIST = ''
        * EN_10003187 S
        THE.LIST = 'ALL.IDS'
        CALL DAS("CHEQUE.TYPE",THE.LIST,'','')
        CHEQUE.TYPE.LIST = THE.LIST
        * EN_10003187 E
        LOOP
            REMOVE CHEQUE.TYPE FROM CHEQUE.TYPE.LIST SETTING CHQ.MARK
        WHILE CHEQUE.TYPE:CHQ.MARK
            R.REGISTER = ''
            CHEQUE.TYPE.ID = CHEQUE.TYPE:'.':ACCOUNT.ID
            CALL F.READ(FN.CHEQUE.REGISTER, CHEQUE.TYPE.ID, R.REGISTER, F.CHEQUE.REGISTER, ER)
            IF R.REGISTER<CHEQUE.REG.NO.HELD> > 0 THEN
                Y.CHEQUES.OS = 'YES'
            END
        REPEAT
        *
        CARD.ISSUE.ACCOUNT = ''
        CALL F.READ(FN.CARD.ISSUE.ACCOUNT, ACCOUNT.ID, CARD.ISSUE.ACCOUNT, F.CARD.ISSUE.ACCOUNT, ER)
        IF CARD.ISSUE.ACCOUNT THEN
            Y.BANK.CARDS=''
            LOOP
                REMOVE CARD.ISSUE.ID FROM CARD.ISSUE.ACCOUNT SETTING REMOVE$
                CARD.ISSUE = ''
                CALL F.READ(FN.CARD.ISSUE, CARD.ISSUE.ID, CARD.ISSUE, F.CARD.ISSUE, ER)
                IF CARD.ISSUE AND CARD.ISSUE<CARD.IS.EXPIRY.DATE> GT R.NEW(AC.ACL.CAPITAL.DATE) THEN
                    IF CARD.ISSUE<CARD.IS.CANCELLATION.DATE>='' OR CARD.ISSUE<CARD.IS.CANCELLATION.DATE> GT R.NEW(AC.ACL.CAPITAL.DATE) THEN
                        Y.BANK.CARDS<1,-1>=FIELD(CARD.ISSUE.ID,'.',1):' ':FIELD(CARD.ISSUE.ID,'.',2)
                    END
                END
            WHILE REMOVE$ DO
            REPEAT
            IF Y.BANK.CARDS='' THEN
                Y.BANK.CARDS='NO'
            END     ;* end statement missing from version 9.2
        END ELSE
            Y.BANK.CARDS='Y'
        END
    END   ;*GB9900833
*
    R.NEW(AC.ACL.CHEQUES.OS) = Y.CHEQUES.OS
    R.NEW(AC.ACL.BANK.CARDS) = Y.BANK.CARDS
*
* Now calculate the charges for closing the account today
*
    YCAP.DATE = R.NEW(AC.ACL.CAPITAL.DATE)
    GOSUB CALC.CHARGES
*
*
    IF NOT(R.NEW(AC.ACL.CLO.CHARGE.POSTED)) THEN
        R.NEW(AC.ACL.CLO.CHARGE.POSTED) = "NO"    ;* Default to NO
    END
*
    IF NOT(R.NEW(AC.ACL.CAP.INTEREST)) THEN
        R.NEW(AC.ACL.CAP.INTEREST) = "YES"        ;* Default to YES
    END
*
* Determine whether a settlement account is needed or not
*
    CAP.GRP = R.ACCOUNT<AC.CONDITION.GROUP>
    SETTLE.ACCT.CLOSE = ""
    READ.FAIL = ""
    IF CAP.GRP THEN
        CALL F.READV(FN.GROUP.CAPITALISATION, CAP.GRP,SETTLE.ACCT.CLOSE,IC.GCP.SETTLE.ACCT.CLOSE,F.GROUP.CAPITALISATION,READ.FAIL)
        IF READ.FAIL THEN
            TEXT = "CANNOT OPEN GROUP.CAPITALISATION FILE"
            GOTO PROGRAM.ABORT
        END
    END

    RETURN

*************************************************************************
INITIALISE:
*==========
*
    F.STO.ACCOUNT.LIST = ''
    FN.STO.ACCOUNT.LIST = 'F.STO.ACCOUNT.LIST'
    CALL OPF(FN.STO.ACCOUNT.LIST, F.STO.ACCOUNT.LIST)
*
    F.CHEQUE.TYPE = ''
    FN.CHEQUE.TYPE = 'F.CHEQUE.TYPE'
    CALL OPF(FN.CHEQUE.TYPE, F.CHEQUE.TYPE)
*
    F.CHEQUE.REGISTER = ''
    FN.CHEQUE.REGISTER = 'F.CHEQUE.REGISTER'
    CALL OPF(FN.CHEQUE.REGISTER, F.CHEQUE.REGISTER)
*
    F.CARD.ISSUE.ACCOUNT = ''
    FN.CARD.ISSUE.ACCOUNT = 'F.CARD.ISSUE.ACCOUNT'
    CALL OPF(FN.CARD.ISSUE.ACCOUNT, F.CARD.ISSUE.ACCOUNT)
*
    F.CARD.ISSUE = ''
    FN.CARD.ISSUE = 'F.CARD.ISSUE'
    CALL OPF(FN.CARD.ISSUE, F.CARD.ISSUE)
*
    F.GROUP.CAPITALISATION = ''
    FN.GROUP.CAPITALISATION = 'F.GROUP.CAPITALISATION'
    CALL OPF(FN.GROUP.CAPITALISATION, F.GROUP.CAPITALISATION)
*
* Get balances as per the flag
    ENT.TODAY.UPD = 0
    IF R.ACCOUNT.PARAMETER<AC.PAR.ENT.TODAY.UPDATE>[1,1] NE "N" THEN
        ENT.TODAY.UPD = 1
    END

    YR.MULTI.STMT  = ''       ;*Array variable to hold interest,charge and tax type wise

*
    RETURN
**************************************************************************************************
GET.OPEN.ACTUAL.BAL:
********************
* Get OPEN.ACTUAL.BAL using the core routine
    BALANCE.DATE = R.DATES(EB.DAT.LAST.WORKING.DAY)
    YOPEN.ACTUAL.BAL = ""
    CR.MVMT = ""
    DR.MVMT = ""
    ERR = ""
    CALL EB.GET.ACCT.BALANCE(ACCOUNT.ID,R.ACCOUNT,"BOOKING",BALANCE.DATE,"",YOPEN.ACTUAL.BAL,CR.MVMT,DR.MVMT,ERR)

    RETURN
******************************************************************************************************
GET.OPEN.CLEARED.BAL:
*===================
* Get OPEN.CLEARED.BAL using the service routine
    accountKey = ACCOUNT.ID
    response.Details = ''
    openClearedBal = ''
    CALL  AccountService.getOpenClearedBalance(accountKey, openClearedBal, response.Details)

    RETURN
******************************************************************************************************
GET.ONLINE.CLEARED.BAL:
*======================
* Get ONLINE.CLEARED.BAL using the service routine
    accountKey = ACCOUNT.ID
    response.Details = ''
    onlineClearedBal = ''
    CALL  AccountService.getOnlineClearedBalance(accountKey, onlineClearedBal,response.Details)

    RETURN
*******************************************************************************************************
GET.ONLINE.ACTUAL.BAL:
*=====================
* Get ONLINE.ACTUAL.BAL using the service routine
    accountKey = ACCOUNT.ID
    response.Details = ''
    onlineActualBal = ''
    CALL AccountService.getOnlineActualBalance(accountKey,onlineActualBal,response.Details)

    RETURN
*******************************************************************************************************
CALC.CHARGES:
*============
*
* Set up arguments for the call to AC.CALC.INT.CHARGES.
*
    ACCOUNT.NO = ID.NEW
    CR.INT = 0
    DR.INT = 0
    TOTAL.CHG = 0
    TOTAL.TAX = 0
    CHARGES.DUE = 0
    TOTAL.PREMIUM.AMT = 0
    TOTAL.PENDING.DR = 0
    TOTAL.PENDING.CHG = 0
    TOTAL.PENDING.TAX = 0
    CHARGEABLE.AMT = 0
*
    IF NUM(ACCOUNT.NO) THEN   ;* Customer accounts only
        CALL AC.CALC.INT.CHARGES(ACCOUNT.NO, YCAP.DATE, CR.INT, DR.INT, TOTAL.CHG, TOTAL.TAX, CHARGES.DUE, TOTAL.PREMIUM.AMT, TOTAL.PENDING.DR, TOTAL.PENDING.CHG, TOTAL.PENDING.TAX)
    END

*Retrieve the individual interest,tax and charge data
    YR.MULTI.STMT<1> = "CR1":@VM:"CR2":@VM:"DR1":@VM:"DR2":@VM:"CHG"
    YR.MULTI.STMT<2> = CR.INT<2>:@VM:CR.INT<3>:@VM:DR.INT<2>:@VM:DR.INT<3>:@VM:"0"        ;*Interest

    YR.MULTI.STMT<3> = TOTAL.CHG<2>:@VM:TOTAL.CHG<3>:@VM:TOTAL.CHG<4>:@VM:TOTAL.CHG<5>:@VM:TOTAL.CHG<6>       ;*Charge
    YR.MULTI.STMT<4> = TOTAL.TAX<2>:@VM:TOTAL.TAX<3>:@VM:TOTAL.TAX<4>:@VM:TOTAL.TAX<5>:@VM:TOTAL.TAX<6>       ;*Tax

*Reassign the interest,charge and tax amounts to correct positions
    CR.INT = CR.INT<1>
    DR.INT = DR.INT<1>
    TOTAL.CHG = TOTAL.CHG<1>
    TOTAL.TAX = TOTAL.TAX<1>

*
* Now copy into record
*
    R.NEW(AC.ACL.TOTAL.CR.INTEREST) = CR.INT
    R.NEW(AC.ACL.TOTAL.DR.INTEREST) = DR.INT
    R.NEW(AC.ACL.TOTAL.CHARGES) = TOTAL.CHG
    R.NEW(AC.ACL.TOTAL.TAX) = TOTAL.TAX
    R.NEW(AC.ACL.CC.CHGS.OS) = CHARGES.DUE
    R.NEW(AC.ACL.TOTAL.PREMIUM.AMT) = TOTAL.PREMIUM.AMT
    R.NEW(AC.ACL.TOTAL.PENDING.DR) = TOTAL.PENDING.DR
    R.NEW(AC.ACL.TOTAL.PENDING.CHG) = TOTAL.PENDING.CHG
    R.NEW(AC.ACL.TOTAL.PENDING.TAX) = TOTAL.PENDING.TAX
*
* Check how much balance is available on account
*
    ONLINE.BAL = R.NEW(AC.ACL.ONLINE.ACTUAL.BAL)
    AVAIL.BAL = 0   ;* GB00003034S/E
    CALL F.READ('F.ACCT.AVAILABILITY',ID.NEW,AA.REC,F.ACCT.AVAILABILITY,ER)
    IF NOT(ER) THEN
        LOCATE TODAY IN AA.REC<AC.AVA.VALUE.DATE,1> BY "DR" SETTING POS THEN
            NULL
        END
        AVAIL.BAL = AA.REC<AC.AVA.AVAILABLE.AMT,POS>
    END
    CHARGEABLE.AMT = ONLINE.BAL - AVAIL.BAL

* GB0003034
* Changes for PIF GB0000029 is removed. That change has been taken
* care by SUBROUTINE EOD.CLOSING.CHARGES

    R.NEW(AC.ACL.CHARGEABLE.AMT) = CHARGEABLE.AMT
*
    GOSUB CALC.TOTAL.ACC.AMT
*
*
    RETURN
*
*************************************************************************
CALC.TOTAL.ACC.AMT:
*==================
*
* Calculate TOTAL.ACC.AMT
*
    R.NEW(AC.ACL.TOTAL.ACC.AMT) = R.NEW(AC.ACL.ONLINE.ACTUAL.BAL)
    TOTAL.ACC.AMT = R.NEW(AC.ACL.TOTAL.ACC.AMT)

    CALL GET.ACCT.CLOSURE.TOTAL.ACC.AMT(ID.NEW,YR.MULTI.STMT,R.ACCOUNT,TOTAL.ACC.AMT)

    R.NEW(AC.ACL.TOTAL.ACC.AMT) = TOTAL.ACC.AMT

*By default all the below should be taken from main account nothing but the closure account.

    R.NEW(AC.ACL.TOTAL.ACC.AMT) += R.NEW(AC.ACL.TOTAL.PREMIUM.AMT)
    R.NEW(AC.ACL.TOTAL.ACC.AMT) -= R.NEW(AC.ACL.CLO.CHARGE.AMT)+0
    R.NEW(AC.ACL.TOTAL.ACC.AMT) -= R.NEW(AC.ACL.CLO.CH.TAX.AMT)+0
*
    RETURN
*
*************************************************************************
PROGRAM.ABORT:
*=============
*
    CALL FATAL.ERROR("AC.BUILD.DEFAULT.ACCT.CL")
*
    RETURN
*
*************************************************************************
    END

