*-----------------------------------------------------------------------------
* <Rating>108</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.AM.ACCT.BAL(Y.ACCT.NO,Y.FROM.DATE,Y.TO.DATE,Y.TOT.AMT)
*-----------------------------------------------------------------------------
*MODIFICATION HISTORY:
**********************
*
* 23/05/11 - Enhancement - 182581 / Task- 191536
*            Moving Balances to ECB from Account Balance Fields.
*
* 10/0811 -  Enhancement -  211023 / Task 211287
*            Coding to do special processing for HVT accounts.
*-----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.COMPANY
    $INSERT I_F.USER
    $INSERT I_F.STMT.ENTRY
    $INSERT I_F.CATEGORY
    $INSERT I_F.ACCOUNT
    $INSERT I_F.DATES

    $INSERT I_F.DX.TRADE
    $INSERT I_F.DX.CONTRACT.MASTER
    $INSERT I_AccountService_OpenActualBalance

    GOSUB INTITIALISE
    GOSUB PROCESS
    RETURN

*----------------------------------------------------------------------------
*** <region name=INTITIALISE>
INTITIALISE:
************

    OPENING.BALANCE = 0 ; R.STMT.PRINTED = ''
    ALREADY.PROCESSED = '' ; HVT =''

    FN.ACCOUNT = 'F.ACCOUNT'
    F.ACCOUNT = ''
    CALL OPF(FN.ACCOUNT,F.ACCOUNT)

    FN.STMT.PRINTED = 'F.STMT.PRINTED'
    F.STMT.PRINTED = ''
    CALL OPF(FN.STMT.PRINTED,F.STMT.PRINTED)

    F.STMT.ENTRY = ''
    FN.STMT.ENTRY = 'F.STMT.ENTRY'
    CALL OPF(FN.STMT.ENTRY, F.STMT.ENTRY)

    FN.ACCT.ENT.FWD = 'F.ACCT.ENT.FWD'
    F.ACCT.ENT.FWD = ''
    CALL OPF(FN.ACCT.ENT.FWD,F.ACCT.ENT.FWD)

    FN.ACCT.ENT.TODAY = 'F.ACCT.ENT.TODAY'
    F.ACCT.ENT.TODAY = ''
    CALL OPF(FN.ACCT.ENT.TODAY,F.ACCT.ENT.TODAY)

    FN.ACCT.STMT.PRINT = 'F.ACCT.STMT.PRINT'
    F.ACCT.STMT.PRINT = ''
    CALL OPF(FN.ACCT.STMT.PRINT,F.ACCT.STMT.PRINT)

    FN.DX.TRADE = 'F.DX.TRADE'
    F.DX.TRADE = ''
    FN.DX.CON.MAST = 'F.DX.CONTRACT.MASTER'
    F.DX.CON.MAST = ''


    RETURN
*** </region>
*----------------------------------------------------------------------------
*** <region name=PROCESS>
PROCESS:
********

    THIS.ACCOUNT.NO = Y.ACCT.NO
    FROM.DATE = Y.FROM.DATE
    TO.DATE = Y.TO.DATE

    R.ACCOUNT = '' ; ACC.ERR = ''
    CALL F.READ(FN.ACCOUNT,THIS.ACCOUNT.NO,R.ACCOUNT,F.ACCOUNT,ACC.ERR)
    THIS.ACCOUNT.CCY = R.ACCOUNT<AC.CURRENCY>

    IF R.ACCOUNT<AC.HVT.FLAG> THEN
        HVT =1
    END

*get balance using service routine.
    accountKey = THIS.ACCOUNT.NO
    response.Details = ''
    openActualBal = ''
    CALL AccountService.getOpenActualBalance(accountKey, openActualBal, response.Details)

* To get the Previous day Closing Balance amount
    OPENING.BALANCE =  openActualBal<Balance.openActualBal>

    FORWARD.ENTRY.THIS = @FALSE
    TODAY.ENTRY.THIS = @FALSE
    GOSUB GET.LIST.OF.STMT.ID.LIVE.ENTRY
    GOSUB GET.LIST.OF.STMT.ID.TODAY.ENTRY
    GOSUB GET.LIST.OF.STMT.ID.FORWARD.ENTRY
    Y.TOT.AMT = OPENING.BALANCE
    RETURN

*** </region>
*----------------------------------------------------------------------------
*** <region name=GET.LIST.OF.STMT.ID.LIVE.ENTRY>
GET.LIST.OF.STMT.ID.LIVE.ENTRY:
******************************

    CALL F.READ(FN.ACCT.STMT.PRINT,THIS.ACCOUNT.NO,YR.ACCT.STMT,F.ACCT.STMT.PRINT,ER)
    YSTMT.DATES = FIELDS(YR.ACCT.STMT,"/",1,1)
    YCOUNT = DCOUNT(YSTMT.DATES,@FM)

    LOCATE FROM.DATE IN YSTMT.DATES<1> BY "AR" SETTING YPOS ELSE
        IF YPOS GT YCOUNT THEN
            YPOS = YCOUNT
        END
    END

    FOR I = YPOS TO YCOUNT
        YDATE.VALUE = YSTMT.DATES<I>
        THIS.STMT.PRINTED.ID = THIS.ACCOUNT.NO:'-':YDATE.VALUE
        ERR = ''
        YR.ENTRY.FILE = ''
        CALL F.READ(FN.STMT.PRINTED,THIS.STMT.PRINTED.ID,YR.ENTRY.FILE,F.STMT.PRINTED,ER)

        IF HVT THEN
            HVT.INFO<1> = THIS.ACCOUNT.NO
            HVT.INFO<2> = 'ENQUIRY-STMT.PRINTED'

            Y.HVT.FREQ = ''
            Y.HVT.ENTRIES = ''
            Y.HVT.POS = ''

            CALL AC.HVT.MERGE(HVT.INFO)
            AC.HVT.TRIGGER.LIST = RAISE(HVT.INFO<2>)
            Y.HVT.FREQ =  RAISE(RAISE(AC.HVT.TRIGGER.LIST<2,1>))
            Y.HVT.ENTRIES =  RAISE(RAISE(AC.HVT.TRIGGER.LIST<2,2>))

            LOCATE YDATE.VALUE IN Y.HVT.FREQ SETTING Y.HVT.POS THEN
                YR.ENTRY.FILE = Y.HVT.ENTRIES<Y.HVT.POS>
            END
        END

        IF NOT(ER) THEN
            GOSUB PROCESS.FOR.STMT.ENTRY
        END
        IF YDATE.VALUE GT TO.DATE THEN
            RETURN  ;* Finished
        END
    NEXT I

    RETURN

*** </region>
*----------------------------------------------------------------------------
*** <region name=GET.LIST.OF.STMT.ID.TODAY.ENTRY>
GET.LIST.OF.STMT.ID.TODAY.ENTRY:
********************************

    TODAY.ENTRY.THIS = @TRUE
    YR.ENTRY.FILE = ''

    ACCOUNT.NUMBER = THIS.ACCOUNT.NO
    ACCOUNT.NUMBER<2> = 2
    ACCOUNT.NUMBER<3> = ''

    CALL AC.GET.ACCT.ENT.TODAY.LWORKDAY(ACCOUNT.NUMBER, YR.ENTRY.FILE, ERR.MSG)

    IF YR.ENTRY.FILE THEN
        GOSUB PROCESS.FOR.STMT.ENTRY
    END
    TODAY.ENTRY.THIS = @FALSE
    RETURN

*** </region>
*----------------------------------------------------------------------------
*** <region name=GET.LIST.OF.STMT.ID.FORWARD.ENTRY>
GET.LIST.OF.STMT.ID.FORWARD.ENTRY:
**********************************
    FORWARD.ENTRY.THIS = @TRUE
    YR.ENTRY.FILE = ''
    CALL F.READ(FN.ACCT.ENT.FWD,THIS.ACCOUNT.NO,YR.ENTRY.FILE,F.ACCT.ENT.FWD,ERR)
    IF YR.ENTRY.FILE THEN
        GOSUB PROCESS.FOR.STMT.ENTRY
    END
    FORWARD.ENTRY.THIS = @FALSE
    RETURN

*** </region>
*----------------------------------------------------------------------------
*** <region name=PROCESS.FOR.STMT.ENTRY>
PROCESS.FOR.STMT.ENTRY:
***********************

    LOOP
        REMOVE YENTRY.ID FROM YR.ENTRY.FILE SETTING YCODE
    UNTIL YENTRY.ID = ''

        CALL F.READ(FN.STMT.ENTRY,YENTRY.ID,YR.STMT.ENTRY,F.STMT.ENTRY,ER)
        YDATE.VALUE = YR.STMT.ENTRY<AC.STE.VALUE.DATE>
        OUR.REF =  YR.STMT.ENTRY<AC.STE.TRANS.REFERENCE>
        IF OUR.REF[1,5] EQ 'DXTRA' THEN
            GOSUB DX.CALCULATION
        END
        IS.OPEN.ORDER = @FALSE
        GOSUB OPEN.ORDER.SEARCH

        IF (YR.STMT.ENTRY<AC.STE.VALUE.DATE> LE TO.DATE AND TODAY.ENTRY.THIS) OR (YR.STMT.ENTRY<AC.STE.VALUE.DATE> LE TO.DATE AND YR.STMT.ENTRY<AC.STE.VALUE.DATE> GE FROM.DATE) OR (YR.STMT.ENTRY<AC.STE.VALUE.DATE> LE TO.DATE AND FORWARD.ENTRY.THIS) THEN
            OUR.REF =  YR.STMT.ENTRY<AC.STE.TRANS.REFERENCE>
            LOCATE YENTRY.ID IN ALREADY.PROCESSED<1> SETTING POS ELSE

                IF IS.OPEN.ORDER THEN
                    * Ignore the OPEN ORDER amount. If the Order has executed but not traded also ignore... Coded by Sankar
                END ELSE
                    IF THIS.ACCOUNT.CCY EQ LCCY THEN
                        OPENING.BALANCE += YR.STMT.ENTRY<AC.STE.AMOUNT.LCY>
                    END ELSE
                        OPENING.BALANCE += YR.STMT.ENTRY<AC.STE.AMOUNT.FCY>
                    END
                END

            END
            ALREADY.PROCESSED<-1> = YENTRY.ID
        END

    REPEAT
    RETURN

*** </region>
*----------------------------------------------------------------------------
*** <region name=DX.CALCULATION>
DX.CALCULATION:
*****************

    CALL F.READ(FN.DX.TRADE,OUR.REF,R.DX.TRADE,F.DX.TRADE,DX.ERR)
    YR.STMT.ENTRY<AC.STE.VALUE.DATE> = R.DX.TRADE<DX.TRA.TRADE.DATE>
    RETURN
*** </region>
*----------------------------------------------------------------------------
*** <region name=OPEN.ORDER.SEARCH>
OPEN.ORDER.SEARCH:
*****************

    IF FORWARD.ENTRY.THIS THEN
        THIS.REF = OUR.REF[1,6]
        BEGIN CASE

            CASE THIS.REF = 'OPODSC'
                IS.OPEN.ORDER = @TRUE
            CASE THIS.REF = 'SCTRSC'
                THIS.NARRATIVE  = YR.STMT.ENTRY<AC.STE.NARRATIVE,1>
                IF THIS.NARRATIVE EQ 'SEC.OPEN.ORDER FORWARD ENTRY' THEN
                    IS.OPEN.ORDER = @TRUE
                END
            CASE 1
                IS.OPEN.ORDER = @FALSE
        END CASE
    END ELSE
        IS.OPEN.ORDER = @FALSE
        RETURN
    END
    RETURN

*** </region>
*fin
*
    END

