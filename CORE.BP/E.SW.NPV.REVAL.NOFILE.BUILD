*-----------------------------------------------------------------------------
* <Rating>-90</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.SW.NPV.REVAL.NOFILE.BUILD(R.SW.NPV)

* NOFILE routine attached to the STANDARD.SELECTION field R.SW.NPV.
* This routine will do the following
*       Select all Swap different currency contracts with REVALUATION.TYPE NE ‘’ AND
*       CONTRACT.STATUS NE ‘MAT’ sorted based on field BAL.NOTIONAL, AS.CURRENCY and MATURITY.DATE.
*       Above select may be modified based on the selection criteris inputted.
*       call das to achieve the above selection
*       Refines the Ids based on Generic swap condition and same currency condition
*       and stores the record details in R.SW.NPV,Outgoing parameter.
*
* Modifications:
* -------------
* 07/06/07 - EN_10003396
*            I-Descriptor Cleanup
* 25/06/07 - BG_100014196
*            Enq SW.NPV.REVAL, launched afer COB, displays NPV Amount under the column
*            P&L Today but the Report SW.NPV.REVAL does not cotain any details
*--------------------------------------------

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.SWAP
    $INSERT I_F.SWAP.BALANCES
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_DAS.SWAP


    GOSUB INITIALISATION
    GOSUB PROCESS

    RETURN

*-------------
INITIALISATION:
*-------------

    FN.SWAP = 'F.SWAP'
    F.SWAP = ''
    CALL OPF(FN.SWAP,F.SWAP)

    F$SWAP = ""
    CALL OPF("F.SWAP",F$SWAP)

    F$SWAP.BALANCES = ""
    CALL OPF("F.SWAP.BALANCES",F$SWAP.BALANCES)

    R$SWAP = ""
    R$SW.ASSET.BALANCES = ""
    R$SW.LIABILITY.BALANCES = ""

    GENERIC.SWAP = ''
    ID.SW =''
    ID.SW.NEW = ''
    CURRENCY = ''
    R.SW.NPV = ''
    CCY.POS = ''
    ID.OPERAND = ''
    CURRENCY = ''

    RETURN

*-------
PROCESS:
*-------

    LOCATE "CURRENCY" IN D.FIELDS<1> SETTING CCY.POS THEN
        CURRENCY = D.RANGE.AND.VALUE<CCY.POS>
        ID.OPERAND = D.LOGICAL.OPERANDS<CCY.POS>
    END
    GOSUB EXECUTE.DAS
    LOOP
        REMOVE ID.SW.NEW FROM SW.NEW.LIST SETTING SW.POS
    WHILE ID.SW.NEW:SW.POS
        SWAP.ID = ID.SW.NEW
        GOSUB READ.SWAP
        AS.CURRENCY = R.SWAP<SW.AS.CURRENCY>
        FWD.REVAL.AMOUNT = R.SWAP<SW.FWD.REVAL.AMOUNT>
        MATURITY.DATE = R.SWAP<SW.MATURITY.DATE>
        R.SW.NPV<-1> = ID.SW.NEW:"*":AS.CURRENCY:"*":FWD.REVAL.AMOUNT:"*":MATURITY.DATE
    REPEAT
    RETURN

*--------
READ.SWAP:
*--------

    READ R.SWAP FROM F.SWAP,SWAP.ID ELSE
        R.SWAP = ""
    END

    RETURN

*----------
EXECUTE.DAS:
*----------
* Query selects swap records with given RevaluationType and contract status condition 
* sorted by AS.CURRENCY,MATURITY.DATE and CONTRACT.NO'

    THE.ARGS = ''
    TABLE.SUFFIX = ''
    SW.LIST = dasSwapWithRevalTypeStatusSortedByFlds

    IF CURRENCY AND NOT(RUNNING.UNDER.BATCH)THEN
        THE.ARGS<1> = CURRENCY
        SW.LIST = dasSwapWithRevalTypeStatusCcySortedByFlds
    END

    CALL DAS('SWAP',SW.LIST,THE.ARGS,TABLE.SUFFIX)
    ID.SW = ''
    SW.NEW.LIST = ''
    LOOP
        REMOVE ID.SW FROM SW.LIST SETTING SW.POS
    WHILE ID.SW:SW.POS
        GOSUB IS.GENERIC.SWAP
        IF GENERIC.SWAP AND AS.CURRENCY EQ LB.CURRENCY THEN
            SW.NEW.LIST<-1>= ID.SW
        END
    REPEAT
    RETURN

*--------------
IS.GENERIC.SWAP:
*--------------

    C$SWAP.ID = ID.SW         ;* Swap contract id.
    ASST.BAL.ID = C$SWAP.ID:".A"        ;* Asset swap bal id.
    LIAB.BAL.ID = C$SWAP.ID:".L"        ;* Liab swap bal id.

     READ R$SWAP FROM F$SWAP,C$SWAP.ID ELSE
        R$SWAP = ""
     END
*Read swap balance asset and liability records.

    IF R$SWAP THEN
        READ R$SW.ASSET.BALANCES FROM F$SWAP.BALANCES, ASST.BAL.ID ELSE
            R$SW.ASSET.BALANCES = ""
        END
        READ R$SW.LIABILITY.BALANCES FROM F$SWAP.BALANCES, LIAB.BAL.ID ELSE
            R$SW.LIABILITY.BALANCES = ""
        END
    END

CHECK.GENERIC.SWAP:

* a generic swap is defined as no principal increases/decreases
* and no premium/discount

    AS.TYPES = R$SWAP<SW.AS.TYPE>
    AS.CURRENCY = R$SWAP<SW.AS.CURRENCY>
    AS.BAL.TYPES = R$SW.ASSET.BALANCES<SW.BAL.SCHEDULE.TYPE>
    LB.TYPES = R$SWAP<SW.LB.TYPE>
    LB.BAL.TYPES = R$SW.LIABILITY.BALANCES<SW.BAL.SCHEDULE.TYPE>
    LB.CURRENCY = R$SWAP<SW.LB.CURRENCY>


    TOKEN = 'PI'
    PI.EXISTS = (INDEX(AS.TYPES,TOKEN,1) OR INDEX(AS.BAL.TYPES,TOKEN,1) OR INDEX(LB.TYPES,TOKEN,1) OR INDEX(LB.BAL.TYPES,TOKEN,1))

    TOKEN = 'PD'
    PD.EXISTS = (INDEX(AS.TYPES,TOKEN,1) OR INDEX(AS.BAL.TYPES,TOKEN,1) OR INDEX(LB.TYPES,TOKEN,1) OR INDEX(LB.BAL.TYPES,TOKEN,1))

    TOKEN = 'PM'
    PM.EXISTS = (INDEX(AS.TYPES,TOKEN,1) OR INDEX(AS.BAL.TYPES,TOKEN,1) OR INDEX(LB.TYPES,TOKEN,1) OR INDEX(LB.BAL.TYPES,TOKEN,1))

    TOKEN = 'RV'
    RV.EXISTS = (INDEX(AS.TYPES,TOKEN,1) OR INDEX(AS.BAL.TYPES,TOKEN,1) OR INDEX(LB.TYPES,TOKEN,1) OR INDEX(LB.BAL.TYPES,TOKEN,1))

    TOKEN = 'RX'
    RX.EXISTS = (INDEX(AS.TYPES,TOKEN,1) OR INDEX(AS.BAL.TYPES,TOKEN,1) OR INDEX(LB.TYPES,TOKEN,1) OR INDEX(LB.BAL.TYPES,TOKEN,1))

    IF R$SWAP<SW.REVALUATION.TYPE> = "ZERO.CPN.RATE" THEN
        GENERIC.SWAP = NOT(PI.EXISTS OR PD.EXISTS OR PM.EXISTS OR RV.EXISTS)
    END
    IF R$SWAP<SW.REVALUATION.TYPE> = "WITH.RX" THEN
        GENERIC.SWAP = NOT(PM.EXISTS OR RV.EXISTS)
    END

    RETURN

END
