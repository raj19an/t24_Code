*-----------------------------------------------------------------------------
* <Rating>75</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.SW.CCY.REVAL.NOFILE.BUILD(R.SW.BAL.REVAL)

* NOFILE routine attached to the STANDARD.SELECTION field R.SW.BAL.REVAL.
* This routine will do the following
*       Selects all swap balances record with INITIAL.XRATE condition sorted by MATURITY.DATE,ASSER.OR.LIAB
*       and by currency
*       Above select may be modified based on the selection criteris inputted.
*       calls das to achieve the above selection
*       Refines the Ids based on SHOW.IN.CCY.REVAL condition.
*       and stores the record details in R.SW.BAL.REVAL,Outgoing parameter.
*
* Modifications:
* -------------
* 07/06/07 - EN_10003396
*            I-Descriptor Cleanup
* 25/06/07 - BG_100014196
*            Enq SW.CCY.REVAL, launched afer COB, displays all details
*            but the Report SW.CCY.REVAL does not cotain any details
*
* 01/12/07 - BG_100016131
*            SW.CCY.REVAL report during COB shows "PL to Today" value
*            as zero
*
* 28/02/08 - BG_100017202
*            Incorrect argument passed when reading SWAP.ENT.TODAY record
*
* 25/03/08 - BG_100017827
*            Principal amount taken from multi value field PRINCIPAL of
*            SWAP.BALANCES is incorrect
*
* 27/04/11 - Defect-197842 / Task-199849
*            Flexi swap deals were captured in the SWAP CCY REVAL report,
*            even though system doesn't do revaluation of flexi deals.
*
* 19/09/11 - Defect 135079 / Task 266295
*            In the multibook environment, the SW.CCY.REVAL and SW.NPV.DIFF.CCY.REVAL
*			 reports gets generated for all book company records.
*
*----------------------------------------------------------------------

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.SWAP
    $INSERT I_F.SWAP.BALANCES
    $INSERT I_F.SPF
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_DAS.SWAP.BALANCES
    $INSERT I_DAS.SWAP
    GOSUB INITIALISATION
    GOSUB PROCESS

    RETURN

*-------------
INITIALISATION:
*-------------

    F.SWAP.BALANCES = ""
    FN.SWAP.BALANCES = 'F.SWAP.BALANCES'
    CALL OPF(FN.SWAP.BALANCES,F.SWAP.BALANCES)

    FN.SWAP = 'F.SWAP'
    F.SWAP = ''
    CALL OPF(FN.SWAP, F.SWAP)

    FN.SWAP.ENT.TODAY = 'F.SWAP.ENT.TODAY'
    F.SWAP.ENT.TODAY = ''
    CALL OPF(FN.SWAP.ENT.TODAY, F.SWAP.ENT.TODAY)

    ID.SW =''
    ID.SW.BAL.NEW = ''
    CURRENCY = ''
    SHOW.IN.CCY.REVAL = ''
    SW.BAL.NEW.LIST = ''
    ID.SW.BAL.NEW =''
    SW.POS = ''

    RETURN

*-------
PROCESS:
*-------

    LOCATE "CURRENCY" IN D.FIELDS<1> SETTING CCY.POS THEN
        CURRENCY = D.RANGE.AND.VALUE<CCY.POS>
    END
    GOSUB EXECUTE.DAS
    LOOP
        REMOVE ID.SW.BAL.NEW FROM SW.BAL.NEW.LIST SETTING SW.POS
    WHILE ID.SW.BAL.NEW:SW.POS
        GOSUB READ.SWAP.BALANCES
        BAL.CURRENCY = R.SWAP.BALANCES<SW.BAL.CURRENCY>
        INITIAL.XRATE = R.SWAP.BALANCES<SW.BAL.INITIAL.XRATE>
        PRINICIPAL = R.SWAP.BALANCES<SW.BAL.PRINCIPAL,1>    ;* Take the latest principal amount
        *
        * During COB, as SWAP ccy revaluation is over and report is taken after the job, values
        * should be modified as on previous day to get correct PL values for that day
        *
        IF R.SPF.SYSTEM<SPF.OP.MODE> EQ "B" THEN
            OUTS.PRIN.LCY = R.SWAP.BALANCES<SW.BAL.OLD.OUTS.PRIN.LCY> ;* get old outstanding principal lcy value
            Y.TODAY.PL = R.SWAP.BALANCES<SW.BAL.OUTS.PRIN.LCY> - OUTS.PRIN.LCY  ;* get today's pl value
            CCY.REVAL.PL = R.SWAP.BALANCES<SW.BAL.CCY.REVAL.PL> - Y.TODAY.PL    ;* get the pl amount as on previous day
        END ELSE
            CCY.REVAL.PL = R.SWAP.BALANCES<SW.BAL.CCY.REVAL.PL>
            OUTS.PRIN.LCY = R.SWAP.BALANCES<SW.BAL.OUTS.PRIN.LCY>
        END
        CONTRACT.ID = ID.SW.BAL.NEW['.',1,1]
        ASSET.OR.LIAB = ID.SW.BAL.NEW['.',2,1]
        R.SW.BAL.REVAL<-1> = ID.SW.BAL.NEW:"*":CONTRACT.ID:"*":ASSET.OR.LIAB:"*":BAL.CURRENCY:"*":INITIAL.XRATE:"*":PRINICIPAL:"*":CCY.REVAL.PL:"*":OUTS.PRIN.LCY

    REPEAT
    RETURN

*--------
READ.SWAP:
*--------

    READ R.SWAP FROM F.SWAP,ID.SW ELSE
        R.SWAP = ""
    END

    RETURN

*-----------------
READ.SWAP.BALANCES:
*-----------------

    READ R.SWAP.BALANCES FROM F.SWAP.BALANCES,ID.SW.BAL.NEW ELSE
        R.SWAP.BALANCES = ""
    END

    RETURN

*----------
EXECUTE.DAS:
*----------
* Selects swap balances record based on INITIAL.XRATE condition sorted BY MATURITY.DATE
* BY ASSET.OR.LIAB BY CURRENCY

    THE.ARGS = ''
    TABLE.SUFFIX = ''
    SW.BAL.LIST = dasSwapBalancesWithInitialXRateSortedByFlds

    IF CURRENCY AND NOT(RUNNING.UNDER.BATCH) THEN
        THE.ARGS<1> = CURRENCY
        SW.BAL.LIST = dasSwapBalancesWithInitialXRateAndCcySortedByFlds
    END
* The SWAP.BALANCES record is filtered by referring the SWAP record, since the
* SWAP.BALANCES record doesn't contains the audit fields.
    IF C$MULTI.BOOK THEN
        THE.ARGS = ''
        SW.BAL.LIST = ""
        R.SWAPBAL = ""
        SW.ID.TMP = ""
        SW.BAL.SUF = ""
        ER = ""
        THE.ARGS<1> = ID.COMPANY
        SW.LIST = dasSwapCoCodeCondition
        CALL DAS('SWAP',SW.LIST,THE.ARGS,TABLE.SUFFIX)
        LOOP
            REMOVE SW.ID FROM SW.LIST SETTING SW.POS
        WHILE SW.ID:SW.POS
            FOR J =1 TO 2
                IF J=1 THEN
                    SW.BAL.SUF = '.L'
                END ELSE
                    SW.BAL.SUF = '.A'
                END
                SW.ID.TMP = SW.ID:SW.BAL.SUF
                CALL F.READ (FN.SWAP.BALANCES,SW.ID.TMP,R.SWAPBAL,F.SWAP.BALANCES, ER)
                IF R.SWAPBAL<SW.BAL.INITIAL.XRATE> NE '' AND NOT(ER) THEN
                    SW.BAL.LIST<-1> = SW.ID.TMP
                END
            NEXT J
            SW.ID.TMP = ""
        REPEAT
    END ELSE
        CALL DAS('SWAP.BALANCES',SW.BAL.LIST,THE.ARGS,TABLE.SUFFIX)
    END


    ID.SW = ''
    SW.BAL.NEW.LIST = ''
    LOOP
        REMOVE ID.SW.BAL FROM SW.BAL.LIST SETTING SW.POS
    WHILE ID.SW.BAL:SW.POS
        GOSUB SHOW.IN.CCY.REVAL
        IF SHOW.IN.CCY.REVAL EQ 'YES' THEN
            SW.BAL.NEW.LIST<-1>= ID.SW.BAL
        END
    REPEAT
    RETURN

*--------------
SHOW.IN.CCY.REVAL:
*--------------
    SHOW.IN.CCY.REVAL = ''  ;* flag SHOW.IN.CCY.REVAL intialised
    ID.SW = ID.SW.BAL['.',1,1]
    GOSUB READ.SWAP

    BEGIN CASE
        CASE R.SWAP<SW.BALANCE.SHEET> <> 'OFF'
        CASE R.SWAP<SW.FLEX.PRIN.PAYMENT> = 'YES';* To check for flexi deals
        CASE R.SWAP<SW.CONTRACT.STATUS> = 'CUR'
            SHOW.IN.CCY.REVAL = 'YES'
        CASE R.SWAP<SW.CONTRACT.STATUS> EQ 'MAT' AND RUNNING.UNDER.BATCH
            CALL F.READ(FN.SWAP.ENT.TODAY, ID.SW, R.SWAP.ENT.TODAY, F.SWAP.ENT.TODAY, YERR)
            IF R.SWAP.ENT.TODAY THEN
                SHOW.IN.CCY.REVAL = 'YES'
            END
        CASE OTHERWISE
    END CASE
    RETURN

    END

