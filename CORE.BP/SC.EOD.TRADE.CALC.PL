* Version 6 12/06/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>-47</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE SC.EOD.TRADE.CALC.PL(SEC.TRADES.TODAY.ID)
**********************************************************************
* This subroutine has been written to be run at end of day to update
* the file SC.SEC.ACC.PL with details of Realized and Unrealized Proft
* and loss that have occured in this working day.
*
**********************************************************************
* 10/10/2002 - GLOBUS_EN_10001404
*              Routine separated from SC.EOD.CALC.PL as part of MT.
*              This routines processes all Trade transaction details
*              and updates the SC.SEC.ACC.PL of every SAM involved.
*
* 08/08/03 - CI_10011598
*            Program included for cross compilation purpose
*            I_SC.EOD.CALC.PL.COMMON has undergone change.
*
* 31/07/06 - GLOBUS_BG_100011793
*            Change to incorporate SC.EOD.TFR.CALC.PL, now selects
*            sec.trades.today, does filtering here
*
* 23/03/07 - GLOBUS_EN_10003286
*            Dead locks in SC.EOD.TRADE.CALC.PL
*
* 23/10/07 - GLOBUS_BG_100015537 cgraf@temenos.com
*            FNAME needs to be set before call to EXCEPTION.LOG
*
**********************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.USER
    $INSERT I_F.SEC.TRADE
    $INSERT I_F.SECURITY.TRANSFER
    $INSERT I_SC.EOD.CALC.PL.COMMON
*********************************************************************

    COMPANY.ID = FIELD(SEC.TRADES.TODAY.ID,'*',1) ;* BG_100011793 s
    TRANSACTION.ID = FIELD(SEC.TRADES.TODAY.ID,'*',2)
    BEGIN CASE
    CASE COMPANY.ID NE ID.COMPANY
* not for this company, so do nothing

    CASE TRANSACTION.ID[1,6] = 'SCTRSC'
        GOSUB DO.NS.CHECK     ;* Do check for non-stop
        IF TEMP.TXN THEN
* a sec.trade so process it
            R.SEC.TRADE = ''
            YERR = ''
            CALL F.READ(FN.SEC.TRADE,TRANSACTION.ID,R.SEC.TRADE,F.SEC.TRADE,YERR)
            SEC.ACC.LIST = R.SEC.TRADE<SC.SBS.CUST.SEC.ACC>
            FNAME = FN.SEC.TRADE ; * BG_100015537 
            GOSUB PROCESS.TRANSACTION   ;* process the transaction
        END

    CASE TRANSACTION.ID[1,6] = 'SECTSC'
        GOSUB DO.NS.CHECK     ;* Do check for non-stop
        IF TEMP.TXN THEN
* a security.transfer, so process it
            R.SECURITY.TRANSFER = ''
            YERR = ''
            CALL F.READ(FN.SECURITY.TRANSFER,TRANSACTION.ID,R.SECURITY.TRANSFER,F.SECURITY.TRANSFER,YERR)
            SEC.ACC.LIST = R.SECURITY.TRANSFER<SC.STR.SECURITY.ACC>
            FNAME = FN.SECURITY.TRANSFER ; * BG_100015537
            GOSUB PROCESS.TRANSACTION   ;* process the transaction
        END

    CASE 1
* not one of the above, so forget it

    END CASE        ;* BG_100011793 e
*
    RETURN

*-----------------------------------------------------------------------------
LOG.EXCEPTIONS:
* LOG UPDATES BEING OMITTED BECAUSE OF ERRORS OCCURED DURING RUN TIME .

    TYPE = 'S'
    APP = 'SC'
    ROUTINE = ''
    MODULE = 'SC.EOD.TRADE.CALC.PL'
    CODE = '920'
    VALUE = ''
    CURR.NO = '1'
    FKEY = TRANSACTION.ID ; * BG_100015537
    DEPT = R.USER<EB.USE.DEPARTMENT.CODE>
    CALL EXCEPTION.LOG(TYPE,APP,ROUTINE,MODULE,CODE,VALUE,FNAME,FKEY,CURR.NO,MESS,DEPT)

    RETURN

*-----------------------------------------------------------------------------
*** <region name= DO.NS.CHECK>
DO.NS.CHECK:
*** <desc>Do check for non-stop</desc>

    TEMP.TXN = SEC.TRADES.TODAY.ID
    CALL SC.EXCLUDE.AFTER.COB.TXNS(TEMP.TXN,2,'','')

    RETURN
*** </region>

*-----------------------------------------------------------------------------
*** <region name= Process transaction>
PROCESS.TRANSACTION:
*** <desc>process the transaction</desc>
    IF YERR NE '' THEN
        MESS = YERR
        GOSUB LOG.EXCEPTIONS
    END
    TEMP.SEC.ACC.LIST = '' ; TEMP.CNT.LIST = ''
    SEC.ACC.CNT = DCOUNT(SEC.ACC.LIST,@VM)

    IF SEC.ACC.CNT GT 1 THEN
        FOR I = 1 TO SEC.ACC.CNT
            K.SEC.ACC = SEC.ACC.LIST<1,I>
            LOCATE K.SEC.ACC IN TEMP.SEC.ACC.LIST<1> BY 'AR' SETTING SEC.ACC.POS ELSE
                TEMP.SEC.ACC.LIST = INSERT(TEMP.SEC.ACC.LIST,SEC.ACC.POS,0,0,K.SEC.ACC)
                TEMP.CNT.LIST = INSERT(TEMP.CNT.LIST,SEC.ACC.POS,0,0,I)
            END
        NEXT I
        SEC.ACC.LIST = TEMP.SEC.ACC.LIST
    END ELSE
        TEMP.CNT.LIST = 1
    END
    LOOP
        REMOVE K.SEC.ACC FROM SEC.ACC.LIST SETTING MORE.SAMS
        REMOVE CNTR FROM TEMP.CNT.LIST SETTING MORE.CNT
    WHILE K.SEC.ACC:MORE.SAMS
        CALL SC.EOD.SCTRSC.PL(K.SEC.ACC:FM:CNTR,TRANSACTION.ID)
    REPEAT

    RETURN
*** </region>
END
