*-----------------------------------------------------------------------------
* <Rating>-15</Rating>
*-----------------------------------------------------------------------------
*
*-----------------------------------------------------------------------------
    SUBROUTINE E.MB.BLOTTER.SC(CUSTOMER.NO,PORTFOLIO,SECURITY.NO,PROD,Y.DATA)
*-----------------------------------------------------------------------------
* To view the pending orders for SC modules, Attached to E.MB.DEALER.BLOTTER
*
* Modification History:
* ---------------------
* 18/11/08 - GLOBUS_BG_100020915
*            Selection of records in multivalue are also restriced to according
*            to the given selection condition in CUSTOMER.NO and PORTFOLIO
*
* 24/04/09 - EN_10004051
*            EB.READLIST replaced with DAS
*
* 22/07/09 - EN_10004242
*            To display all open orders
*
* 17/06/10 - Work Item Number : 53681
*            Based on the Deal Status (TRANSMITTED or TRADED or NULL) the drill down
*             DRILL.EXEUTE is modified to launch the corresponding version.
*
* 23/02/11 - Work Item Number : 159571
*            Drill down from Traded Order should pass the Trade ID as and not Order ID
*            and also Rejected Orders should give proper message if "execute'option is
*            selected
*
* 20/10/11 - Enhancement 126125 Task 274740
*            Model Bank Improvements on Service based Orders
*----------------------------------------------------------------------------------------

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.SECURITY.MASTER
    $INSERT I_F.SEC.OPEN.ORDER
    $INSERT I_F.SC.SOO.CUST.DETAIL
*    $INSERT I_F.SC.EXE.SEC.ORDERS ;*EN_10004242
    $INSERT I_DAS.SEC.OPEN.ORDER
    $INSERT I_DAS.SC.SOO.CUST.DETAIL
    $INSERT I_DAS.COMMON      ;*EN_10004242

    GOSUB OPEN.FILES
    GOSUB FORM.SEL.CRITERIA
    GOSUB SEL.SC.RECORDS
    GOSUB SC.PROCESS

    RETURN
***********
OPEN.FILES:
***********
    Y.DATA = ''

    TRANS.ID = ''
    FN.SC.ORD = 'FBNK.SEC.OPEN.ORDER'
    F.SC.ORD = ''
    CALL OPF(FN.SC.ORD,F.SC.ORD)

    FN.SC.ORD.NAU = 'F.SEC.OPEN.ORDER$NAU'
    F.SC.ORD.NAU = ''
    CALL OPF(FN.SC.ORD.NAU,F.SC.ORD.NAU)

    FN.SC.SOO = 'F.SC.SOO.CUST.DETAIL'
    F.SC.SOO = ''
    CALL OPF(FN.SC.SOO,F.SC.SOO)

    FN.SC.SOO.NAU = 'F.SC.SOO.CUST.DETAIL$NAU'
    F.SC.SOO.NAU = ''
    CALL OPF(FN.SC.SOO.NAU,F.SC.SOO.NAU)

*    FN.SC.EXE = 'F.SC.EXE.SEC.ORDERS$NAU' ;*EN_10004242 S
*    F.SC.EXE = ''
*    CALL OPF(FN.SC.EXE,F.SC.EXE)          ;*EN_10004242 E

    FN.SM = 'F.SECURITY.MASTER'
    F.SM = ''
    CALL OPF(FN.SM,F.SM)

    RETURN

******************
FORM.SEL.CRITERIA:
******************
* Form the Selction condition

*    SEL.FIELDS<-1> = 'DEAL.STATUS' ;*EN_10004242 S
*    SEL.OPERANDS<-1> ='EQ'
*    SEL.VALUES<-1> = 'TRANSMITTED' ;*EN_10004242 E

    CHK.FLG = ''
    BEGIN CASE

    CASE CUSTOMER.NO AND SECURITY.NO AND PORTFOLIO
        SEL.FIELDS<-1> = 'CUST.NUMBER':@FM:'SECURITY.NO':@FM:'SECURITY.ACCNT'
        SEL.OPERANDS<-1> = 'EQ':@FM:'EQ':@FM:'EQ'
        SEL.VALUES<-1> = CUSTOMER.NO:@FM:SECURITY.NO:@FM:PORTFOLIO
        CHK.FLG = "1"

    CASE CUSTOMER.NO AND SECURITY.NO AND NOT(PORTFOLIO)
        SEL.FIELDS<-1> = 'CUST.NUMBER':@FM:'SECURITY.NO'
        SEL.OPERANDS<-1> = 'EQ':@FM:'EQ'
        SEL.VALUES<-1> = CUSTOMER.NO:@FM:SECURITY.NO
        CHK.FLG = "1"

    CASE CUSTOMER.NO AND PORTFOLIO AND NOT(SECURITY.NO)
        SEL.FIELDS<-1> = 'CUST.NUMBER':@FM:'SECURITY.ACCNT'
        SEL.OPERANDS<-1> = 'EQ':@FM:'EQ'
        SEL.VALUES<-1> = CUSTOMER.NO:@FM:PORTFOLIO
        CHK.FLG = "1"

    CASE SECURITY.NO AND PORTFOLIO AND NOT(CUSTOMER.NO)
        SEL.FIELDS<-1> = 'SECURITY.NO':@FM:'SECURITY.ACCNT'
        SEL.OPERANDS<-1> = 'EQ':@FM:'EQ'
        SEL.VALUES<-1> = SECURITY.NO:@FM:PORTFOLIO
        CHK.FLG = "1"

    CASE CUSTOMER.NO AND NOT(SECURITY.NO OR PORTFOLIO)
        SEL.FIELDS<-1> = 'CUST.NUMBER'
        SEL.OPERANDS<-1> = 'EQ'
        SEL.VALUES<-1> = CUSTOMER.NO
        CHK.FLG = "1"

    CASE SECURITY.NO AND NOT(CUSTOMER.NO OR PORTFOLIO)
        SEL.FIELDS<-1> = 'SECURITY.NO'
        SEL.OPERANDS<-1> = 'EQ'
        SEL.VALUES<-1> = SECURITY.NO
        CHK.FLG = "2"

    CASE PORTFOLIO AND NOT(CUSTOMER.NO OR SECURITY.NO)
        SEL.FIELDS<-1> = 'SECURITY.ACCNT'
        SEL.OPERANDS<-1> = 'EQ'
        SEL.VALUES<-1> = PORTFOLIO
        CHK.FLG = "1"
    CASE NOT(CUSTOMER.NO OR SECURITY.NO OR PORTFOLIO)
        CHK.FLG = "2"
    END CASE
    RETURN


***************
SEL.SC.RECORDS:
***************
* Arguments to be passed to DAS
    THE.ARGS = ''
    TOT.SEL.FLD = DCOUNT(SEL.FIELDS,@FM)
    FOR SEL.FLD.CNT = 1 TO TOT.SEL.FLD
        THE.ARGS<1,SEL.FLD.CNT> = SEL.FIELDS<SEL.FLD.CNT>
        THE.ARGS<2,SEL.FLD.CNT> = SEL.OPERANDS<SEL.FLD.CNT>
        THE.ARGS<3,SEL.FLD.CNT> = SEL.VALUES<SEL.FLD.CNT>
    NEXT SEL.FLD.CNT

    RETURN
***********
SC.PROCESS:
***********
* Gets the details for Security from the records
* SEC.OPEN.ORDER,CUSTOMER,SECURITY.MASTER

    SEL.LIST = ''
    SEL.LIST2 = ''
    NO.OF.REC = ''

    IF THE.ARGS NE '' THEN    ;*EN_10004242
        SEL.LIST = dasSecOpenOrderEnqSel
        SEL.LIST.NAU = dasSecOpenOrderEnqSel
        SEL.LIST1 = dasScSooCustDetailEnqSel
        SEL.LIST1.NAU = dasScSooCustDetailEnqSel
    END ELSE        ;*EN_10004242 S
        SEL.LIST = dasAllIds
        SEL.LIST.NAU = dasAllIds
        SEL.LIST1 = dasAllIds
        SEL.LIST1.NAU = dasAllIds
    END   ;*EN_10004242 E

    TABLE.SUFFIX = ''
    CALL DAS('SEC.OPEN.ORDER',SEL.LIST,THE.ARGS,TABLE.SUFFIX)
    CALL DAS('SC.SOO.CUST.DETAIL',SEL.LIST1,THE.ARGS,TABLE.SUFFIX)
    TABLE.SUFFIX = '$NAU'
    CALL DAS('SEC.OPEN.ORDER',SEL.LIST.NAU,THE.ARGS,TABLE.SUFFIX)
    CALL DAS('SC.SOO.CUST.DETAIL',SEL.LIST1.NAU,THE.ARGS,TABLE.SUFFIX)
    SEL.LIST<-1> = SEL.LIST.NAU
    SEL.LIST1<-1> = SEL.LIST1.NAU

    IF SEL.LIST1 THEN
        GOSUB PROCESS.SCO
    END
    IF SEL.LIST THEN
        GOSUB PROCESS.SOO
    END

    RETURN

**************

************
PROCESS.SCO:
************

    LOOP
        REMOVE SCO.ID FROM SEL.LIST1 SETTING TEST.POS
    WHILE SCO.ID:TEST.POS

        CALL F.READ(FN.SC.SOO,SCO.ID,R.SCO,F.SC.SOO,SC.SOO.ERR)
        IF SC.SOO.ERR THEN

            CALL F.READ(FN.SC.SOO.NAU,SCO.ID,R.SCO,F.SC.SOO.NAU,SC.SOO.NAU.ERR)
        END

        THREAD.REF = R.SCO<SC.SCD.THREAD.KEY>
        LOCATE THREAD.REF IN THREAD.REF.LIST<1> SETTING REF.POS THEN
            SEL.LIST2 = SOO.ID.LIST<REF.POS>
        END ELSE
            THE.ARGS = THREAD.REF
            SEL.LIST2 = dasSecOpenOrderThreadKey
            CALL DAS("SEC.OPEN.ORDER",SEL.LIST2,THE.ARGS,DAS.TABLE.SUFFIX)
            IF SEL.LIST2 EQ '' THEN
                SEL.LIST2 = dasSecOpenOrderThreadKey
                DAS.TABLE.SUFFIX = '$NAU'
                CALL DAS("SEC.OPEN.ORDER",SEL.LIST2,THE.ARGS,DAS.TABLE.SUFFIX)
            END
            IF SEL.LIST2 THEN
                THREAD.REF.LIST<-1> = THREAD.REF
                SOO.ID.LIST<-1> = SEL.LIST2
            END
        END

        PROD.VAL = PROD
        TRAN.REF = SEL.LIST2
        TRAN.TYPE = R.SCO<SC.SCD.TRANSACTION.CODE>
        CUST = R.SCO<SC.SCD.CUST.NUMBER,1>
        PORT = R.SCO<SC.SCD.SECURITY.ACCNT,1>
        TOT.PORT = R.SCO<SC.SCD.SECURITY.ACCNT>
        PORT.CNT = DCOUNT(TOT.PORT,@VM)
        SEC.NO = R.SCO<SC.SCD.SECURITY.NO>
        CALL F.READ(FN.SM,SEC.NO,R.SM.REC,F.SM,SM.ERR)
        SEC.NAME = R.SM.REC<SC.SCM.SHORT.NAME>
        NOMINAL = R.SCO<SC.SCD.NO.NOMINAL,1>
        ORD.TYPE = R.SCO<SC.SCD.ORDER.TYPE>
        CCY = R.SCO<SC.SCD.TRADE.CCY>
        LIM.PRICE = R.SCO<SC.SCD.LIMIT.PRICE>
        EXP.DATE = R.SCO<SC.SCD.LIMIT.EXP.DATE>
        INPP = R.SCO<SC.SCD.INPUTTER>
        CALL F.READ(FN.SC.ORD,SEL.LIST2,R.SC.ORD.REC,F.SC.ORD,SC.ORD.ERR)
        IF SC.ORD.ERR THEN
            CALL F.READ(FN.SC.ORD.NAU,SEL.LIST2,R.SC.ORD.REC,F.SC.ORD.NAU,SC.ORD.NAU.ERR)
        END
        GOSUB PROCESS.REMAIN

    REPEAT
    RETURN

************
PROCESS.SOO:
************

    NO.OF.REC = DCOUNT(SEL.LIST,@FM)

    IF NO.OF.REC NE '0' THEN
        LOOP
            REMOVE SC.ID FROM SEL.LIST SETTING SC.SEL.POS
        WHILE SC.ID:SC.SEL.POS
*            CALL F.READ(FN.SC.EXE,SC.ID,R.SC.EXE.REC,F.SC.EXE,SC.EXE.ERR) ;*EN_10004242
*            IF NOT(SC.EXE.ERR) THEN                                       ;*EN_10004242
            TRANS.CHK = ""

            CALL F.READ(FN.SC.ORD,SC.ID,R.SC.ORD.REC,F.SC.ORD,SC.ORD.ERR)
            IF SC.ORD.ERR THEN
                CALL F.READ(FFN.SC.ORD.NAU,SC.ID,R.SC.ORD.REC,F.SC.ORD.NAU,SC.ORD.NAU.ERR)
            END
            SEC.NO = R.SC.ORD.REC<SC.SOO.SECURITY.NO>
            SER.REF = R.SC.ORD.REC<SC.SOO.SERVICE.REF>

            IF SER.REF ELSE

                PROD.VAL = PROD
                TRAN.REF = SC.ID
                TRAN.TYPE = R.SC.ORD.REC<SC.SOO.TRANSACTION.CODE>
                CUST = R.SC.ORD.REC<SC.SOO.CUST.NUMBER,1>
                PORT = R.SC.ORD.REC<SC.SOO.SECURITY.ACCNT,1>
                TOT.PORT = R.SC.ORD.REC<SC.SOO.SECURITY.ACCNT>
                PORT.CNT = DCOUNT(TOT.PORT,@VM)
                CALL F.READ(FN.SM,SEC.NO,R.SM.REC,F.SM,SM.ERR)
                SEC.NAME = R.SM.REC<SC.SCM.SHORT.NAME>
                NOMINAL = R.SC.ORD.REC<SC.SOO.NO.NOMINAL,1>
                ORD.TYPE = R.SC.ORD.REC<SC.SOO.ORDER.TYPE>
                CCY = R.SC.ORD.REC<SC.SOO.TRADE.CCY>
                LIM.PRICE = R.SC.ORD.REC<SC.SOO.LIMIT.PRICE>
                EXP.DATE = R.SC.ORD.REC<SC.SOO.LIMIT.EXP.DATE>
                INPP = R.SC.ORD.REC<SC.SOO.INPUTTER>

                GOSUB PROCESS.REMAIN
            END
        REPEAT

    END
    RETURN

***************
PROCESS.REMAIN:
***************

    STOCK.EXCH = R.SM.REC<SC.SCM.STOCK.EXCHANGE>
    ORD.INST = R.SC.ORD.REC<SC.SOO.NARRATIVE>
    ORD.DATE = R.SC.ORD.REC<SC.SOO.ORDER.DATE>
    ORD.TIME = R.SC.ORD.REC<SC.SOO.ORDER.TIME>
    ORD.STATUS = R.SC.ORD.REC<SC.SOO.DEAL.STATUS>
    TRADE.ID = R.SC.ORD.REC<SC.SOO.REFERENCE.NO,1>

    BEGIN CASE
    CASE ORD.STATUS EQ "TRANSMITTED"
        DRILL.EXECUTE = "SC.EXE.SEC.ORDERS,EXECUTE"
        DRILL.AMEND.DEL = "SEC.OPEN.ORDER,INPUT"
        TRANS.ID = TRAN.REF


    CASE ORD.STATUS EQ "TRADED" AND TRADE.ID
        DRILL.EXECUTE = "SEC.TRADE,INPUT"
        DRILL.AMEND.DEL = "SEC.TRADE,INPUT"
        TRANS.ID = TRADE.ID


    CASE ORD.STATUS EQ "TRADED" AND TRADE.ID EQ ''

        DRILL.EXECUTE = "SEC.OPEN.ORDER,INPUT"
        DRILL.AMEND.DEL = "SEC.OPEN.ORDER,INPUT"
        TRANS.ID = TRAN.REF


    CASE ORD.STATUS EQ "REJECTED"
        DRILL.EXECUTE = "SEC.OPEN.ORDER,ERROR.MSG"
        TRANS.ID = TRAN.REF

    CASE ORD.STATUS EQ ""
        DRILL.EXECUTE = "SEC.OPEN.ORDER,INPUT"
        DRILL.AMEND.DEL = "SEC.OPEN.ORDER,INPUT"
        TRANS.ID = TRAN.REF

    CASE 1
        DRILL.AMEND.DEL = "SEC.OPEN.ORDER,INPUT"
        TRANS.ID = TRAN.REF
    END CASE

*    DRILL.AMEND.DEL = "SEC.OPEN.ORDER,INPUT"
    DRILL.VIEW.MAS = "SECURITY.MASTER,INP"

    GOSUB GET.VALUE.ARR
    GOSUB GET.MULTI.VALUE

    RETURN

**************
GET.VALUE.ARR:
**************

    BEGIN CASE
    CASE CHK.FLG = "1"
        IF (CUST EQ CUSTOMER.NO) OR (PORT EQ PORTFOLIO) THEN

            Y.DATA<-1> = PROD.VAL:"*":TRAN.REF:"*":TRAN.TYPE:"*":CUST:"*":PORT
            Y.DATA := "*":SEC.NO:"*":SEC.NAME:"*":NOMINAL:"*":ORD.TYPE
            Y.DATA := "*":CCY:"*":LIM.PRICE:"*":EXP.DATE:"*":STOCK.EXCH:"*"
            Y.DATA := ORD.INST:"*":ORD.DATE:"*":ORD.TIME:"*":ORD.STATUS:"*":INPP
            Y.DATA := "*":DRILL.EXECUTE:"*":DRILL.AMEND.DEL:"*":DRILL.VIEW.MAS:"*":TRADE.ID:"*":TRANS.ID
        END

    CASE CHK.FLG = "2"
        Y.DATA<-1> = PROD.VAL:"*":TRAN.REF:"*":TRAN.TYPE:"*":CUST:"*":PORT
        Y.DATA := "*":SEC.NO:"*":SEC.NAME:"*":NOMINAL:"*":ORD.TYPE
        Y.DATA := "*":CCY:"*":LIM.PRICE:"*":EXP.DATE:"*":STOCK.EXCH:"*"
        Y.DATA := ORD.INST:"*":ORD.DATE:"*":ORD.TIME:"*":ORD.STATUS:"*":INPP
        Y.DATA := "*":DRILL.EXECUTE:"*":DRILL.AMEND.DEL:"*":DRILL.VIEW.MAS:"*":TRADE.ID:"*":TRANS.ID

    END CASE

    RETURN
****************
GET.MULTI.VALUE:
****************

    IF PORT.CNT > '1' THEN
        CONVERT @VM TO @FM IN TOT.PORT
        TOT.PORT = FIELDS(TOT.PORT,@FM,2)
        CNT = 2
        LOOP
            REMOVE PORT.ID FROM TOT.PORT SETTING PORT.POS
        WHILE PORT.ID:PORT.POS
            CUST =  R.SC.ORD.REC<SC.SOO.CUST.NUMBER,CNT>
            PORT = R.SC.ORD.REC<SC.SOO.SECURITY.ACCNT,CNT>
            NOMINAL = R.SC.ORD.REC<SC.SOO.NO.NOMINAL,CNT>
            TRADE.ID = R.SC.ORD.REC<SC.SOO.REFERENCE.NO,CNT>

            GOSUB RET.VALUES
            CNT = CNT+1
        REPEAT
    END

    RETURN

***********
RET.VALUES:
***********
    BEGIN CASE
    CASE CHK.FLG = "1"
        IF (CUST EQ CUSTOMER.NO) OR (PORT EQ PORTFOLIO) THEN
            Y.DATA<-1> = PROD.VAL:"*":TRAN.REF:"*":TRAN.TYPE:"*":CUST:"*":PORT
            Y.DATA := "*":SEC.NO:"*":SEC.NAME:"*":NOMINAL:"*":ORD.TYPE
            Y.DATA := "*":CCY:"*":LIM.PRICE:"*":EXP.DATE:"*":STOCK.EXCH:"*"
            Y.DATA := ORD.INST:"*":ORD.DATE:"*":ORD.TIME:"*":ORD.STATUS:"*":INPP
            Y.DATA := "*":DRILL.EXECUTE:"*":DRILL.AMEND.DEL:"*":DRILL.VIEW.MAS:"*":TRADE.ID:"*":TRANS.ID
        END
    CASE CHK.FLG = "2"
        Y.DATA<-1> = PROD.VAL:"*":TRAN.REF:"*":TRAN.TYPE:"*":CUST:"*":PORT
        Y.DATA := "*":SEC.NO:"*":SEC.NAME:"*":NOMINAL:"*":ORD.TYPE
        Y.DATA := "*":CCY:"*":LIM.PRICE:"*":EXP.DATE:"*":STOCK.EXCH:"*"
        Y.DATA := ORD.INST:"*":ORD.DATE:"*":ORD.TIME:"*":ORD.STATUS:"*":INPP
        Y.DATA := "*":DRILL.EXECUTE:"*":DRILL.AMEND.DEL:"*":DRILL.VIEW.MAS:"*":TRADE.ID:"*":TRANS.ID
    END CASE
    RETURN
END

