* Version 12 31/05/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>3610</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE SC.FUND.VAL.FX(ID.SEC.ACC.NO)
*-----------------------------------------------------------------------------
* GB0001157 - 08/05/2000
*             SC.POS.ASSET and I_F.SC.POS.ASSET had different field
*             names for four fields.Hence the field names are changed.
*             The new field names for the following old field names
*             SC.PAS.ACCRUED.INTEREST,SC.PAS.ESTIMATED.INCOME
*             SC.PAS.UNREAL.MKT.TDATE,SC.PAS.UNREAL.CCY.TDATE
*             are SC.PAS.ACCRUED.INT,SC.PAS.ESTIMTED.INCOME,
*             SC.PAS.UNREAL.MKT.YTD and SC.PAS.UNREAL.CCY.YTD,
*             respectively.
*
* 27/09/02 - EN_10001265
*            MARGIN.VALUE is set to  zero if MARGIN.ALLOWED is 'NONE'
*            in SEC.ACC.MASTER.
*
* 04/04/03 - GLOBUS_CI_10007913
*            Re-write to make it faster
*
* 02/04/04 - CI_10018689
*            Compiled for changes in common
*
* 12/11/04 - CI_10024680
*            Extracted for compilation purposes.
*
* 05/01/05 - EN_10002382
*            SC Phase I non stop processing.
*
* 28/01/05 - BG_100007968
*            Bug fixes for non stop processing.
*
* 12/05/05 - CI_10030136
*            Performance changes.
*
* 29/11/05 - CI_10036556
*            Do not call journal update when SC.OL.VAL.SEC gets called from
*            application SEC.TRADE and SECURITY.TRANSFER.
*
* 03/06/08 - CI_10055841 - dadkinson@temenos.com
*            HD0812095
*            Incorrect values on Valuation Report
*
* 11/07/08 - CI_10056662
*            Locking problem when user runs the enquiry SC.VAL.COST
*            for the same portfolio in 2 diff session
*
* 21/01/09 - GLOBUS_CI_10060166
*            Routine compiled due to the changes in Common.
*
* 07/06/10 - TASK 51774
*            Routine compiled due to the changes in Common.
*
* 14/07/10 - TASK 18655
*            Online Portfolio Valuation
*
* 26/11/10 - DEFECT 112168 TASK 112171
*            REV.FLAG varible is initialized.
*
* 21/02/11 - TASK - 158076
*            Restructing Online Valuation inorder to reduce the I/O count.
*
*-----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.FOREX
    $INSERT I_F.SC.POS.ASSET
    $INSERT I_F.ASSET.TYPE
    $INSERT I_F.SEC.ACC.MASTER
    $INSERT I_F.COMPANY
    $INSERT I_F.CURRENCY
    $INSERT I_F.USER
    $INSERT I_F.SUB.ASSET.TYPE
    $INSERT I_F.DATES
    $INSERT I_F.SC.PARAMETER
    $INSERT I_SC.OL.VAL.SEC.COMMON      ;* CI_10007913
    $INSERT I_BATCH.FILES

    OLD.K.SC.POS.ASSET = ''
    ASSET.KEYS = ''
    MAT R.SC.POS.ASSET = ''   ;* CI_10007913 s
    DIM ASSET.MAT(ASSET.MAT.SIZE)
    DIM DEAL.TYPES.MAT(ASSET.MAT.SIZE)
    MAT DEAL.TYPES.MAT = ''   ;* CI_10007913 e
    RECORD.NO = 0
    DO.TXN.DELETE  = @FALSE
    REV.FLAG = ''
    OLD.EST.VAL = ''; OLD.MARG.VAL = '' ; OLD.SEC.CCY = ''
    IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' THEN
        GOSUB SPLIT.ONLINE.VAL.ID ; *Split the incoming online valuation id in to portfolio id and transaction ids for processing
    END ELSE
        SEC.ACC.NO = ID.SEC.ACC.NO
    END
    DATE.TODAY = R.DATES(EB.DAT.TODAY)
    NEXT.WORKING.DAY = R.DATES(EB.DAT.NEXT.WORKING.DAY)
* CI_10036556 S
    COMMIT.TXN = 0
    IF NOT(RUNNING.UNDER.BATCH) AND ( APPLICATION EQ '' OR APPLICATION EQ 'ENQUIRY.SELECT' ) THEN
        COMMIT.TXN = 1
    END
* CI_10036556 E
    COB.IS.ON = ''
    NS.INSTALLED = 0
    ONLINE.SESSION = ''

    CALL SC.GET.SYSTEM.STATUS(ONLINE.SESSION,COB.IS.ON,NS.INSTALLED,'','','')

*
    R.ASSET.TYPE = ''         ;* CI_10007931 s
    YERR = ''
    CALL F.READ(FN.ASSET.TYPE,FX.ASSET.TYPE.CODE,R.ASSET.TYPE,F.ASSET.TYPE,YERR)
    FX.MARGIN.RATE = R.ASSET.TYPE<SC.ASS.MARGIN.RATE>       ;* CI_10007913 e
*
* PARAMETERS FOR EXCEPTION.LOG ROUTINE
*
    ERR.TYPE = 'U'
    APP = 'SC'
    ROUTINE = 'SC.FUND.VAL.FX'
    MODULE = 'PORTFOLIO VALUATIONS'
    ERR.CODE = '970'
    ERR.VALUE = ''
    CURR.NUMBER = 0
    USER.DEPT = R.USER<EB.USE.DEPARTMENT.CODE>

    IF SEC.ACC.NO = '' THEN
        *
        SEC.ACC.LIST = SEC.ACC.MASTER.ALL.LIST    ;* CI_10007913 s
        *
        MAT ASSET.MAT = ''
        LOOP
            REMOVE SEC.ACC.NO FROM SEC.ACC.LIST SETTING MORE.SAMS
        WHILE SEC.ACC.NO:MORE.SAMS DO   ;* CI_10007913 e
            GOSUB PROCESS.FX
        REPEAT
    END ELSE
        *
        MAT ASSET.MAT = ''
        GOSUB PROCESS.FX
    END
    IF COMMIT.TXN THEN        ;* CI_10036556 S
        CALL JOURNAL.UPDATE(ID.SEC.ACC.NO)
    END   ;* CI_10036556 E

    RETURN

*-----------------------------------------------------------------------------
PROCESS.FX:
*
*************************************************************************
** REMOVE FX KEYS FROM F.SC.VAL.POSITIONS AND DELETE SC.POS.ASSET RECORDS
*************************************************************************
    DEL.ARRAY = ''  ;* CI_10007913
    DEALS.TYPES.FOR.SEC.ACC = ''
*
    K.SC.POS.ASSET = SEC.ACC.NO:'.':FX.SUB.ASSET.TYPE.CODE:'.':FX.ASSET.TYPE.CODE
    CUST.NO = FIELD(SEC.ACC.NO,'-',1)
    IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' THEN
        R.CUSTOMER.FOREX = OVF.DATA
    END ELSE
        READ R.CUSTOMER.FOREX FROM F.CUSTOMER.FOREX,CUST.NO ELSE R.CUSTOMER.FOREX = ''
        END
        IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' ELSE
            GOSUB DELETE.OLD.ASSET ; *
        END
        R.SEC.ACC.MASTER = ''     ;* CI_10007913 s
        YERR = ''
        CALL F.READ(FN.SEC.ACC.MASTER,SEC.ACC.NO,R.SEC.ACC.MASTER,F.SEC.ACC.MASTER,YERR)
        REF.CCY = R.SEC.ACC.MASTER<SC.SAM.REFERENCE.CURRENCY>
        MARGIN.ALLOWED = R.SEC.ACC.MASTER<SC.SAM.MARGIN.ALLOWED>          ;* CI_10007913 e
        *
        CUST.NO = FIELD(SEC.ACC.NO,'-',1)   ;* CI_10007913
        *
        IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' THEN
            R.CUSTOMER.FOREX = OVF.DATA
        END ELSE
            READ R.CUSTOMER.FOREX FROM F.CUSTOMER.FOREX,CUST.NO ELSE R.CUSTOMER.FOREX = ''
            END

            LOOP  ;* CI_10007913 s
                REMOVE K.FOREX FROM R.CUSTOMER.FOREX SETTING MORE.FXS
                IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') AND K.FOREX THEN
                    REV.FLAG = ''
                    DO.TXN.DELETE = @TRUE
                    K.SC.POS.ASSET = SC.POS.ASSET.KEY
                    REV.FLAG = FIELD(K.FOREX,'.',2)
                    K.FOREX = FIELD(K.FOREX,'.',1)
                    GOSUB DELETE.OLD.ASSET
                    DO.TXN.DELETE = @FALSE
                    IF REV.FLAG THEN
                        CONTINUE
                    END
                END
            WHILE K.FOREX:MORE.FXS    ;* CI_10007913 e

                IF COB.IS.ON AND NS.INSTALLED THEN
                    IF NOT(ONLINE.SESSION) THEN
                        AFTER.COB.TXN = 0
                        TXN.ID = K.FOREX
                        CALL NS.CONTRACT.CHECK(TXN.ID,AFTER.COB.TXN)
                        IF AFTER.COB.TXN THEN
                            CONTINUE  ;* After cob LD's and MM's should not get included in COB valuation.
                        END
                    END
                END

                SECURITY.CUST = @TRUE
                READ R.FOREX FROM F.FOREX,K.FOREX ELSE
                    SECURITY.CUST = @FALSE
                END
                ** FUND CHANGE
                R.FOREX<FX.COUNTERPARTY> = FIELD(SEC.ACC.NO,'-',1)
                * WHEN OP MODE = 'BATCH' EXCLUDE DEALS MATURING
                * BEFORE NEXT WORKING DAY K.CHANDRA 11/07/90
                IF (RUNNING.UNDER.BATCH AND COB.IS.ON = 1) THEN     ;* CI_10055841 S/E
                    IF NEXT.WORKING.DAY[5,2] <> DATE.TODAY[5,2] THEN
                        IF R.FOREX<FX.VALUE.DATE.BUY> LT NEXT.WORKING.DAY[1,6]:'01' THEN
                            SECURITY.CUST = @FALSE
                        END
                    END ELSE
                        IF R.FOREX<FX.VALUE.DATE.BUY> LT NEXT.WORKING.DAY THEN
                            SECURITY.CUST = @FALSE
                        END
                    END
                END ELSE
                    IF R.FOREX<FX.VALUE.DATE.BUY> LT DATE.TODAY THEN
                        SECURITY.CUST = @FALSE
                    END
                END
                IF SECURITY.CUST THEN
                    SEC.ACC.SUFF = R.FOREX<FX.PORTFOLIO.NUMBER>
                    IF SEC.ACC.SUFF EQ '' & DEFAULT.FX THEN
                        R.SEC.ACC.CUST = ''     ;* CI_10007913 s
                        YERR = ''
                        CALL F.READ(FN.SEC.ACC.CUST,R.FOREX<FX.COUNTERPARTY>,R.SEC.ACC.CUST,F.SEC.ACC.CUST,YERR)
                        TEMP = R.SEC.ACC.CUST<1>          ;* CI_10007913 e
                        SEC.ACC.SUFF = FIELD(TEMP,'-',2)
                    END
                    IF SEC.ACC.NO # R.FOREX<FX.COUNTERPARTY>:'-':SEC.ACC.SUFF THEN
                        SECURITY.CUST = @FALSE
                    END
                END
                IF SECURITY.CUST THEN
                    *
                    SEC.ACC.NO = R.FOREX<FX.COUNTERPARTY>:'-':SEC.ACC.SUFF
                    *
                    K.SC.POS.ASSET = SEC.ACC.NO:'.':FX.SUB.ASSET.TYPE.CODE:'.':FX.ASSET.TYPE.CODE
                    R.SC.POS.ASSET.OLD = ''     ;* CI_10007913 s
                    YERR = ''
                    CALL F.READ(FN.SC.POS.ASSET,K.SC.POS.ASSET,R.SC.POS.ASSET.OLD,F.SC.POS.ASSET,YERR)
                    OLD.COST.PRICES = R.SC.POS.ASSET.OLD<SC.PAS.COST.PRICE>
                    OLD.SECURITY.NOS = R.SC.POS.ASSET.OLD<SC.PAS.SECURITY.NO> ;* CI_10007913 e
                    OLD.PRICES = @FALSE
                    OLD.SOLD.PRICE = ''
                    OLD.BOUGHT.PRICE = ''
                    IF NOT(YERR) THEN
                        LOCATE K.FOREX IN OLD.SECURITY.NOS<1,1> SETTING POS ELSE POS = 0
                            IF POS THEN
                                OLD.PRICES = @TRUE
                                OLD.SOLD.PRICE = OLD.COST.PRICES<1,POS>
                                OLD.BOUGHT.PRICE = OLD.COST.PRICES<1,POS+1>
                            END
                        END
                        *========
                        ALL.CCYS.DIFFER = @FALSE
                        IF R.FOREX<FX.CURRENCY.SOLD> # REF.CCY AND R.FOREX<FX.CURRENCY.BOUGHT> # REF.CCY THEN
                            ALL.CCYS.DIFFER = @TRUE
                        END
                        DEAL.TYP = R.FOREX<FX.DEAL.TYPE>
                        IF DEAL.TYP = 'FW' THEN
                            YDEAL.TYPE = 'FWD'
                        END ELSE
                            IF DEAL.TYP = 'SP' THEN
                                YDEAL.TYPE = 'SPT'
                            END ELSE
                                YDEAL.TYPE = 'SWP'
                            END
                        END
                        *==========
                        IF K.SC.POS.ASSET NE OLD.K.SC.POS.ASSET THEN
                            NEW.ASSET = @FALSE
                            LOCATE K.SC.POS.ASSET IN ASSET.KEYS<1,1> SETTING ASSET.NO ELSE NEW.ASSET = @TRUE
                                IF NEW.ASSET THEN
                                    MAT R.SC.POS.ASSET = '' ; ER = '' ; RETRY = ''    ;* CI_10007913 s
                                    DEALS.TYPES.FOR.SEC.ACC = ''
                                END ELSE
                                    MATPARSE R.SC.POS.ASSET FROM ASSET.MAT(ASSET.NO)
                                    DEALS.TYPES.FOR.SEC.ACC = DEAL.TYPES.MAT(ASSET.NO)          ;* CI_10007913 e
                                END
                            END
                            GOSUB CALC.VALUATIONS
                            GOSUB STORE.ASSETS
                            OLD.K.SC.POS.ASSET = K.SC.POS.ASSET
                        END
                    REPEAT

                    GOSUB WRITE.ASSETS

                    RETURN
                    *
                    *============================================================
CALC.VALUATIONS:
                    *============================================================
                    *
                    GOSUB UPDATE.SOLD
                    GOSUB UPDATE.BOUGHT

                    RETURN
                    *
                    *==================
UPDATE.BOUGHT:
                    *==================
                    *
                    SELL.AMT.SET = @FALSE
                    CCY = R.FOREX<FX.CURRENCY.SOLD>
                    IF ETEXT THEN
                        E = ETEXT
                        GOSUB FATAL
                    END
                    *
                    QTY = R.FOREX<FX.AMOUNT.SOLD>
                    NOM.QTY = QTY
                    CALL SC.FORMAT.CCY.AMT(CCY,NOM.QTY)
                    VALUE.DATE =R.FOREX<FX.VALUE.DATE.SELL>
                    VAL.DATE = ''
                    CALL DIETER.DATE(VALUE.DATE,VAL.DATE,'D2/E')
                    SHORT.NAME = YDEAL.TYPE: ' SOLD ':R.FOREX<FX.CURRENCY.BOUGHT>:' ':VAL.DATE:SPACE(12)
                    IF R.FOREX<FX.FORWARD.RATE> NE '' THEN
                        GOSUB MARKET.RTE
                        MARKET = MARKET.RATE
                        IF ALL.CCYS.DIFFER THEN
                            SHORT.NAME := ' AT RATE ':R.FOREX<FX.FORWARD.RATE>
                        END
                        IF OLD.PRICES AND OLD.BOUGHT.PRICE # '' THEN
                            COST = OLD.BOUGHT.PRICE
                        END ELSE
                            IF ALL.CCYS.DIFFER THEN
                                CCY1 = REF.CCY
                                CCY2 = CCY
                                SELL.AMT = QTY
                                EXCHANGE = ''
                                BUY.AMT = CONVERTED.COST
                                SELL.AMT.SET = @TRUE
                                GOSUB CONVERT.AMTS
                                SELL.AMT.SET = @FALSE
                                COST = EXCHANGE
                            END ELSE
                                COST = R.FOREX<FX.FORWARD.RATE>
                            END
                        END
                    END ELSE
                        GOSUB EXCH.RATE
                        MARKET = MARKET.RATE
                        IF OLD.PRICES AND OLD.BOUGHT.PRICE # '' THEN
                            COST = OLD.BOUGHT.PRICE
                        END ELSE
                            IF ALL.CCYS.DIFFER THEN
                                CCY1 = REF.CCY
                                CCY2 = CCY
                                SELL.AMT = QTY
                                EXCHANGE = ''
                                BUY.AMT = CONVERTED.COST
                                SELL.AMT.SET = @TRUE
                                GOSUB CONVERT.AMTS
                                SELL.AMT.SET = @FALSE
                                COST = EXCHANGE
                            END ELSE
                                COST = R.FOREX<FX.SPOT.RATE>
                            END
                        END
                    END
                    COST = OCONV(ICONV(COST,'MD6'),'MD6')
                    MARKET = OCONV(ICONV(MARKET,'MD6'),'MD6')
                    IF CCY = REF.CCY THEN
                        ESTIMATION = 0
                    END ELSE
                        CCY1 = CCY
                        CCY2 = REF.CCY
                        BUY.AMT = ABS(NOM.QTY)
                        EXCHANGE = MARKET
                        GOSUB CONVERT.AMTS
                        CONVERTED.MARKET = SELL.AMT
                        EXCHANGE = COST
                        GOSUB CONVERT.AMTS
                        CONVERTED.COST = SELL.AMT
                        ESTIMATION = CONVERTED.MARKET - CONVERTED.COST
                        CCY1 = REF.CCY
                        CCY2 = CCY
                        BUY.AMT = ESTIMATION
                        EXCHANGE = MARKET
                        GOSUB CONVERT.AMTS
                        ESTIMATION = SELL.AMT
                    END
                    DEAL.NO = K.FOREX
                    GOSUB UPDATE.POS.ASSET

                    RETURN
                    *
                    *==================
UPDATE.SOLD:
                    *==================
                    *
                    SELL.AMT.SET = @FALSE
                    CCY = R.FOREX<FX.CURRENCY.BOUGHT>
                    IF ETEXT THEN
                        E = ETEXT
                        GOSUB FATAL
                    END
                    QTY = R.FOREX<FX.AMOUNT.BOUGHT>
                    NOM.QTY = QTY
                    NOM.QTY = QTY * (-1)
                    CALL SC.FORMAT.CCY.AMT(CCY,NOM.QTY)
                    VALUE.DATE =R.FOREX<FX.VALUE.DATE.BUY>
                    VAL.DATE = ''
                    CALL DIETER.DATE(VALUE.DATE,VAL.DATE,'D2/E')
                    COST = R.FOREX<FX.FORWARD.RATE>
                    SHORT.NAME = YDEAL.TYPE: ' BOUGHT ':R.FOREX<FX.CURRENCY.SOLD>:' ':VAL.DATE:SPACE(12)
                    IF R.FOREX<FX.FORWARD.RATE> NE '' THEN
                        GOSUB MARKET.RTE
                        MARKET = MARKET.RATE
                        IF ALL.CCYS.DIFFER THEN
                            SHORT.NAME := ' AT RATE ':R.FOREX<FX.FORWARD.RATE>
                        END
                        IF OLD.PRICES AND OLD.SOLD.PRICE # '' THEN
                            COST = OLD.SOLD.PRICE
                        END ELSE
                            IF ALL.CCYS.DIFFER THEN
                                COST = MARKET
                            END ELSE
                                COST = R.FOREX<FX.FORWARD.RATE>
                            END
                        END
                    END ELSE
                        GOSUB EXCH.RATE
                        MARKET = MARKET.RATE
                        IF OLD.PRICES AND OLD.SOLD.PRICE # '' THEN
                            COST = OLD.SOLD.PRICE
                        END ELSE
                            IF ALL.CCYS.DIFFER THEN
                                COST = MARKET
                            END ELSE
                                COST = R.FOREX<FX.SPOT.RATE>
                            END
                        END
                    END
                    COST = OCONV(ICONV(COST,'MD6'),'MD6')
                    MARKET = OCONV(ICONV(MARKET,'MD6'),'MD6')
                    IF CCY = REF.CCY THEN
                        ESTIMATION = 0
                    END ELSE
                        CCY1 = CCY
                        CCY2 = REF.CCY
                        BUY.AMT = ABS(NOM.QTY)
                        EXCHANGE = MARKET
                        GOSUB CONVERT.AMTS
                        CONVERTED.MARKET = SELL.AMT
                        BUY.AMT = ABS(NOM.QTY)
                        EXCHANGE = COST
                        GOSUB CONVERT.AMTS
                        CONVERTED.COST = SELL.AMT
                        ESTIMATION = CONVERTED.MARKET - CONVERTED.COST
                        IF ESTIMATION # 0 THEN
                            ESTIMATION = -ESTIMATION
                        END
                        CCY1 = REF.CCY
                        CCY2 = CCY
                        BUY.AMT = ESTIMATION
                        EXCHANGE = MARKET
                        GOSUB CONVERT.AMTS
                        ESTIMATION = SELL.AMT
                    END
                    DEAL.NO = K.FOREX
                    GOSUB UPDATE.POS.ASSET

                    RETURN
                    *
                    *==============================
UPDATE.POS.ASSET:
                    *==============================
                    * STORE ASSETS IN THE ORDER OF THEDEAL TYPE
                    * THE TWO SIDES OF THE DEAL MUST BE TOGETHER
                    *
                    IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' THEN
                        IF R.SC.POS.ASSET(1) EQ '' THEN
                            MATPARSE R.SC.POS.ASSET FROM R.SC.POS.ASSET.OLD
                        END
                    END
                    LOCATE DEAL.NO IN R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> SETTING DEAL.POS ELSE DEAL.POS = 0    ;* CI_10007913 s
                        IF NOT(DEAL.POS) THEN
                            LOCATE YDEAL.TYPE IN DEALS.TYPES.FOR.SEC.ACC<1> BY 'DR' SETTING DEAL.POS ELSE NULL
                            END ELSE DEAL.POS +=1
                                INS YDEAL.TYPE BEFORE DEALS.TYPES.FOR.SEC.ACC<DEAL.POS>
                                INS DEAL.NO BEFORE R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,DEAL.POS>
                                INS SHORT.NAME BEFORE R.SC.POS.ASSET(SC.PAS.SHORT.NAME)<1,DEAL.POS>
                                INS "FX" BEFORE R.SC.POS.ASSET(SC.PAS.APPLICATION)<1,DEAL.POS>
                                INS CCY BEFORE R.SC.POS.ASSET(SC.PAS.SECURITY.CCY)<1,DEAL.POS>
                                INS NOM.QTY BEFORE R.SC.POS.ASSET(SC.PAS.NO.NOMINAL)<1,DEAL.POS>
                                INS COST BEFORE R.SC.POS.ASSET(SC.PAS.COST.PRICE)<1,DEAL.POS>
                                INS NOM.QTY BEFORE R.SC.POS.ASSET(SC.PAS.V.DATE.NOMINAL)<1,DEAL.POS>
                                INS COST BEFORE R.SC.POS.ASSET(SC.PAS.V.DATE.COST)<1,DEAL.POS>
                                INS MARKET BEFORE R.SC.POS.ASSET(SC.PAS.MARKET.PRICE)<1,DEAL.POS>
                                CALL SC.FORMAT.CCY.AMT(CCY,ESTIMATION)
                                INS ESTIMATION BEFORE R.SC.POS.ASSET(SC.PAS.ESTIMATION)<1,DEAL.POS>
                                IF NOM.QTY GT 0 THEN
                                    MARGIN.VAL = 0
                                END ELSE
                                    MARGIN.VAL = NOM.QTY
                                END
                                MARGIN.VAL = MARGIN.VAL * FX.MARGIN.RATE
                                MARGIN.VAL = MARGIN.VAL / 100
                                CALL SC.FORMAT.CCY.AMT(CCY,MARGIN.VAL)
                                *
                                * EN_10001265 S
                                IF MARGIN.ALLOWED = 'NONE' THEN
                                    INS 0 BEFORE R.SC.POS.ASSET(SC.PAS.MARGIN.VALUE)<1,DEAL.POS>
                                END ELSE        ;* EN_10001265 E
                                    INS MARGIN.VAL BEFORE R.SC.POS.ASSET(SC.PAS.MARGIN.VALUE)<1,DEAL.POS>
                                END   ;* EN_10001265 S/E
                                * GB0001157 STARTS
                                INS 0 BEFORE R.SC.POS.ASSET(SC.PAS.ACCRUED.INT)<1,DEAL.POS>
                                * GB0001157 ENDS
                                INS ESTIMATION BEFORE R.SC.POS.ASSET(SC.PAS.V.DT.ESTIMATION)<1,DEAL.POS>
                                INS MARGIN.VAL BEFORE R.SC.POS.ASSET(SC.PAS.V.DATE.MARGIN)<1,DEAL.POS>      ;* CI_10007913 e

                                IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' THEN
                                    GOSUB UPDATE.SAM.VAL.AMT.AND.MARG.AMT ; *To update Valuation amt and Margin Amt of the transaction to the portfolio in SEC.ACC.MASTER file
                                END
                                RETURN
                                *
                                *===========================================
STORE.ASSETS:
                                *===========================================
                                *
                                NEW.KEY = @FALSE
                                LOCATE K.SC.POS.ASSET IN ASSET.KEYS<1,1> SETTING KEY.POS ELSE NEW.KEY = @TRUE
                                    MATBUILD DYN.R.SC.POS.ASSET FROM R.SC.POS.ASSET         ;* CI_10007913
                                    IF NEW.KEY THEN
                                        RECORD.NO += 1
                                        ASSET.MAT(RECORD.NO) = DYN.R.SC.POS.ASSET ;* CI_10007913
                                        ASSET.KEYS<1,RECORD.NO> = K.SC.POS.ASSET
                                        DEAL.TYPES.MAT(RECORD.NO) = DEALS.TYPES.FOR.SEC.ACC
                                    END ELSE
                                        ASSET.MAT(KEY.POS) = DYN.R.SC.POS.ASSET
                                        DEAL.TYPES.MAT(KEY.POS) = DEALS.TYPES.FOR.SEC.ACC   ;* CI_10007913
                                    END

                                    RETURN
                                    *
                                    *==========================================
WRITE.ASSETS:
                                    *=========================================
                                    *
                                    WRITE.ASSET = @TRUE
                                    FOR X = 1 TO RECORD.NO
                                        DYN.R.SC.POS.ASSET = ASSET.MAT(X)         ;* CI_10007913 s
                                        K.ASSET = ASSET.KEYS<1,X>
                                        SEC.ACC.NO = FIELD(K.ASSET,'.',1)
                                        IF DYN.R.SC.POS.ASSET<SC.PAS.SECURITY.NO> NE '' THEN
                                            CALL F.WRITE(FN.SC.POS.ASSET,K.ASSET,DYN.R.SC.POS.ASSET)
                                            IF NS.INSTALLED AND COB.IS.ON AND ONLINE.SESSION ELSE
                                                LOCATE K.ASSET IN R.SC.VAL.POSITIONS<1> SETTING KEY.FOUND ELSE
                                                    INS K.ASSET BEFORE R.SC.VAL.POSITIONS<KEY.FOUND>
                                                END
                                            END
                                        END ELSE
                                            RELEASE F.SC.POS.ASSET,K.SC.POS.ASSET
                                        END
                                    NEXT X
                                    IF NOT(REV.FLAG) THEN
                                        GOSUB UPDATE.OV.SC.VAL.POSITIONS ; *Update SC.VAL.POSITIONS for online valuation
                                    END

                                    RETURN
                                    *
                                    *===================================================
MARKET.RTE:
                                    *===================================================
                                    *
                                    IF ALL.CCYS.DIFFER THEN
                                        CCY1 = CCY
                                        CCY2 = REF.CCY
                                        BUY.AMT= ''
                                        EXCHANGE = ''
                                        GOSUB CONVERT.AMTS
                                        IF BASE.CURR = REF.CCY THEN
                                            AGAINST.CCY = REF.CCY
                                            FOR.CCY = CCY
                                        END ELSE
                                            AGAINST.CCY = CCY
                                            FOR.CCY = REF.CCY
                                        END
                                    END ELSE
                                        AGAINST.CCY = R.FOREX<FX.BASE.CCY>
                                        IF R.FOREX<FX.CURRENCY.SOLD> = AGAINST.CCY THEN
                                            FOR.CCY = R.FOREX<FX.CURRENCY.BOUGHT>
                                        END ELSE
                                            FOR.CCY = R.FOREX<FX.CURRENCY.SOLD>
                                        END
                                    END
                                    INTERPOLATION.MKR = ''
                                    DATE.OR.REST = VALUE.DATE
                                    REST.TEXT = ''
                                    INTERPOLATE = ''
                                    FORWARD.RATE = ''
                                    FOR.LCY.RATE = ''
                                    AGAINST.LCY.RATE = ''
                                    DAYS.SINCE.SPOT = ''
                                    RETURN.CODE = ''
                                    CALL FWDRATES('1',FOR.CCY,AGAINST.CCY,INTERPOLATION.MKR,DATE.OR.REST,REST.TEXT,INTERPOLATE,FORWARD.RATE,FOR.LCY.RATE,AGAINST.LCY.RATE,DAYS.SINCE.SPOT,RETURN.CODE)
                                    *
                                    IF RETURN.CODE AND RUNNING.UNDER.BATCH THEN   ;* USE FOREX FX.FORWARD.RATE INSTEAD/CI_10007913
                                        FORWARD.RATE = R.FOREX<FX.FORWARD.RATE>
                                        ERR.TEXT = RETURN.CODE:' ':ETEXT:' '
                                        ERR.TEXT := 'USED FX.FORWARD.RATE ON DEAL NO. '
                                        ERR.TEXT := K.FOREX
                                        CALL EXCEPTION.LOG(ERR.TYPE,APP,ROUTINE,MODULE,ERR.CODE,ERR.VALUE,'','', CURR.NUMBER,ERR.TEXT,USER.DEPT)
                                    END
                                    *
                                    MARKET.RATE = FORWARD.RATE

                                    RETURN
                                    *
                                    *==================================================
                                    *  CALL EXCHRATE TO OBTAIN MID.RATE FOR SPOT MARKET RATE
                                    *==================================================
*****************
EXCH.RATE:
*****************
                                    CCY.MKT = 1
                                    IF ALL.CCYS.DIFFER THEN
                                        SELL.CCY = REF.CCY
                                        BUY.CCY = CCY
                                    END ELSE
                                        SELL.CCY = R.FOREX<FX.CURRENCY.BOUGHT>
                                        BUY.CCY = R.FOREX<FX.CURRENCY.SOLD>
                                    END
                                    BUY.AMT = ''
                                    SELL.AMT = ''
                                    BASE.CURR = ''
                                    EXCHANGE.RATE = ''
                                    DIFFERENCE = ''
                                    LCY.AMT = ''
                                    RETURN.CODE = ''
                                    CALL EXCHRATE(CCY.MKT,BUY.CCY,BUY.AMT,SELL.CCY,SELL.AMT,BASE.CURR,EXCHANGE.RATE,DIFFERENCE,LCY.AMT,RETURN.CODE)
                                    MARKET.RATE = EXCHANGE.RATE

                                    RETURN

*****************
CONVERT.AMTS:
*****************
                                    CCY.MKT = 1
                                    BUY.CCY = CCY1
                                    SELL.CCY = CCY2
                                    IF NOT(SELL.AMT.SET) THEN
                                        SELL.AMT = ''
                                    END
                                    BASE.CURR = ''
                                    DIFFERENCE = ''
                                    LCY.AMT = ''
                                    RETURN.CODE = ''
                                    CALL EXCHRATE(CCY.MKT,BUY.CCY,BUY.AMT,SELL.CCY,SELL.AMT,BASE.CURR,EXCHANGE,DIFFERENCE,LCY.AMT,RETURN.CODE)

                                    RETURN
                                    *
                                    *==================================================
FATAL:
                                    *=================================================
                                    *
                                    BATCH.DETAILS<1> = 0
                                    BATCH.DETAILS<2> = E
                                    TEXT = E
                                    CALL FATAL.ERROR('SC.FUND.VAL.FX')


                                    *-----------------------------------------------------------------------------

*** <region name= DELETE.OLD.ASSET>
DELETE.OLD.ASSET:
*** <desc> </desc>

                                    IF NS.INSTALLED AND COB.IS.ON AND ONLINE.SESSION ELSE
                                        ER = '' ; RETRY = '' ; R.OLD.ASSET = ''
                                        CALL F.READU(FN.SC.POS.ASSET,K.SC.POS.ASSET,R.OLD.ASSET,F.SC.POS.ASSET,ER,RETRY)
                                        IF NOT(ER) THEN
                                            MATPARSE R.SC.POS.ASSET FROM R.OLD.ASSET
                                            NO.FLDS = DCOUNT(R.OLD.ASSET,FM)
                                            IF DO.TXN.DELETE THEN
                                                LOCATE K.FOREX IN R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> SETTING DEAL.POSITION ELSE
                                                END
                                                FX.LIST = R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,DEAL.POSITION>
                                                OLD.EST.VAL = R.SC.POS.ASSET(SC.PAS.ESTIMATION)<1,DEAL.POSITION>
                                                OLD.MARG.VAL =  R.SC.POS.ASSET(SC.PAS.MARGIN.VALUE)<1,DEAL.POSITION>
                                                OLD.SEC.CCY = R.SC.POS.ASSET(SC.PAS.SECURITY.CCY)<1,DEAL.POSITION>
                                                GOSUB UPDATE.SAM.VAL.AMT.AND.MARG.AMT ; *To update Valuation amt and Margin Amt of the transaction to the portfolio in SEC.ACC.MASTER file
                                                DEAL.POSITION += 1
                                                FX.LIST<-1> = R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,DEAL.POSITION>
                                                OLD.EST.VAL = R.SC.POS.ASSET(SC.PAS.ESTIMATION)<1,DEAL.POSITION>
                                                OLD.MARG.VAL =  R.SC.POS.ASSET(SC.PAS.MARGIN.VALUE)<1,DEAL.POSITION>
                                                OLD.SEC.CCY = R.SC.POS.ASSET(SC.PAS.SECURITY.CCY)<1,DEAL.POSITION>
                                                GOSUB UPDATE.SAM.VAL.AMT.AND.MARG.AMT ; *To update Valuation amt and Margin Amt of the transaction to the portfolio in SEC.ACC.MASTER file
                                            END ELSE
                                                FX.LIST = R.SC.POS.ASSET(SC.PAS.SECURITY.NO)
                                            END
                                            DONE.A.DELETE = @FALSE

                                            LOOP
                                                REMOVE OLD.FX.DEAL FROM FX.LIST SETTING MORE.FX
                                            WHILE OLD.FX.DEAL:MORE.FX
                                                LOCATE OLD.FX.DEAL IN R.CUSTOMER.FOREX<1> SETTING POS ELSE POS = 0
                                                    IF NOT(POS) OR (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' AND DO.TXN.DELETE) THEN
                                                        LOCATE OLD.FX.DEAL IN R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> SETTING FX.DEAL THEN
                                                            FOR YFXDEAL = 1 TO NO.FLDS
                                                                DEL R.SC.POS.ASSET(YFXDEAL)<1,FX.DEAL>
                                                            NEXT YFXDEAL
                                                            DONE.A.DELETE = @TRUE
                                                        END
                                                        IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' AND R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> NE '' THEN
                                                            GOSUB WRITE.SC.POS.ASSET ; *Write SC.POS.ASSET record
                                                        END
                                                    END

                                                REPEAT
                                                IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' ELSE
                                                    IF DONE.A.DELETE THEN
                                                        GOSUB STORE.ASSETS

                                                        IF R.SC.POS.ASSET(SC.PAS.SECURITY.NO) = '' THEN
                                                            CALL F.DELETE(FN.SC.POS.ASSET,K.SC.POS.ASSET)
                                                            IF DEL.ARRAY = '' THEN
                                                                DEL.ARRAY = K.SC.POS.ASSET
                                                            END ELSE
                                                                DEL.ARRAY := FM:K.SC.POS.ASSET
                                                            END
                                                        END
                                                    END
                                                END
                                            END
                                            IF DO.TXN.DELETE AND REV.FLAG AND R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> EQ '' THEN
                                                CALL F.DELETE(FN.SC.POS.ASSET,K.SC.VAL.POSITIONS)
                                                VAL.ERR = ''
                                                R.SC.VAL.POS = ''
                                                RETRY = ''; VAL.KEY = ''
                                                CALL F.READU(FN.SC.VAL.POSITIONS,SEC.ACC.NO,R.SC.VAL.POS,F.SC.VAL.POSITIONS,VAL.ERR,RETRY)
                                                IF R.SC.VAL.POS THEN
                                                    LOCATE K.SC.VAL.POSITIONS IN R.SC.VAL.POS<1> SETTING VAL.KEY THEN
                                                        DEL R.SC.VAL.POS<VAL.KEY>
                                                        IF R.SC.VAL.POS = '' THEN
                                                            CALL F.DELETE(FN.SC.VAL.POSITIONS,SEC.ACC.NO)
                                                        END ELSE
                                                            CALL F.WRITE(FN.SC.VAL.POSITIONS,SEC.ACC.NO,R.SC.VAL.POS)
                                                        END
                                                    END
                                                END ELSE
                                                    CALL F.RELEASE(FN.SC.VAL.POSITIONS,SEC.ACC.NO,F.SC.VAL.POSITIONS)
                                                END
                                            END
                                            IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' ELSE
                                                LOOP
                                                    REMOVE DEL.KEY FROM DEL.ARRAY SETTING MORE.DELS
                                                WHILE DEL.KEY:MORE.DELS
                                                    LOCATE DEL.KEY IN R.SC.VAL.POSITIONS<1> SETTING KEY.FOUND THEN
                                                        DEL R.SC.VAL.POSITIONS<KEY.FOUND>
                                                    END
                                                REPEAT      ;* CI_10007913 e
                                            END

                                            RELEASE F.SC.POS.ASSET,K.SC.POS.ASSET
                                            *
                                        END

                                        RETURN
*** </region>


                                        *-----------------------------------------------------------------------------

*** <region name= SPLIT.ONLINE.VAL.ID>
SPLIT.ONLINE.VAL.ID:
*** <desc>Split the incoming online valuation id in to portfolio id and transaction ids for processing </desc>

                                        SEC.ACC.NO = FIELD(ID.SEC.ACC.NO,'.',1)
                                        SC.POS.ASSET.KEY = FIELD(ID.SEC.ACC.NO,'*',1)
                                        OVF.LEN = LEN(ID.SEC.ACC.NO)
                                        OVF.DATA = FIELD(ID.SEC.ACC.NO,'*',2,OVF.LEN)
                                        RETURN
*** </region>


                                        *-----------------------------------------------------------------------------

*** <region name= UPDATE.SAM.VAL.AMT.AND.MARG.AMT>
UPDATE.SAM.VAL.AMT.AND.MARG.AMT:
*** <desc>To update Valuation amt and Margin Amt of the transaction to the portfolio in SEC.ACC.MASTER file </desc>

                                        IF DO.TXN.DELETE THEN
                                            IF OLD.SEC.CCY NE REF.CCY THEN
                                                CCY1 = OLD.SEC.CCY
                                                CCY2 = REF.CCY
                                                BASE.CURR = ''; EXCHANGE = '' ; SELL.AMT.SET = ''
                                                BUY.AMT = OLD.EST.VAL
                                                IF BUY.AMT THEN
                                                    GOSUB CONVERT.AMTS
                                                    OLD.EST.VAL = SELL.AMT
                                                END
                                                BUY.AMT = '' ; BASE.CURR = ''; EXCHANGE = ''
                                                BUY.AMT = OLD.MARG.VAL
                                                IF BUY.AMT THEN
                                                    GOSUB CONVERT.AMTS
                                                    OLD.MARG.VAL =  SELL.AMT
                                                END
                                                R.SEC.ACC.MASTER<SC.SAM.VALUATION.AMT> -= OLD.EST.VAL
                                                R.SEC.ACC.MASTER<SC.SAM.MARGIN.VALUE> -= OLD.MARG.VAL
                                            END ELSE
                                                R.SEC.ACC.MASTER<SC.SAM.VALUATION.AMT> -= OLD.EST.VAL
                                                R.SEC.ACC.MASTER<SC.SAM.MARGIN.VALUE> -= OLD.MARG.VAL
                                            END
                                        END ELSE
                                            IF CCY NE REF.CCY  THEN
                                                CCY1 = CCY
                                                CCY2 = REF.CCY
                                                BASE.CURR = ''; EXCHANGE = '' ; SELL.AMT.SET = ''
                                                BUY.AMT = ESTIMATION
                                                IF BUY.AMT THEN
                                                    GOSUB CONVERT.AMTS
                                                    ESTIMATION = SELL.AMT
                                                END
                                                BUY.AMT = ''; BASE.CURR = ''; EXCHANGE = ''
                                                BUY.AMT = MARGIN.VAL
                                                IF BUY.AMT THEN
                                                    GOSUB CONVERT.AMTS
                                                    MARGIN.VAL =  SELL.AMT
                                                END
                                                R.SEC.ACC.MASTER<SC.SAM.VALUATION.AMT> += ESTIMATION
                                                R.SEC.ACC.MASTER<SC.SAM.MARGIN.VALUE> += MARGIN.VAL
                                            END ELSE
                                                R.SEC.ACC.MASTER<SC.SAM.VALUATION.AMT> += ESTIMATION
                                                R.SEC.ACC.MASTER<SC.SAM.MARGIN.VALUE> += MARGIN.VAL
                                            END
                                        END
                                        CALL F.WRITE(FN.SEC.ACC.MASTER,SEC.ACC.NO,R.SEC.ACC.MASTER)
                                        RETURN
*** </region>
                                        *-----------------------------------------------------------------------------

*** <region name= UPDATE.OV.SC.VAL.POSITIONS>
UPDATE.OV.SC.VAL.POSITIONS:
*** <desc>Update SC.VAL.POSITIONS for online valuation </desc>

                                        IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') THEN
                                            IF DYN.R.SC.POS.ASSET<1,1> NE '' THEN
                                                VAL.ERR = ''
                                                R.SC.VAL.POS = ''
                                                RETRY = '' ; VAL.KEY = ''
                                                CALL F.READU(FN.SC.VAL.POSITIONS,SEC.ACC.NO,R.SC.VAL.POS,F.SC.VAL.POSITIONS,VAL.ERR,RETRY)
                                                LOCATE SC.POS.ASSET.KEY IN R.SC.VAL.POS<1> SETTING VAL.KEY THEN
                                                    CALL F.RELEASE(FN.SC.VAL.POSITIONS,SEC.ACC.NO,F.SC.VAL.POSITIONS)
                                                END ELSE
                                                    INS SC.POS.ASSET.KEY BEFORE R.SC.VAL.POS<VAL.KEY>
                                                    CALL F.WRITE(FN.SC.VAL.POSITIONS,SEC.ACC.NO,R.SC.VAL.POS)
                                                END
                                            END
                                        END
                                        RETURN
*** </region>


                                        *-----------------------------------------------------------------------------

*** <region name= WRITE.SC.POS.ASSET>
WRITE.SC.POS.ASSET:
*** <desc>Write SC.POS.ASSET record </desc>

                                        MATBUILD DYN.R.SC.POS.ASSET FROM R.SC.POS.ASSET
                                        CALL F.WRITE(FN.SC.POS.ASSET,K.SC.POS.ASSET,DYN.R.SC.POS.ASSET)

                                        RETURN
*** </region>

                                    END

