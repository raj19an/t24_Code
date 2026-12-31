*-----------------------------------------------------------------------------
* <Rating>450</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.CASH.FLOW.PROJ.COUPON.MP(START.DATE,END.DATE,OFF.PA,CUS.PA,RETURN.ARRAY,R.SAM,CF.TYPE.1)
*-----------------------------------------------------------------------------
* This routine capture the Future Cash Flow for the Coupon and Redemption.
* The forecast cash flow calculate based on the SC.POS.ASSET and SECURITY.MASTER record.
* To avoid the direct selection from SC.POS.ASSET. Use SC.VAL.POSITIONS concat file to get 
* SC.POS.ASSET id. To avoid the Zero Nominal Coupon and Redemption.
*------------------------------------------------------------------------------
* Modification History:
***********************
*
*-----------------------------------------------------------------------------

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.SECURITY.MASTER
    $INSERT I_F.SC.POS.ASSET
    $INSERT I_F.SEC.ACC.MASTER
    $INSERT I_F.USER

    $INSERT I_DAS.COMMON
    $INSERT I_DAS.SC.POS.ASSET
    $INSERT I_DAS.SECURITY.MASTER

    GOSUB INITIALISE

    IF CUS.PA THEN
        R.SC.VAL.POSITIONS = ''
        CALL F.READ(FN.SC.VAL.POSITIONS,CUS.PA,R.SC.VAL.POSITIONS,F.SC.VAL.POSITIONS,ERR.SC)
        SPA.LIST = R.SC.VAL.POSITIONS
        GOSUB PROCESS.RECORD.CUSTOMER
    END

    RETURN
*----------------------------------------------------------------------------
*** <region name=INITIALISE>
INITIALISE:
***********
* To initilase the Variable.

    ACC = "C" ; CFR.COUNT = ""
    F.SECURITY.MASTER = "F.SECURITY.MASTER" ; SECURITY.MASTER = ""
    CALL OPF(F.SECURITY.MASTER,SECURITY.MASTER)
    F.SC.POS.ASSET = "F.SC.POS.ASSET" ; FP.SPA = ""
    CALL OPF(F.SC.POS.ASSET,FP.SPA)
    T.CUSTOMER = "" ; T.VALUE.DATE = "" ; T.CURRENCY = "" ;
    T.AMOUNT = "" ; T.DESCRIPTION = "" ; T.REFERENCE = "" ;
    T.PORTFOLIO.NO = "" ; T.START.DATE = "" ; T.END.DATE="" ;
    T.DEPT.ACCT = "" ; SEC.NAME = "" ; ID.SEC = "" ;
    INST.NO = '' ; CF.TYPE = ''
    PORT.REF.CCY= R.SAM<SC.SAM.REFERENCE.CURRENCY>
    PORT.CURR = R.SAM<SC.SAM.VALUATION.CURRENCY>
    CF.TYPE = 'Coupon'

    FN.SC.VAL.POSITIONS = 'F.SC.VAL.POSITIONS'
    F.SC.VAL.POSITIONS = ''
    CALL OPF(FN.SC.VAL.POSITIONS,F.SC.VAL.POSITIONS)


    RETURN
*** </region>
*----------------------------------------------------------------------------
*** <region name=PROCESS.RECORD.CUSTOMER>
PROCESS.RECORD.CUSTOMER:
************************
* Processing the Particular Portfolio.

    T.PORTFOLIO.NO = CUS.PA
    LOOP
        SPA.ID = ""
        REMOVE SPA.ID FROM SPA.LIST SETTING FLAG.SPA
    WHILE SPA.ID : FLAG.SPA
        CUS.PORT = FIELD(SPA.ID,".",1)
        SPA.REC = ""
* To get the SC.POS.ASSET record.
        CALL F.READ(F.SC.POS.ASSET,SPA.ID,SPA.REC,FP.SPA,ERR1)
        SEC.NO.LIST = "" ; NOMINAL.LIST = "" ; EST.INCOME.LIST = "" ;
        SEC.CCY.LIST = ""
        SEC.NO.LIST = SPA.REC<SC.PAS.SECURITY.NO>
        NOMINAL.LIST = SPA.REC<SC.PAS.NO.NOMINAL>
        ESTIMATION.LIST = SPA.REC<SC.PAS.ESTIMATION>
        EST.INCOME.LIST = SPA.REC<SC.PAS.ESTIMTED.INCOME>
        SEC.CCY.LIST = SPA.REC<SC.PAS.SECURITY.CCY>
        GOSUB PROCESS.RECORD.SPA
    REPEAT
    RETURN
*** </region>
*----------------------------------------------------------------------------
*** <region name=PROCESS.RECORD.SPA>
PROCESS.RECORD.SPA:
*******************
    SEC.NUM = DCOUNT(SEC.NO.LIST,VM)
    FOR I = 1 TO SEC.NUM
        GOSUB PROCESS.SEC.NUM
    NEXT I
    RETURN
*** </region>
*----------------------------------------------------------------------------
*** <region name=PROCESS.SEC.NUM>
PROCESS.SEC.NUM:
****************
* To Processing the Security wise Coupon and Redemption.

    ID.SEC = SEC.NO.LIST<1,I>
    SM.REC = ""
    CALL F.READ(F.SECURITY.MASTER,SEC.NO.LIST<1,I>,SM.REC,SECURITY.MASTER,ERR2)
    IF SM.REC THEN
        IF SM.REC<SC.SCM.BOND.OR.SHARE> EQ 'B' THEN
            SEC.NAME = SM.REC<SC.SCM.SHORT.NAME,LNGG>
            NO.PAYMENT = SM.REC<SC.SCM.NO.OF.PAYMENTS>
            INT.PAY.DATE = SM.REC<SC.SCM.INT.PAYMENT.DATE>

* To Identify the Coupon Payment.

            IF INT.PAY.DATE GE START.DATE AND INT.PAY.DATE LE END.DATE THEN
                T.VALUE.DATE = INT.PAY.DATE
                T.CURRENCY = SEC.CCY.LIST<1,I>
                NOMINAL = NOMINAL.LIST<1,I>
*                 T.AMOUNT = EST.INCOME.LIST<1,I> / NO.PAYMENT

* Missing Coupon and Redemption

                TRADE.DATE = INT.PAY.DATE
                INTEREST.RATE = SM.REC<SC.SCM.INTEREST.RATE,1>
                INTEREST.DAY.BASIS = SM.REC<SC.SCM.INTEREST.DAY.BASIS>
                PRICE  = ''
                INTEREST.DAYS = '' ; INTEREST.AMT = '' ; YEAR.DAYS = '' ; CUM.EX.DIV = '' ; SAM.ID = '' ; CAP.RATE = "" ; CAP.AMT = "" ;GROSS.INT.AMT = ''
                TOTAL.NOMINAL = NOMINAL
                IF TOTAL.NOMINAL NE '0' THEN
                    SECURITY.ID = SEC.NO.LIST<1,I>
                    DATE.FROM = SM.REC<SC.SCM.ACCRUAL.START.DATE>
                    DATE.TO = TRADE.DATE
                    CALL SC.CALC.INT.AMT(TOTAL.NOMINAL,DATE.FROM,DATE.TO,TRADE.DATE,INTEREST.RATE,INTEREST.DAY.BASIS,SECURITY.ID,INTEREST.DAYS,INTEREST.AMT,YEAR.DAYS,CUM.EX.DIV,SAM.ID,CAP.RATE,CAP.AMT,PRICE,GROSS.INT.AMT)
                    T.AMOUNT =  DROUND(GROSS.INT.AMT,2)
* Missing Coupon and Redemption
                    T.DESCRIPTION = SEC.NAME
                    INST.COUNT = DCOUNT(SM.REC<SC.SCM.ALT.SECURITY.ID>,VM)
                    FOR I.COUNT = 1 TO INST.COUNT
                        INST.ID = SM.REC<SC.SCM.ALT.SECURITY.ID,I.COUNT>
                        IF INST.ID EQ "ISIN" THEN
                            INST.NO = SM.REC<SC.SCM.ALT.SECURITY.NO,I.COUNT>
                        END
                    NEXT I.COUNT
                    IF INST.NO EQ '' THEN
                        INST.NO = ID.SEC
                    END
                    CF.TYPE = 'COUPON'
                    GOSUB NEW.BUILD.CFR
                END
            END
* To identify the Redemption Payment.
            NOMINAL = NOMINAL.LIST<1,I>

            IF NOMINAL NE '0' THEN
                PAY.DATE = SM.REC<SC.SCM.MATURITY.DATE>
                IF PAY.DATE GE START.DATE AND PAY.DATE LE END.DATE THEN
                    T.VALUE.DATE = PAY.DATE
                    T.CURRENCY = SEC.CCY.LIST<1,I>
                    T.AMOUNT = NOMINAL.LIST<1,I>
                    T.AMOUNT = ESTIMATION.LIST<1,I>
                    T.DESCRIPTION = SEC.NAME

                    CF.TYPE = 'REDEMPTION'
                    GOSUB NEW.BUILD.CFR
                END
            END
        END
    END
    RETURN
*** </region>
*----------------------------------------------------------------------------
*** <region name=NEW.BUILD.CFR>
NEW.BUILD.CFR:
**************
    IF CF.TYPE.1 EQ '' THEN
        SES.AMOUNT= ''
        FX.RATE = ''
        EXCH.RATE =''
        CALL EXCHRATE(1,T.CURRENCY,T.AMOUNT,PORT.REF.CCY,SES.AMOUNT,"",EXCH.RATE,DIFF,"","")
        AMT.REF.CCY = SES.AMOUNT
        FX.RATE = EXCH.RATE
        RETURN.ARRAY<-1> = T.CURRENCY:'*':T.VALUE.DATE:'*':INST.NO:'*':T.PORTFOLIO.NO:'*':PORT.CURR:'*':NOMINAL:'*':CF.TYPE:'*':T.AMOUNT:'*':FX.RATE:'*':AMT.REF.CCY:'*':T.DESCRIPTION:'*':' '
    END ELSE
        IF CF.TYPE EQ CF.TYPE.1 THEN
            SES.AMOUNT= ''
            FX.RATE = ''
            EXCH.RATE =''
            CALL EXCHRATE(1,T.CURRENCY,T.AMOUNT,PORT.REF.CCY,SES.AMOUNT,"",EXCH.RATE,DIFF,"","")
            AMT.REF.CCY = SES.AMOUNT
            FX.RATE = EXCH.RATE
            RETURN.ARRAY<-1> = T.CURRENCY:'*':T.VALUE.DATE:'*':INST.NO:'*':T.PORTFOLIO.NO:'*':PORT.CURR:'*':NOMINAL:'*':CF.TYPE:'*':T.AMOUNT:'*':FX.RATE:'*':AMT.REF.CCY:'*':T.DESCRIPTION:'*':' '
        END
    END
*** </region>
*fin
    RETURN
END
