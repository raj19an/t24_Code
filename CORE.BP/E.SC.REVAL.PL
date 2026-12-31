*-----------------------------------------------------------------------------
* <Rating>-32</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.SC.REVAL.PL
*---------------------------------------------------------------
*              WRITTEN BY : S.GANAPATHY
*   SUBROUTINE TO CALCULATE UNREALIZED PROFIT
*
*-----------------------------------------------------------------------------
*** <region name= Modification History>
*** <desc>Modification History </desc>
* M O D I F I C A T I O N S
*-----------------------------------------------------------------------------
*
* 18/07/02 - GLOBUS_EN_10000784
*            Add processing to handle part-paid & grouped shares/bonds such as
*            Telekurs Price Types 10, 11, 20 & 51.
*
* 25/11/08 - GLOBUS_BG_10020996 - dgearing@temenos.com
*            Replace read with f.read or cache.read
*---------------------------------------------------------------
*** </region>
*** <region name= Inserts>
*** <desc>Inserts </desc>
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.SC.TRADING.POSITION
    $INSERT I_F.SECURITY.MASTER
    $INSERT I_F.PRICE.TYPE
*** </region>
*
    F.SECURITY.MASTER = ''
    CALL OPF('F.SECURITY.MASTER',F.SECURITY.MASTER)
*
    SEC.CODE = FIELD(ID,'.',2)
    NOMINAL = R.RECORD<SC.TRP.CURRENT.POSITION>
    POS.COST = R.RECORD<SC.TRP.CUR.COST.POSITION>
*
    CALL F.READ('F.SECURITY.MASTER',SEC.CODE,R.SM,F.SECURITY.MASTER,ER) ; * BG_100020996
    IF ER NE '' THEN ; * BG_100020996
        TEXT = 'RECORD ':SEC.CODE:' NOT FOUND IN F.SECURITY.MASTER'
        GOSUB FATAL ; * BG_100020996
    END
    PRICE.TYPE = R.SM<SC.SCM.PRICE.TYPE>
    PRICE.CCY = R.SM<SC.SCM.PRICE.CURRENCY>
    SEC.CCY = R.SM<SC.SCM.SECURITY.CURRENCY>
    REVAL.PRICE = R.SM<SC.SCM.LAST.PRICE>
*
    IF REVAL.PRICE THEN
        CALL CACHE.READ('F.PRICE.TYPE',PRICE.TYPE,R.PRICE,ER) ; * BG_100020996
        IF ER NE '' THEN ; * BG_100020996
            TEXT = 'RECORD ':PRICE.TYPE:' NOT FOUND IN F.PRICE.TYPE'
            GOSUB FATAL ; * BG_100020996
        END

        * EN_10000784 S

        IF NOT(R.SM<SC.SCM.NOMINAL.FACTOR>) THEN
            MUL.FACTOR = R.PRICE<SC.PRT.MULTIPLY.FACTOR>
        END ELSE
            IF R.SM<SC.SCM.FACTOR.TYPE> = "DIVIDE" THEN
                MUL.FACTOR = 1 / R.SM<SC.SCM.NOMINAL.FACTOR>
            END ELSE
                MUL.FACTOR = R.SM<SC.SCM.NOMINAL.FACTOR>
            END
        END
        * EN_10000784 E

        PERCENT = R.PRICE<SC.PRT.PERCENTAGE>
        IF PERCENT = 'Y' THEN
            PRICE.FAC = MUL.FACTOR/100
        END ELSE
            PRICE.FAC = MUL.FACTOR
        END
        REVAL.COST = NOMINAL * REVAL.PRICE * PRICE.FAC
        IF PRICE.CCY NE SEC.CCY THEN
            AMT.PCY = REVAL.COST
            AMT.SCY = ''
            EX.RATE = ''
            Y1 = '' ; Y2 = '' ; Y3 = '' ; ETEXT = '' ; RT.CODE = ''
            CCY.MKT =1
            CALL EXCHRATE(CCY.MKT,PRICE.CCY,AMT.PCY,SEC.CCY,AMT.SCY,Y1,EX.RATE,Y2,Y3,RT.CODE)
            IF ETEXT THEN
                TEXT = ETEXT
                GOSUB FATAL ; * BG_100020996
            END
            REVAL.COST = AMT.SCY
        END
        REVAL.PL = REVAL.COST - POS.COST
    END ELSE
        REVAL.PL = ''
    END
*
    CALL SC.FORMAT.CCY.AMT(R.RECORD<SC.TRP.SECURITY.CCY>,REVAL.PL)
    O.DATA = REVAL.PL
*
    RETURN
*
*-----
FATAL:
*-----
    CALL FATAL.ERROR('E.SC.REVAL.PL')
    END
