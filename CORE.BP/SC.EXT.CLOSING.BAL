* Version 22 07/06/01  GLOBUS Release No. 200511 21/10/05
*-----------------------------------------------------------------------------
* <Rating>-134</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE SC.EXT.CLOSING.BAL(SC.VAL.POSITIONS.ID)
*------------------------------------------------------------------
*  WRITTEN BY : A. KYRIACOU
*
*THE CLOSING BALANCE VALUE IS EXTRACTED FROM THE SECURITY POSITION FOR
*THE PURPOSE OF COMPUTING THE INVESTMENT ADVISORY CHARGES.
*
*------------------------------------------------------------------
*
* CHANGE CONTROL
* --------------
*
* 14/10/98 - G9801271
*            Use the factor for the calculation of the closing bal
*
* 19/10/01 - CI-10000352
*            Though CHG.INCLUDE.INT is set to YES in SC.PARAMETER, the
*            Safekeeping fees in not including the interest
*
* 16/01/02 - CI-10000779
*            Correction CD for CI-10000352
*
* 18/01/02 - CI-10000796
*            Locate statement amended for CI-10000779
*
* 10/08/02 - GLOBUS_EN_10000784
*            Add processing to handle part-paid & grouped shares/bonds
*            such as Telekurs Price Types 10, 11, 20 & 51.
*
* 22/10/02 - EN_10001374
*            Multi-Threading Enhancement for SC.EXT.CLOSING.BAL.
*            This program was called from SC.SAFE.ADV.CHG until the
*            enhancement of Multi-Threading. Now this is an individual
*            BATCH job now.
*
* 07/01/03 - EN_10001550
*            Enhancement to add Dividend Accruals in Valuation,
*            Performance and Fees.
*            The Market value is updated with Gross/Net
*            Dividend Accrual, based on the SAM parameter
*            setting for Dividend Accruals.
*
* 01/08/03 - CI_10011387
*            Zero posn in SAFEKEEP.CHARGE.DETAIL
*
* 04/11/03 - CI_10014338
*            Error in SAFEKEEP.CHARGE.DETAIL report.
*
*28/01/04 - EN_10002165
*             Conversion of Nominals to Local Currency
*
* 10/06/04 - CI_10020498
*            Whenever the ref ccy and Sec ccy are same and the setup
*            is Nominal Lcy the values are not populated correctly.
* 10/08/04 - CI_10021977
*            Record should be locked before update the file SCAC.EXTRACT.
*
* 16/12/04 - EN_10002382
*            SC Phase I Non stop Processing.
* 31/12/04 - CI_10026015
*            Accrued interest getting added when there are no
*            security holdings for one particular depository
*
* 28/01/05 - BG_100007968
*            Bug fixes for non stop processing.
*
* 05/10/05 - CI_10035251
*            Compiled due to changes in COMMON,LOAD and SELECT routine.
*
* 08/11/05 - GLOBUS_CI_10036183
*            Complete re-write for peroformance changes.
*
* 04/04/06 - EN_10002885
*            Removal of SCAC.EXTRACT
*
* 10/04/06 - CI_10040442
*            For Bonds when calculating the Market values the FACTOR is
*            being multiplied twice. There is no need to do this here
*            as the FACTOR is already included in calculation of ACCRUED.INTEREST.
*
* 09/05/06 - EN_10002900
*            Compiled due to changes in LOAD routine
*
* 30/10/07 - GLOBUS_EN_10003555 - dgearing@temenos.com
*            re-write to run off sc.val.positions
*            remove ext.by.sec as this is always true,
*
* 12/06/09 - GLOBUS_CI_10063628
*            Short positions are included in SAFECUSTODY.EXTRACT records even after
*            setting the field CHG.INCLUDE.SHORT to 'NO' in SC.PARAMETER.
*
* 13/07/09 - GLOBUS_CI_10064463 - dadkinson@temenos.com
*            HD0923626 - CS04UPG
*            Update extract files for zero/sold positions
*            Two passes now - Closed portfolios (daily) and
*            a month-end pass based on SC.VAL.POSITIONS.
*
* 01/09/10 - Enhancement:19113, Task:19176
*            Third Party Custody
*
* 02/05/11 - Enhancement - 90577 ; Task : 90582
*            For allowing inclusion of short positions for either of the fee types - Safekeeping or management.
*

********************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.SECURITY.MASTER
    $INSERT I_F.SEC.ACC.MASTER
    $INSERT I_F.SAFECUSTODY.EXTRACT
    $INSERT I_F.SECURITY.POSITION
    $INSERT I_F.PRICE.TYPE
    $INSERT I_F.PGM.FILE
    $INSERT I_F.FILE.CONTROL
    $INSERT I_F.SC.POS.ASSET
    $INSERT I_F.SC.PARAMETER
    $INSERT I_F.SC.SAFEKEEP.ACTIVITY
    $INSERT I_F.SUB.ASSET.TYPE          ;* CI-10000352 S/E
    $INSERT I_F.SAFECUSTODY.VALUES      ;* EN_10003555
    $INSERT I_F.STANDARD.SELECTION      ;* EN_10003555
    $INSERT I_SC.EXT.CLOSING.BAL.COMMON ;* EN_10001374 S-E
    $INSERT I_BATCH.FILES

*******************************************************************

    SEC.ACC = SC.VAL.POSITIONS.ID       ;* CI_10036183 s ; * EN_10003555 s

    GOSUB READ.SEC.ACC.MASTER

    IF WRITE.THE.EXTRACT THEN ;* EN_10003555 e
        GOSUB INITIALISE

        LOOP        ;* EN_10003555 s
            REMOVE SC.POS.ASSET.ID FROM R.SC.VAL.POSITIONS SETTING MORE.SPAS
        WHILE SC.POS.ASSET.ID:MORE.SPAS
            GOSUB PROCESS
        REPEAT      ;* EN_10003555 e

        GOSUB PROCESS.SOLD.POSITIONS

        GOSUB REASSIGN.VALUES

    END   ;* CI_10036183

    RETURN

*-----------------------------------------------------------------------------
INITIALISE:
* Save common variable before resetting them

    S.FUNCTION = V$FUNCTION
    S.APPLICATION = APPLICATION
    S.OPERATOR = OPERATOR
    S.FILE = F.FILE
    S.FILEUNAU = F.FILE$NAU
    S.FILEHIST = F.FILE$HIS

* These variables are set to be used by AUTH & UNAUTH.RECORD.WRITE
    OPERATOR = 'SYSTEM'
    APPLICATION ='SAFECUSTODY.EXTRACT'
    V = SC.CBL.AUDIT.DATE.TIME

* To set the T and N array for RECORD.WRITE routines
    MATPARSE F FROM SAVE.F    ;* CI_10036183 s
    MATPARSE T FROM SAVE.T
    MATPARSE N FROM SAVE.N

    F.FILE = F.SAFECUSTODY.EXTRACT
    F.FILE$NAU = F.SAFECUSTODY.EXTRACT$NAU
    F.FILE$HIS = F.SAFECUSTODY.EXTRACT$HIS
    LIVE.FILE = FN.SAFECUSTODY.EXTRACT
    UNAU.FILE = FN.SAFECUSTODY.EXTRACT$NAU
    HIST.FILE = FN.SAFECUSTODY.EXTRACT$HIS

    FILE.CLASS = R.FILE.CONTROL<EB.FILE.CONTROL.CLASS>
    PGM.TYPE = R.PGM.FILE<EB.PGM.TYPE>  ;* CI_10036183 e

* EN_10001550 - Start
    DIV.ACC.TYPE = '' ; ACCR.DIV.AMT = 0
* EN_10001550 - End

    R.SC.VAL.POSITIONS = ''   ;* EN_10003555 s
    YERR = ''
    CALL F.READ(FN.SC.VAL.POSITIONS,SC.VAL.POSITIONS.ID,R.SC.VAL.POSITIONS,F.SC.VAL.POSITIONS,YERR) ;* EN_10003555 e

    CCY.MKT = 1     ;* EN_10003555

    R.SAFE.EXTRACT.TODAY = ''

    RETURN

*-----------------------------------------------------------------------------
PROCESS:

    R.SC.POS.ASSET = ''       ;* EN_10003555 s
    YERR = ''
    CALL F.READ(FN.SC.POS.ASSET,SC.POS.ASSET.ID,R.SC.POS.ASSET,F.SC.POS.ASSET,YERR)

    SECURITY.NO.LIST = R.SC.POS.ASSET<SC.PAS.SECURITY.NO>
    NO.NOMINAL.LIST = R.SC.POS.ASSET<SC.PAS.NO.NOMINAL>
    ESTIMATION.LIST = R.SC.POS.ASSET<SC.PAS.ESTIMATION>
    DEPOSITORY.LIST = R.SC.POS.ASSET<SC.PAS.DEPOSITORY>
    SCPA.APPLICATION.LIST = R.SC.POS.ASSET<SC.PAS.APPLICATION>
    ORIG.ACCR.DIV.LIST = R.SC.POS.ASSET<SC.PAS.ORIG.ACCR.DIV>
    NET.ACCR.DIV.LIST = R.SC.POS.ASSET<SC.PAS.NET.ACCR.DIV>
    ACCRUED.INT.LIST = R.SC.POS.ASSET<SC.PAS.ACCRUED.INT>
    SECURITY.CCY.LIST = R.SC.POS.ASSET<SC.PAS.SECURITY.CCY>
    EXT.CUSTODIAN.LIST = R.SC.POS.ASSET<SC.PAS.EXT.CUSTODIAN>
    LOOP
        REMOVE SECURITY.NO FROM SECURITY.NO.LIST SETTING MORE.SECS
        REMOVE NO.NOMINAL FROM NO.NOMINAL.LIST SETTING DUMMY
        REMOVE ESTIMATION FROM ESTIMATION.LIST SETTING DUMMY
        REMOVE DEPOSITORY FROM DEPOSITORY.LIST SETTING DUMMY
        REMOVE SCPA.APPLICATION FROM SCPA.APPLICATION.LIST SETTING DUMMY
        REMOVE ORIG.ACCR.DIV FROM ORIG.ACCR.DIV.LIST SETTING DUMMY
        REMOVE NET.ACCR.DIV FROM NET.ACCR.DIV.LIST SETTING DUMMY
        REMOVE ACCRUED.INT FROM ACCRUED.INT.LIST SETTING DUMMY
        REMOVE SECURITY.CCY FROM SECURITY.CCY.LIST SETTING DUMMY
        REMOVE EXT.CUSTODIAN FROM EXT.CUSTODIAN.LIST SETTING DUMMY
    WHILE SECURITY.NO:MORE.SECS
        IF EXT.CUSTODIAN THEN
            CONTINUE
        END
        IF SCPA.APPLICATION = 'SC' THEN
            GOSUB READ.SECURITY.MASTER  ;* Read security.master and get safe custody code
        END ELSE
            * check for other products inclusion in safe custody fees
            CALL SC.EXT.VALIDATE.OTHER.ASSETS(R.SAFECUSTODY.VALUES,SCPA.APPLICATION,SECURITY.NO,SAFE.CUSTODY.CODE)
            PRICE.CCY = SECURITY.CCY
            LAST.PRICE = ''
        END

        IF SAFE.CUSTODY.CODE THEN
            GOSUB CALC.CLOSE.BAL.VALUE
            GOSUB UPDATE.CBL.REC
        END
    REPEAT          ;* EN_10003555 e

    RETURN

*-----------------------------------------------------------------------------
CALC.CLOSE.BAL.VALUE:

    CLOSING.BAL.VAL = ESTIMATION        ;* EN_10003555
    IF CLOSING.BAL.VAL # 0 THEN         ;* CI_10026015
        * EN_10001550 - Start
        IF DIV.ACC.TYPE = 'GROSS' THEN
            ACCR.DIV.AMT = ORIG.ACCR.DIV          ;* EN_10003555
        END
        IF DIV.ACC.TYPE = 'NET' THEN
            ACCR.DIV.AMT = NET.ACCR.DIV ;* EN_10003555
        END
        IF ACCR.DIV.AMT THEN
            CLOSING.BAL.VAL += ACCR.DIV.AMT
        END
        * EN_10001550 - End
        IF R.SC.PARAMETER<SC.PARAM.CHG.INCLUDE.INT> = 'YES' THEN      ;* CI-10000352 S
            CLOSING.BAL.VAL = CLOSING.BAL.VAL + ACCRUED.INT ;* CI-10000779 E ; * EN_10003555
        END         ;* CI-10000352 E
        * GB9801271
    END   ;* CI_10026015

* Convert Amount from Price currency to Local currency
    IF LCCY <> PRICE.CCY THEN
        BAL.LOCAL.CCY = ''
        D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ;
        CALL EXCHRATE (CCY.MKT, PRICE.CCY, CLOSING.BAL.VAL, LCCY, BAL.LOCAL.CCY,D1,D2,D3,D4,RET.CODE)
        IF ETEXT <> "" THEN
            TEXT = ETEXT ; GOSUB FATAL
        END
        EXCH.RATE = D2
    END ELSE
        TMP.AMT = CLOSING.BAL.VAL
        CALL SC.FORMAT.CCY.AMT(LCCY,TMP.AMT)
        BAL.LOCAL.CCY = TMP.AMT
        EXCH.RATE = 1
    END
    CLOSING.NOM.LCY = NO.NOMINAL        ;* EN_10003555

    DEPO.SEC = DEPOSITORY:'.':SECURITY.NO
    LOCATE DEPO.SEC IN R.SAFE.EXTRACT.TODAY<1> SETTING FOUND ELSE
        R.SAFE.EXTRACT.TODAY<-1> = DEPO.SEC
    END

    RETURN

*-----------------------------------------------------------------------------
UPDATE.CBL.REC:

* Next condition added GB0700023
    IF R.SC.PARAMETER<SC.PARAM.CHG.INCLUDE.SHORT> EQ 'YES' OR R.SC.PARAMETER<SC.PARAM.CHG.INCLUDE.SHORT> EQ 'SAFE' ELSE
        IF BAL.LOCAL.CCY LE 0 THEN
            BAL.LOCAL.CCY = 0
            CLOSING.BAL.VAL = 0
        END
    END
    CBL.KEY = SEC.ACC:'.':DEPOSITORY:'.'          ;* EN_10003555
    CBL.KEY := SECURITY.NO    ;* EN_10003555
    NEW.REC = 0
    CALL F.READ(FN.SAFECUSTODY.EXTRACT,CBL.KEY,R.CBL,F.SAFECUSTODY.EXTRACT,YERR)
    IF YERR NE '' THEN
        NEW.REC = 1
        R.CBL = ''
        R.CBL<SC.CBL.CUSTOMER> = FIELD(SEC.ACC,'-',1)
        R.CBL<SC.CBL.DEPOSITORY> = DEPOSITORY     ;* EN_10003555
        R.CBL<SC.CBL.PORTFOLIO> = SEC.ACC         ;* EN_10002885
        R.CBL<SC.CBL.SECURITY.CODE> = SECURITY.NO ;* EN_10003555
        R.CBL<SC.CBL.PRICE.CURRENCY> = PRICE.CCY
        R.CBL<SC.CBL.SECURITY.CCY> = SECURITY.CCY ;* EN_10003555 S
        R.CBL<SC.CBL.PRODUCT> = SCPA.APPLICATION  ;* EN_10003555 E
    END

* SET ID.OLD AND R.OLD FOR THE RECORD WRITE ROUTINES
    MAT R.OLD = ''
    ID.OLD = ''
    R.CBL.OLD = ''  ;* EN_10003555
    IF NOT(NEW.REC) THEN
        R.CBL.OLD = R.CBL     ;* EN_10003555
        MATPARSE R.OLD FROM R.CBL       ;* CI_10036183
        ID.OLD = CBL.KEY:';':R.CBL<SC.CBL.CURR.NO>
    END

* Update record with current balance and with last price
    R.CBL<SC.CBL.ACT.CLOSING.NOM> = NO.NOMINAL    ;* EN_10003555
*EN_10002165 Start
    IF LCCY <> SECURITY.CCY THEN        ;* EN_10003555
        ACT.CLOSING.NOM.LCY = ''
        D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ;
        CALL EXCHRATE (CCY.MKT, PRICE.CCY, NO.NOMINAL, LCCY, ACT.CLOSING.NOM.LCY, D1,D2,D3,D4,RET.CODE)       ;* EN_10003555
        IF ETEXT <> "" THEN
            TEXT = ETEXT ; GOSUB FATAL
        END
    END ELSE
        TMP.AMT = NO.NOMINAL  ;*CI_10020498 S/E ; * EN_10003555
        CALL SC.FORMAT.CCY.AMT(LCCY,TMP.AMT)
        ACT.CLOSING.NOM.LCY = TMP.AMT
    END
    R.CBL<SC.CBL.ACT.CL.NOM.LCY> = ACT.CLOSING.NOM.LCY
*EN_10002165 End
    R.CBL<SC.CBL.MARKET.PRICE> = LAST.PRICE
    R.CBL<SC.CBL.PRICE.CCY.XRATE> = EXCH.RATE
    R.CBL<SC.CBL.ACT.MRKT.VAL.LCY> = BAL.LOCAL.CCY
    R.CBL<SC.CBL.ACT.MRKT.VAL.SCY> = CLOSING.BAL.VAL        ;* EN_10003555
    LOCATE TODAY IN R.CBL<SC.CBL.EXT.DATE,1> BY 'AR' SETTING POS ELSE
        INS TODAY BEFORE R.CBL<SC.CBL.EXT.DATE,POS>
        INS 0 BEFORE R.CBL<SC.CBL.MARKET.VAL.LCY,POS>
        INS 0 BEFORE R.CBL<SC.CBL.CLOSING.NOM.LCY,POS>
        INS 0 BEFORE R.CBL<SC.CBL.MARKET.VAL.SCY,POS>       ;* EN_10003555
    END
    AMT = R.CBL<SC.CBL.MARKET.VAL.LCY,POS> + BAL.LOCAL.CCY
    CALL SC.FORMAT.CCY.AMT(LCCY,AMT)
    R.CBL<SC.CBL.MARKET.VAL.LCY,POS> = AMT
    AMT = R.CBL<SC.CBL.CLOSING.NOM.LCY,POS> + CLOSING.NOM.LCY
    CALL SC.FORMAT.CCY.AMT(LCCY,AMT)
    R.CBL<SC.CBL.CLOSING.NOM.LCY,POS> = AMT
*EN_10002165 Start
    IF LCCY <> SECURITY.CCY THEN        ;* EN_10003555
        CLOSING.NOM.IN.LCY = ''
        D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ;
        CALL EXCHRATE (CCY.MKT, PRICE.CCY, AMT, LCCY, CLOSING.NOM.IN.LCY, D1,D2,D3,D4,RET.CODE)
        IF ETEXT <> "" THEN
            TEXT = ETEXT ; GOSUB FATAL
        END
    END ELSE
        CLOSING.NOM.IN.LCY = AMT
    END
    R.CBL<SC.CBL.CL.NOM.IN.LCY,POS>= CLOSING.NOM.IN.LCY
    AMT = R.CBL<SC.CBL.MARKET.VAL.SCY,POS> + CLOSING.BAL.VAL          ;* EN_10003555 S
    CALL SC.FORMAT.CCY.AMT(SECURITY.CCY,AMT)
    R.CBL<SC.CBL.MARKET.VAL.SCY,POS> = AMT        ;* EN_10003555 E
*EN_10002165 End
* GB9901400 S
** Update the month's average figures
    CBL.ACT.KEY = CBL.KEY:".":TODAY[1,6]
    CALL F.READ(FN.SC.SAFEKEEP.ACTIVITY, CBL.ACT.KEY, R.CBL.ACT,F.SC.SAFEKEEP.ACTIVITY,READ.ERR)
    IF NOT(READ.ERR) THEN
        *EN_10002165 Start
        CL.DT.CNT = DCOUNT(R.CBL<SC.CBL.EXT.DATE>,VM)
        CL.DAY.CNT = DCOUNT(R.CBL.ACT<SSA.DAY.NO>,VM)
        R.CBL<SC.CBL.AVG.CLOSING.NOM,CL.DT.CNT> = R.CBL.ACT<SSA.AVG.CLOSING.NOM,CL.DAY.CNT>
        R.CBL<SC.CBL.AVG.AST.BAL.LCY,CL.DT.CNT> = R.CBL.ACT<SSA.AVG.AST.BAL.LCY,CL.DAY.CNT>
        R.CBL<SC.CBL.AVG.CL.NOM.LCY,CL.DT.CNT> = R.CBL.ACT<SSA.AVG.CL.NOM.LCY,CL.DAY.CNT>
        R.CBL<SC.CBL.AVG.AST.BAL.SCY,CL.DT.CNT> = R.CBL.ACT<SSA.AVG.AST.BAL.SCY,CL.DAY.CNT>         ;* EN_10003555
        *EN_10002165 End
    END
* GB9901400 E

* STORE THE NAU RECORD IF THERE IS ONE
    CALL F.READ(FN.SAFECUSTODY.EXTRACT$NAU,CBL.KEY,R.NAU,F.SAFECUSTODY.EXTRACT$NAU,YERR)  ;* CI_10036183
    IF YERR NE '' THEN
        R.NAU = ''
    END

* UNAUTH & AUTH.RECORD.WRITE routines are used to maintain the history
    YWRITE = 0
    MATPARSE R.NEW FROM R.CBL
* compare the dynamic arrays rather than a field by field compare of
* r.new & r.old, this is exactly the same, but probably quicker!
    IF R.CBL NE R.CBL.OLD THEN          ;* EN_10003555 s
        YWRITE = 1
    END   ;* EN_10003555 e

    IF YWRITE THEN
        V$FUNCTION = "I"
        ID.NEW = CBL.KEY
        END.ERROR = ""
        CALL UNAUTH.RECORD.WRITE
        V$FUNCTION = "A"
        CALL AUTH.RECORD.WRITE
    END

* Write back the NAU record with 'HLD' status
    IF R.NAU THEN
        R.NAU<SC.CBL.RECORD.STATUS> = 'IHLD'
        CALL F.WRITE(UNAU.FILE,CBL.KEY,R.NAU)
    END

    RETURN

*-----------------------------------------------------------------------------
REASSIGN.VALUES:

    V$FUNCTION = S.FUNCTION
    OPERATOR = S.OPERATOR
    APPLICATION = S.APPLICATION
    F.FILE = S.FILE
    F.FILE$NAU = S.FILEUNAU
    F.FILE$HIS = S.FILEHIST

    RETURN

*-----------------------------------------------------------------------------
FATAL:

    CALL FATAL.ERROR('SC.EXT.CLOSING.BAL')

    RETURN

*-----------------------------------------------------------------------------
*** <region name= READ.SEC.ACC.MASTER>
READ.SEC.ACC.MASTER:
*** <desc>Read sec.acc.master record and set dependent variables</desc>
* EN_10003555 new subroutine

    IF CONTROL.LIST<1,1> = 'CLOSED' THEN
        WRITE.THE.EXTRACT = @TRUE ;* This SAM has been closed today and we're on the first pass
    END ELSE
        WRITE.THE.EXTRACT = @FALSE
    END

    CALL F.READ(FN.SEC.ACC.MASTER,SEC.ACC,R.SAM,F.SEC.ACC.MASTER,YERR)
    DIV.ACC.TYPE = R.SAM<SC.SAM.DIV.ACCR.TYPE>    ;* EN_10001550

    BEGIN CASE
        CASE YERR NE ''
            * read failed, so we're not going to create the extract records

        CASE R.SAM<SC.SAM.DEALER.BOOK>
            * Dealer book, so we're not going to create the extract records

        CASE R.SAM<SC.SAM.PORTFOLIO.FEES> = 'NONE'
            * no portfolio fees, so we're not going to create the extract records

            * Check for Terminated Customers
        CASE R.SAM<SC.SAM.CLOSURE.DATE> AND R.SAM<SC.SAM.CLOSURE.DATE> < TODAY
            * closed on a previous day, so we're not going to create the extract records

        CASE 1
            LOCATE SEC.ACC IN TERM.ACCTS<1> SETTING POS ELSE
                * we should create the extract records
                WRITE.THE.EXTRACT = @TRUE
            END
    END CASE        ;* CI_10036183 e ; * EN_10003555 e

    RETURN
*** </region>

*-----------------------------------------------------------------------------
*** <region name= READ.SECURITY.MASTER>
READ.SECURITY.MASTER:
*** <desc>Read security.master and get safe custody code</desc>
* EN_10003555 new subroutine

    R.SCM = ''
    CALL CACHE.READ('F.SECURITY.MASTER',SECURITY.NO,R.SCM,YERR)       ;* CI_10036183
    SAFE.CUSTODY.CODE = (R.SCM<SC.SCM.SAFE.CUSTODY.CODE> = 'Y')       ;* EN_10003555
    LAST.PRICE = R.SCM<SC.SCM.LAST.PRICE>
    PRICE.CCY = R.SCM<SC.SCM.PRICE.CURRENCY>

    RETURN
*** </region>

*-----------------------------------------------------------------------------
*** <region name= PROCESS.SOLD.POSITIONS>
*** <desc>PROCESS.SOLD.POSITIONS </desc>
PROCESS.SOLD.POSITIONS:

    SOLD.POS = SEC.ACC
    R.SOLD.POS = ''
    READ.ERROR = ''
    CALL F.READ(FN.SC.SAFEKEEP.ACTIVITY.WRK,SOLD.POS,R.SOLD.POS,F.SC.SAFEKEEP.ACTIVITY.WRK,READ.ERROR)
    IF READ.ERROR EQ '' THEN
        LOOP
            REMOVE DEPO.SEC FROM R.SOLD.POS SETTING FOUND
        WHILE DEPO.SEC
            LOCATE DEPO.SEC IN R.SAFE.EXTRACT.TODAY<1> SETTING SAFE.FOUND ELSE
                DEPOSITORY = FIELD(DEPO.SEC,'.',1)
                SECURITY.NO = FIELD(DEPO.SEC,'.',2)
                GOSUB READ.SECURITY.MASTER  ;* Read security.master and get safe custody code
                SECURITY.CCY = R.SCM<SC.SCM.SECURITY.CURRENCY>
                SCPA.APPLICATION = 'SC'
                CLOSING.BAL.VAL = 0
                BAL.LOCAL.CCY = 0
                CLOSING.NOM.LCY = 0
                NO.NOMINAL = 0
                EXCH.RATE = 1
                GOSUB UPDATE.CBL.REC
            END
        REPEAT
    END

    RETURN

*** </region>

    END

