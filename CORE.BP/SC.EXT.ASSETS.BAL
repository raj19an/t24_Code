* Version 12 31/05/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>-54</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE SC.EXT.ASSETS.BAL(REC.ID)
*-----------------------------------------------------------------------------
* THE NET ASSET BALANCE IS EXTRACTED FROM THE F.SC.POS.ASSET FOR
* THE PURPOSE OF COMPUTING THE INVESTMENT ADVISORY CHARGES.
*
* ON THE LAST WORKING DAY OF THE MONTH THE ASSET BALANCES ARE EXTRACTED
* FOR ALL THE SECURITY ACCOUNTS.
* OTHERWISE THE EXTRACTION IS DONE ONLY FOR THE TERMINATED ACCOUNTS
* IF THERE ARE ANY.
*
* WRITTEN BY  : A. KYRIACOU
* DATE        : 20/07/92
*-----------------------------------------------------------------------------
*** <region name= MODIFICATION.HISTORY>
*** <desc>Modification History</desc>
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
* 06/06/00 - GB0001403
*            Performance issues. SEC.ACC.MASTER being read
*            multiple times for no reason.
*
* 11/10/01 - EN_10001372
*            Multi-Threading Enhancement for SC.EXT.ASSETS.BAL.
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
* 11/12/03 - CI_10014084
*          - Advisory fees calculation
*          - Changes introduced for Mgmt. fees calculation for
*          - Broken period
*
* 28/01/04 - EN_10002165
*            Conversion of Nominals to Local Currency.
* 02/04/04 - CI_10018689
*            Reversal of  CI_10014084
* 16/09/04 - BG_100007251
*            Routine change to handle when sold securities during
*            mid month
*
* 25/02/05 - CI_10027792
*            SC.ASSET.BAL not updated when position is closed in midmonth
* 29/08/05 - CI_10034002
*            Incorrect updation of NOMINAL.LCY in  SC.ADVISORY.CHG
*
* 05/10/05 - CI_10035251
*            Compiled due to changes in COMMON,LOAD and SELECT routine.
*
* 24/03/06  - EN-10002873
*             Removal of SCAC.ADV.EXT.
*
* 19/04/06 - CI_10040608
*            Fees is calculated wrongly when the accounts of the portfolio go
*            short during the month end. The activity file for the next month
*            is not built for the first day of the month.
*
* 12/10/06 - GLOBUS_CI_10044582
*            R.NEW is initialised to avoid data corruption of SC.ASSET.BAL
*            record.
*
* 06/09/07 - CI_10051225
*            Date Time Mutilated
*
* 05/11/07 - EN_10003555 - dadkinson@temenos.com
*            SAR-2007-09-03-0003  Custody Commissions
*            Prevent amalgamation of AC data where Local Ref Fee Group
*            is specified on SAFECUSTODY.VALUES.
*            Code restructure.
*
* 30/01/08 - BG_100016883
*            Unassigned variables in the batch SC.SYS.END.OF.DAY
*
* 13/07/09 - GLOBUS_CI_10064463 - dadkinson@temenos.com
*            HD0923626 - CS04UPG
*            Update extract files for zero/sold positions
*            Two passes now - Closed portfolios (daily) and
*            a month-end pass based on SC.VAL.POSITIONS.
*
* 18/02/11 - DEFECT-149557
*            Option to be provided for excluding the external positions
*            from the purview of Advisory fee
*
* 02/05/11 - Enhancement - 90577 ; Task : 90582
*            For allowing inclusion of short positions for either of the fee types - Safekeeping or management.
*

*** </region>
*-----------------------------------------------------------------------------
*** <region name= INSERTS>
*** <desc>Inserts</desc>
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.SEC.ACC.MASTER
    $INSERT I_F.SC.ASSET.BAL
    $INSERT I_F.DATES
    $INSERT I_F.SC.POS.ASSET
    $INSERT I_F.PGM.FILE
    $INSERT I_F.FILE.CONTROL
    $INSERT I_F.SECURITY.MASTER
    $INSERT I_F.SC.PARAMETER
    $INSERT I_F.SC.ADV.FEES.ACTIVITY
    $INSERT I_SC.EXT.ASSETS.BAL.COMMON  ;* EN_10001372 S/E
    $INSERT I_F.SAFECUSTODY.VALUES      ;* EN_10003555 S/E
    $INSERT I_BATCH.FILES
*** </region>
*-----------------------------------------------------------------------------

    SEC.ACC = REC.ID

    GOSUB READ.SEC.ACC.MASTER

    IF WRITE.THE.EXTRACT THEN

        GOSUB INITIALISE

        LOOP  ; * EN_10003555 s
            REMOVE K.PAS FROM R.SC.VAL.POSITIONS SETTING MORE.SPAS
        WHILE K.PAS:MORE.SPAS
            GOSUB PROCESS
        REPEAT ; * EN_10003555 e

        GOSUB PROCESS.SOLD.POSITIONS

        GOSUB REASSIGN.VALUES

    END

    RETURN

*-----------------------------------------------------------------------------
*** <region name= INITIALISE>
*** <desc>Initialisation</desc>
INITIALISE:

* Save common variables before resetting them
    ACCR.DIV.AMT = 0

    S.FUNCTION = V$FUNCTION
    S.APPLICATION = APPLICATION
    S.OPERATOR = OPERATOR
    S.FILE = F.FILE
    S.FILEUNAU = F.FILE$NAU
    S.FILEHIST = F.FILE$HIS

* These variables are set to be used by AUTH & UNAUTH.RECORD.WRITE
* for updating the history record of SC.ASSET.BAL

    OPERATOR = 'SYSTEM'
    APPLICATION = 'SC.ASSET.BAL'
    V = SC.ABL.AUDIT.DATE.TIME
    PROGRAM.NAME = APPLICATION
    V$FUNCTION = "DUMMY"
    TIME.STAMP = TIMEDATE()

* To set the T and N array for RECORD.WRITE routines

    CALL @PROGRAM.NAME
    F.FILE = ""
    F.FILE$NAU = ""
    F.FILE$HIS = ""
    LIVE.FILE ='F.SC.ASSET.BAL'
    UNAU.FILE ='F.SC.ASSET.BAL$NAU'
    HIST.FILE ='F.SC.ASSET.BAL$HIS'

    R.FILE.CONTROL = ''
    YERR = ''
    CALL F.READ('F.FILE.CONTROL',APPLICATION,R.FILE.CONTROL,F.FILE.CONTROL,YERR)

    IF YERR THEN
        TEXT = "NO FILE.CONTROL RECORD FOR FILE ":APPLICATION
        GOSUB FATAL
    END ELSE
        FILE.CLASS = R.FILE.CONTROL<EB.FILE.CONTROL.CLASS>
    END

    FN.PGM.FILE = 'F.PGM.FILE'
    F.PGM.FILE = ''
    CALL OPF(FN.PGM.FILE,F.PGM.FILE)

    CALL F.READ('F.PGM.FILE',APPLICATION,R.PGM.FILE,F.PGM.FILE,YERR)
    IF YERR THEN
        TEXT = "CANNOT READ ":APPLICATION:" FROM F.PGM.FILE"
        GOSUB FATAL
    END ELSE
        PGM.TYPE = R.PGM.FILE<EB.PGM.TYPE>
    END

    CALL OPF(LIVE.FILE,F.FILE)
    CALL OPF(UNAU.FILE,F.FILE$NAU)
    CALL OPF(HIST.FILE,F.FILE$HIS)

    R.ADV.EXTRACT.TODAY = ''  ;* CI_10034002 S/E

    R.SC.VAL.POSITIONS = ''   ; * EN_10003555 S
    YERR = ''
    CALL F.READ('F.SC.VAL.POSITIONS',REC.ID,R.SC.VAL.POSITIONS,F.SC.VAL.POSITIONS,YERR)

    CCY.MKT = 1               ; * EN_10003555 E

    CHARGE.TYPES = R.SCV<SC.SCV.CHARGE.TYPE>
    CHARGE.TYPE = 'IC'
    FEE.GROUP = ""
    LOCATE CHARGE.TYPE IN CHARGE.TYPES<1,1> SETTING CHARGE.POS THEN
        FEE.GROUP = R.SCV<SC.SCV.FEE.GROUP,CHARGE.POS>
    END                       ;* EN_10003555 E

    RETURN
*** </region>

*-----------------------------------------------------------------------------
*** <region name= PROCESS>
*** <desc>Extract asset balances</desc>
PROCESS:

    R.SC.POS.ASSET = '' ; * EN_10003555 S
    YERR = ''
    CALL F.READ('F.SC.POS.ASSET',K.PAS,R.PAS,F.SC.POS.ASSET,YERR)
    IF YERR THEN
        TEXT = 'RECORD ':K.PAS:' NOT FOUND IN F.SC.POS.ASSET '
        GOSUB FATAL
    END

    SEC.ACC = FIELD(K.PAS,'.',1)
    SUB.AST = FIELD(K.PAS,'.',2)

    SECURITY.NO.LIST = R.PAS<SC.PAS.SECURITY.NO> ;* EN_10003555 S
    NO.NOMINAL.LIST = R.PAS<SC.PAS.NO.NOMINAL>
    ESTIMATION.LIST = R.PAS<SC.PAS.ESTIMATION>
    ACCRUED.INT.LIST = R.PAS<SC.PAS.ACCRUED.INT>
    SCPA.APPLICATION.LIST = R.PAS<SC.PAS.APPLICATION>
    ORIG.ACCR.DIV.LIST = R.PAS<SC.PAS.ORIG.ACCR.DIV>
    NET.ACCR.DIV.LIST = R.PAS<SC.PAS.NET.ACCR.DIV>
    SECURITY.CCY.LIST = R.PAS<SC.PAS.SECURITY.CCY>
    SHORT.NAME.LIST = R.PAS<SC.PAS.SHORT.NAME>
    EXT.CUSTODIAN.LIST = R.SC.POS.ASSET<SC.PAS.EXT.CUSTODIAN>
    LOOP
        REMOVE SECURITY.NO FROM SECURITY.NO.LIST SETTING MORE.SECS
        REMOVE NO.NOMINAL FROM NO.NOMINAL.LIST SETTING DUMMY
        REMOVE ASSET.BAL.SCY FROM ESTIMATION.LIST SETTING DUMMY
        REMOVE SCPA.APPLICATION FROM SCPA.APPLICATION.LIST SETTING DUMMY
        REMOVE ORIG.ACCR.DIV FROM ORIG.ACCR.DIV.LIST SETTING DUMMY
        REMOVE NET.ACCR.DIV FROM NET.ACCR.DIV.LIST SETTING DUMMY
        REMOVE ACCRUED.INT FROM ACCRUED.INT.LIST SETTING DUMMY
        REMOVE SECURITY.CCY FROM SECURITY.CCY.LIST SETTING DUMMY
        REMOVE SHORT.NAME FROM SHORT.NAME.LIST SETTING DUMMY
        REMOVE EXT.CUSTODIAN FROM EXT.CUSTODIAN.LIST SETTING DUMMY
    WHILE SECURITY.NO:MORE.SECS
        IF EXT.CUSTODIAN AND R.SCV<SC.SCV.ADV.EXCL.EXT.POS> THEN
            CONTINUE
        END

        GOSUB EXTRACT.ASSET.BAL ; *Extract single asset bal

    REPEAT  ;* EN_10003555 E

    RETURN
*** </region>

*-----------------------------------------------------------------------------
*** <region name= EXTRACT.ASSET.BAL>
EXTRACT.ASSET.BAL:
*** <desc>Extract single asset bal </desc>

    IF R.SC.PARAMETER<SC.PARAM.CHG.INCLUDE.INT> = 'YES' THEN ;* GB9700023 / GB0001157 S
        ASSET.BAL.SCY += ACCRUED.INT
    END ; * GB9700023 / GB0001157 E

    IF SCPA.APPLICATION EQ 'SC' THEN ;* EN_10001550 - S
        IF DIV.ACC.TYPE = 'GROSS' THEN
            ACCR.DIV.AMT = ORIG.ACCR.DIV
        END
        IF DIV.ACC.TYPE = 'NET' THEN
            ACCR.DIV.AMT = NET.ACCR.DIV
        END
        ASSET.BAL.SCY += ACCR.DIV.AMT
    END ;* EN_10001550 E
    NOM.QTY = NO.NOMINAL
    SEC.CCY = SECURITY.CCY
    FORWARD.RATE = ''
    BASE.CCY = ''
    IF NOT(SCPA.APPLICATION = 'SC') THEN
        SEC.NO = ''
        IF SECURITY.NO[1,2] = 'FX' THEN  ;* Use the forward rate for forward FOREX deals
            IF SHORT.NAME[1,3] = 'FWD' THEN
                IF SEC.CCY <> LCCY THEN
                    GOSUB GET.FORWARD.RATE
                    BASE.CCY = LCCY
                END
            END
        END
    END ELSE
        SEC.NO = SECURITY.NO
    END

    ACTION.REQUIRED = @TRUE
    IF R.SC.PARAMETER<SC.PARAM.CHG.INCLUDE.SHORT> = 'YES' OR R.SC.PARAMETER<SC.PARAM.CHG.INCLUDE.SHORT> EQ 'ADV' ELSE  ;* GB9700023
        IF ASSET.BAL.SCY LE 0 THEN
            ACTION.REQUIRED = @FALSE
        END
    END

    IF ACTION.REQUIRED AND (NOM.QTY OR ASSET.BAL.SCY) THEN          ;* CI_10034002 / EN_10003555 S
        IF LCCY <> SEC.CCY THEN
            D1="" ; D3="" ; D4= ''
            RET.CODE="" ; ASSET.BAL.LCY=""
            EX.RATE = FORWARD.RATE
            CALL EXCHRATE (CCY.MKT,SEC.CCY,ASSET.BAL.SCY,LCCY,ASSET.BAL.LCY,BASE.CCY,EX.RATE,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN
                TEXT =ETEXT
                GOSUB FATAL
            END
        END ELSE
            ASSET.BAL.LCY = ASSET.BAL.SCY
        END

        IF SCPA.APPLICATION = 'SC' THEN
            NOM.QTY.LCY = NOM.QTY
        END ELSE
            NOM.QTY.LCY = ASSET.BAL.LCY
        END

        GOSUB UPDATE.ABL.REC

        IF SEC.NO EQ '' THEN       ;* CI_10034002 S
            SEC.NO = 'S':SUB.AST
        END
        LOCATE SEC.NO IN R.ADV.EXTRACT.TODAY<1> SETTING FOUND ELSE
            R.ADV.EXTRACT.TODAY<-1> = SEC.NO
        END
    END         ;* CI_10034002 / EN_1000355 E

    ACCR.DIV.AMT = ''     ;* EN_10001550

    RETURN
*** </region>

*-----------------------------------------------------------------------------
*** <region name= GET.FORWARD.RATE>
*** <desc>Get forward rate</desc>
GET.FORWARD.RATE:

    FORWARD.RATE = ''
    VAL.DATE = SHORT.NAME[8] ; VALUE.DATE = ''
    CALL DIETER.DATE(VALUE.DATE,VAL.DATE,'D2/E')
    AGAINST.CCY = LCCY
    FOR.CCY = SEC.CCY
    INTERPOLATION.MKR = ''
    DATE.OR.REST = VALUE.DATE
    REST.TEXT = ''
    INTERPOLATE = ''
    FORWARD.RATE = ''
    FOR.LCY.RATE = ''
    AGAINST.LCY.RATE = ''
    DAYS.SINCE.SPOT = ''
    RETURN.CODE = ''
    CALL FWDRATES('1', FOR.CCY, AGAINST.CCY, INTERPOLATION.MKR,DATE.OR.REST, REST.TEXT, INTERPOLATE, FORWARD.RATE,FOR.LCY.RATE, AGAINST.LCY.RATE, DAYS.SINCE.SPOT, RETURN.CODE)
    IF RETURN.CODE THEN
        FORWARD.RATE = ''
    END

    RETURN
*** </region>

*-----------------------------------------------------------------------------
*** <region name= UPDATE.ABL.REC>
*** <desc>Update asset balance record</desc>
UPDATE.ABL.REC:

    NEW.REC = 0
    ABL.KEY = SEC.ACC:'.':SEC.NO

    R.SC.ASSET.BAL = ''
    YERR = ''
    CALL F.READ('F.SC.ASSET.BAL',ABL.KEY,R.ABL,F.SC.ASSET.BAL,YERR)

    IF YERR THEN
        NEW.REC = 1
        R.ABL = ''
        R.ABL<SC.ABL.CUSTOMER> = FIELD(SEC.ACC,'-',1)
        R.ABL<SC.ABL.REFERENCE.CCY> = LCCY
        R.ABL<SC.ABL.PORTFOLIO> = SEC.ACC
        R.ABL<SC.ABL.SECURITY.CODE> = SEC.NO
    END
    MAT R.OLD = ''
    ID.OLD = ''
    R.ABL.OLD = '' ;* EN_10003555 S/E
    IF NOT(NEW.REC) THEN
        R.ABL.OLD = R.ABL ;* EN_10003555 S/E
        MATPARSE R.OLD FROM R.ABL  ;* EN_10003555 S/E
        ID.OLD = ABL.KEY:';':R.ABL<SC.ABL.CURR.NO>
    END
    LOCATE DATE.TODAY IN R.ABL<SC.ABL.EXT.DATE,1> BY 'AR' SETTING DT.POS ELSE
        INS DATE.TODAY BEFORE R.ABL<SC.ABL.EXT.DATE,DT.POS>
        INS 0 BEFORE R.ABL<SC.ABL.TOT.ASSET.BAL,DT.POS>
    END
    IF SEC.NO = '' AND FEE.GROUP NE '' THEN  ;* EN_10003555 S Don't amalgamate
        SAS.POS = DCOUNT(R.ABL<SC.ABL.SUB.AST.TYPE,DT.POS>,@SM)
        SAS.POS += 1
        R.ABL<SC.ABL.SUB.AST.TYPE,DT.POS,SAS.POS> = SUB.AST
        R.ABL<SC.ABL.ASSET.BAL,DT.POS,SAS.POS> = 0
        R.ABL<SC.ABL.NOMINAL,DT.POS,SAS.POS> = 0
    END ELSE
        LOCATE SUB.AST IN R.ABL<SC.ABL.SUB.AST.TYPE,DT.POS,1> BY 'AR' SETTING SAS.POS ELSE
            INS SUB.AST BEFORE R.ABL<SC.ABL.SUB.AST.TYPE,DT.POS,SAS.POS>
            INS 0 BEFORE R.ABL<SC.ABL.ASSET.BAL,DT.POS,SAS.POS>
            INS 0 BEFORE R.ABL<SC.ABL.NOMINAL,DT.POS,SAS.POS>
        END
    END                                     ;* EN_10003555 E

    AMT = R.ABL<SC.ABL.ASSET.BAL,DT.POS,SAS.POS> + ASSET.BAL.LCY
    CALL SC.FORMAT.CCY.AMT(LCCY,AMT)
    R.ABL<SC.ABL.ASSET.BAL,DT.POS,SAS.POS> = AMT

    AMT = R.ABL<SC.ABL.NOMINAL,DT.POS,SAS.POS> + NOM.QTY.LCY
    IF NOT(INDEX(SECURITY.NO,'-',1)) THEN
        CALL SC.FORMAT.CCY.AMT(LCCY,AMT)
    END
    R.ABL<SC.ABL.NOMINAL,DT.POS,SAS.POS> = AMT
*EN_10002165 Start
    IF (LCCY <> SEC.CCY) AND SCPA.APPLICATION = 'SC'  THEN         ;* CI_10034002 S/E
        CLOSING.NOM.LCY = ''
        CCY.MKT = 1
        D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ;
        CALL EXCHRATE (CCY.MKT, SEC.CCY, AMT, LCCY, CLOSING.NOM.LCY, D1,D2,D3,D4,RET.CODE)
        IF ETEXT <> "" THEN
            TEXT = ETEXT
            GOSUB FATAL
        END
    END ELSE
        CLOSING.NOM.LCY = AMT
    END
    R.ABL<SC.ABL.NOMINAL.LCY,DT.POS,SAS.POS> = CLOSING.NOM.LCY
*EN_10002165 End

    AMT = R.ABL<SC.ABL.TOT.ASSET.BAL,DT.POS> + ASSET.BAL.LCY
    CALL SC.FORMAT.CCY.AMT(LCCY,AMT)
    R.ABL<SC.ABL.TOT.ASSET.BAL,DT.POS> = AMT

* Product/application from sc.pos.asset
    R.ABL<SC.ABL.PRODUCT,DT.POS,SAS.POS> = SCPA.APPLICATION
* Security currency denominated fields
    R.ABL<SC.ABL.AST.BAL.SCY,DT.POS,SAS.POS> += ASSET.BAL.SCY ; * EN_10003555 s
    R.ABL<SC.ABL.TOT.AST.BAL.SCY,DT.POS> += ASSET.BAL.SCY
* other info, related to non-sc data.
    BEGIN CASE
        CASE SCPA.APPLICATION = 'SC'
            * securities data
            R.ABL<SC.ABL.SECURITY.CCY,DT.POS,SAS.POS> = SECURITY.CCY

        CASE FEE.GROUP = ''
            * non-securities data
            * but everything is merged together so none of the new fields are
            * populdated as they'll make no sense,

        CASE 1
            * non-securities data but fee group is set which splits everything out
            * into separate sub-values
            R.ABL<SC.ABL.SECURITY.CCY,DT.POS,SAS.POS> = SECURITY.CCY
            R.ABL<SC.ABL.ASSET.ID,DT.POS,SAS.POS> = SECURITY.NO

    END CASE ; * EN_10003555 s

* GB9901400 S
* Update the month's average figures
    ABL.ACT.KEY = ABL.KEY:".":DATE.TODAY[1,6]
    CALL F.READ("F.SC.ADV.FEES.ACTIVITY",ABL.ACT.KEY,R.ABL.ACT,F.SC.ADV.FEES.ACTIVITY,READ.ERR)
    IF NOT(READ.ERR) THEN
        EXT.COUNT = DCOUNT(R.ABL<SC.ABL.EXT.DATE>,VM) ; * EN_100013555 s
        DAY.NO.COUNT = DCOUNT(R.ABL.ACT<SAFA.DAY.NO>,VM)
        R.ABL<SC.ABL.TOT.AVG.NOMINAL,EXT.COUNT> = R.ABL.ACT<SAFA.TOT.AVG.NOMINAL,DAY.NO.COUNT>
        R.ABL<SC.ABL.TOT.AVG.AST.BAL,EXT.COUNT> = R.ABL.ACT<SAFA.TOT.AVG.AST.BAL,DAY.NO.COUNT>
        *EN_10002165 Start
        R.ABL<SC.ABL.TOT.AVG.NOM.LCY,EXT.COUNT> = R.ABL.ACT<SAFA.TOT.AVG.NOM.LCY,DAY.NO.COUNT>
        R.ABL<SC.ABL.TOT.AV.AS.BL.SC,EXT.COUNT> = R.ABL.ACT<SAFA.TOT.AVG.AST.SCY,DAY.NO.COUNT> ; * EN_10003555 e
        *EN_10002165 End
    END
* GB9901400 E

* Store the NAU record, if there is one
    R.NAU = ''
    YERR = ''
    CALL F.READ('F.SC.ASSET.BAL$NAU',ABL.KEY,R.NAU,F.FILE$NAU,YERR)

    IF YERR THEN
        R.NAU = ''
    END

* UNAUTH & AUTH.RECORD.WRITE routines are used to maitain the history

    YWRITE = 0
    MATPARSE R.NEW FROM R.ABL ;* EN_10003555 S
    IF R.ABL NE R.ABL.OLD THEN
        YWRITE = 1
    END                            ;* EN_10003555 E

    IF YWRITE THEN
        V$FUNCTION = "I"
        ID.NEW = ABL.KEY
        END.ERROR = ""
        CALL UNAUTH.RECORD.WRITE
        V$FUNCTION = "A"
        CALL AUTH.RECORD.WRITE
    END

* Write back the NAU record with 'HLD' status
    IF R.NAU THEN
        R.NAU<SC.ABL.RECORD.STATUS> = 'IHLD'
        WRITE R.NAU TO F.FILE$NAU , ABL.KEY
    END

    RETURN
*** </region>

*-----------------------------------------------------------------------------
*** <region name= PROCESS.SOLD.POSITIONS>
*** <desc>Process sold positions</desc>
PROCESS.SOLD.POSITIONS:

    SOLD.POS = SEC.ACC
    R.SOLD.POS = ''
    READ.ERROR = ''
    CALL F.READ(FN.SC.ADV.FEES.ACTIVITY.WRK,SOLD.POS,R.SOLD.POS,F.SC.ADV.FEES.ACTIVITY.WRK,READ.ERROR)
    IF READ.ERROR EQ '' THEN
        LOOP
            REMOVE SECURITY.NO FROM R.SOLD.POS SETTING FOUND
        WHILE SECURITY.NO
            * Set defaults
            SCPA.APPLICATION = ''
            SEC.CCY = LCCY
            SEC.NO = SECURITY.NO
            READ.ERROR = ''
            * CI_10027792 S
            IF SEC.NO[1,1] EQ 'S' THEN
                SUB.AST = SEC.NO[2,LEN(SEC.NO)]
                SEC.NO = ''
            END ELSE
                * CI_10027792 E
                CALL F.READ(FN.SECURITY.MASTER,SECURITY.NO,R.SECURITY.MASTER,F.SECURITY.MASTER,READ.ERROR)
                SUB.AST = R.SECURITY.MASTER<SC.SCM.SUB.ASSET.TYPE>
                SEC.CCY = R.SECURITY.MASTER<SC.SCM.SECURITY.CURRENCY>
                SCPA.APPLICATION = 'SC'
            END     ;* CI_10027792

            IF READ.ERROR EQ '' THEN    ;* CI_10027792 S
                LOCATE SECURITY.NO IN R.ADV.EXTRACT.TODAY<1> SETTING ADV.FOUND ELSE       ;* CI_10034002 S/E
                    ASSET.BAL.LCY = 0
                    ASSET.BAL.SCY = 0
                    NOM.QTY.LCY = 0
                    SECURITY.CCY = SEC.CCY
                    GOSUB UPDATE.ABL.REC
                END ;* CI_10034002 S/E
            END     ;* CI_10027792 E
        REPEAT
    END

    RETURN

*** </region>

*-----------------------------------------------------------------------------
*** <region name= REASSIGN.VALUES>
*** <desc>Reassign values</desc>
REASSIGN.VALUES:

    V$FUNCTION = S.FUNCTION
    OPERATOR = S.OPERATOR
    APPLICATION = S.APPLICATION
    F.FILE = S.FILE
    F.FILE$NAU = S.FILEUNAU
    F.FILE$HIS = S.FILEHIST

    RETURN
*** </region>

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
    END CASE   ;* CI_10036183 e ; * EN_10003555 e

    RETURN
*** </region>

*-----------------------------------------------------------------------------
*** <region name= FATAL>
*** <desc>Fatal Error</desc>
FATAL:

    CALL FATAL.ERROR('SC.EXT.ASSETS.BAL')

    RETURN
*** </region>

*-----------------------------------------------------------------------------

    END

