    SUBROUTINE E.CALC.PERF.M(OUT.ARRAY)
*-----------------------------------------------------------------------------
* <Rating>-525</Rating>
!-----------------------------------------------------------------------------------!
! Nofile enquiry routine is attached to enquiry AM.PERF.PRT.M                       !
! Routine calculates Performance of portfolio on a monthly basis and                !
! displayes details for a Year.                                                     !
!-----------------------------------------------------------------------------------!

* 14/03/2006 - EN_10002850
*            - SAR-2005-03-18-0001 - Enquiry routine tidy up
*            - Performance improvement changes. No Changes to existing functionality.
*
* 28/07/2006 - EN_10042975
*            - Selection fields value are passed wrongly.
*
* 15/10/07 - CI_10051903
*             Issue opened for the query relating to Avg Invested Capital in the DAILY time series enquiries.
*             If CALC.METHOD is daily no need to dispaly AVG.INV.CAP
*
* 14/03/08 - CI_10054151
*            To cater AM Performance Enquiries for Leap Year.
*
* 06/07/09 - BG_100024378 - aleggett@temenos.com
*            Pass Inflow and Outflow back to enquiry as well as net flow 
*            Ref: TTS0906976
*
* 22/09/09 - RTC 4495 - aleggett@temenos.com
*            Inflow and Outflow figures corrected
*            Ref: TTS0906976
*
*------------------------------------------------------------------------------------

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.SC.PERF.DETAIL
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.AM.BENCHMARK.PERF
    $INSERT I_AM.ENQ.COMMON

    GOSUB OPEN.FILES
    GOSUB GET.ENQ.SELECTION
    GOSUB MAIN.PROCESS

    RETURN

*-----------
MAIN.PROCESS:
*-----------
    LOOP
        IF EC$.SEL.START.DATE[1,4] LE EC$.Y.C.YEAR THEN
            GOSUB PROCESS.ENQ.SELECTION
            EC$.Y.C.YEAR = EC$.Y.C.YEAR - 1
        END ELSE
            RETURN
        END
    REPEAT

    IF E THEN
        TRANS.TXT = E
        CALL TXT(TRANS.TXT)
        ENQ.ERROR = TRANS.TXT
    END

    RETURN

*---------
OPEN.FILES:
*---------
* OPF required files to be opened

    FN.SC.PERF.DETAIL = 'F.SC.PERF.DETAIL'
    F.SC.PERF.DETAIL = ''
    CALL OPF(FN.SC.PERF.DETAIL,F.SC.PERF.DETAIL)

    RETURN

*-----------------
GET.ENQ.SELECTION:
*-----------------
* Process selection data

    FIRST.TIME = 'Y'
    LAST.VAL = ''
    EC$.AM.ENQ.PERIOD = 'MONTH'
    CALL AM.PERF.ENQ.SELECTION
    IF EC$.USR.PERF.TYPE EQ 0 OR EC$.USR.PERF.TYPE EQ "" THEN         ;* CI_10042975 - S
        EC$.USR.PERF.TYPE = ''
        USR.PERF.TYPE = 'N'
        USR.PERF.TYPE.TEXT = "NET"
    END ELSE
        USR.PERF.TYPE.TEXT = EC$.USR.PERF.TYPE
        USR.PERF.TYPE = EC$.USR.PERF.TYPE         ;* CI_10042975 - E
    END

    RETURN

*---------------------
PROCESS.ENQ.SELECTION:
*---------------------

    FOR CNT = 12 TO 1 STEP - 1
        START.DATE = EC$.Y.C.YEAR:FMT(1,"2'0'R")
        CALL GET.LAST.DOM(START.DATE,EC$.END.DATE,'','')
        IF CNT < 10 THEN
            START.DATE = EC$.Y.C.YEAR:'0':CNT:'01'
        END ELSE
            START.DATE = EC$.Y.C.YEAR:CNT:'01'
        END
        BEGIN CASE
        CASE CNT= 1
            EC$.END.DATE = EC$.END.DATE[1,4]:'0131'
        CASE CNT = 2
            CALL EB.LEAP.YEAR(EC$.Y.C.YEAR,'',LEAP.YEAR,'','','','')
            IF LEAP.YEAR = 'YES' THEN
                EC$.END.DATE = EC$.END.DATE[1,4]:'0229'
            END ELSE
                EC$.END.DATE = EC$.END.DATE[1,4]:'0228'
            END
        CASE CNT = 3
            EC$.END.DATE = EC$.END.DATE[1,4]:'0331'
        CASE CNT = 4
            EC$.END.DATE = EC$.END.DATE[1,4]:'0430'
        CASE CNT = 5
            EC$.END.DATE = EC$.END.DATE[1,4]:'0531'
        CASE CNT = 6
            EC$.END.DATE = EC$.END.DATE[1,4]:'0630'
        CASE CNT = 7
            EC$.END.DATE = EC$.END.DATE[1,4]:'0731'
        CASE CNT = 8
            EC$.END.DATE = EC$.END.DATE[1,4]:'0831'
        CASE CNT = 9
            EC$.END.DATE = EC$.END.DATE[1,4]:'0930'
        CASE CNT = 10
            EC$.END.DATE = EC$.END.DATE[1,4]:'1031'
        CASE CNT = 11
            EC$.END.DATE = EC$.END.DATE[1,4]:'1130'
        CASE CNT = 12
            EC$.END.DATE = EC$.END.DATE[1,4]:'1231'
        END CASE

        START.DATE=EC$.END.DATE[1,6]:'01'
        IF EC$.SEL.START.DATE GE START.DATE THEN
            START.DATE = EC$.SEL.START.DATE
        END

        IF (EC$.END.DATE[1,6] EQ EC$.SEL.END.DATE[1,6]) AND (EC$.END.DATE GE EC$.SEL.END.DATE) THEN
            EC$.END.DATE = EC$.SEL.END.DATE
        END

* Calculate Performance
        GOSUB PERF.CALC.RET
        IF (EC$.END.DATE[1,6] GE EC$.SEL.START.DATE[1,6]) AND (EC$.END.DATE[1,6] LE EC$.SEL.END.DATE[1,6]) THEN
            GOSUB BEGIN.VAL.AND.END.VAL
        END
    NEXT CNT

    RETURN

*-------------
CALC.NET.FLOW:
*-------------
* Calculate Net flow

    Y.NET.FLOW = ABS(Y.IN.FLOW) - ABS(Y.OUT.FLOW)
    Y.NET.FLOW = FMT(Y.NET.FLOW,EC$.DECIMAL.FORMAT)

    RETURN

*-------------
PERF.CALC.RET:
*-------------
    CHANGE.DATE= START.DATE
    GOSUB PERF.CALC
    GOSUB CALC.NET.FLOW
    PERF.MONTH = PERF.RET
    IF EC$.CALC.METHOD[1,1] # 'D' THEN  ;*CI_10051903 -S
        AVG.INV.CAP = FMT(AVG.CAP,EC$.DECIMAL.FORMAT)
    END ELSE
        AVG.INV.CAP = "NO DATA"
    END   ;*CI_10051903 -E

* Record the inflow and outflow as returned from CALC.DAILY.DEITZ.PERF as these figures
* will be overwritten when calculating cumulative return.

    Y.MONTH.IN.FLOW = FMT(Y.IN.FLOW,EC$.DECIMAL.FORMAT)
    Y.MONTH.OUT.FLOW = FMT(Y.OUT.FLOW,EC$.DECIMAL.FORMAT)

    CHANGE.DATE = EC$.DATE.CUMUL.BEGIN
    GOSUB PERF.CALC
    Y.CUM.RETURN = PERF.RET

    RETURN

*---------
PERF.CALC:
*---------
    CALL CALC.DAILY.DEITZ.PERF(EC$.USR.PERF.TYPE,EC$.Y.SAM.NO,CHANGE.DATE,EC$.END.DATE,'',Y.MKT.VAL,Y.IN.FLOW,Y.OUT.FLOW,AVG.CAP,PERF.DAILY,PERF.DIETZ,P.DAILY.PERF,P.MODIF.PERF,EC$.CALC.METHOD,"","","")
    IF EC$.USR.PERF.TYPE = '' THEN
        IF EC$.CALC.METHOD[1,1] # 'D' THEN
            PERF.DIETZ = FMT(PERF.DIETZ,EC$.DECIMAL.FORMAT)
            PERF.RET = PERF.DIETZ
        END ELSE
            PERF.DAILY = FMT(PERF.DAILY,EC$.DECIMAL.FORMAT)
            PERF.RET = PERF.DAILY
        END
    END ELSE
        IF EC$.CALC.METHOD[1,1] # 'D' THEN
            P.MODIF.PERF = FMT(P.MODIF.PERF,EC$.DECIMAL.FORMAT)
            PERF.RET = P.MODIF.PERF
        END ELSE
            P.DAILY.PERF = FMT(P.DAILY.PERF,EC$.DECIMAL.FORMAT)
            PERF.RET = P.DAILY.PERF
        END
    END

    RETURN

*---------------------
BEGIN.VAL.AND.END.VAL:
*---------------------
* Calculate begin and end market value

    IF FIRST.TIME = 'Y' THEN
        EC$.END.DATE = EC$.SEL.END.DATE
        FIRST.TIME = 'N'
    END
    DETAIL.ID = EC$.Y.SAM.NO:'.':EC$.Y.C.YEAR:EC$.END.DATE[5,2]
    GOSUB READ.SC.PERF.DETAIL
    LOCATE EC$.SEL.END.DATE IN R.SC.PERF.DETAIL<SC.PERF.PERF.DATE,1> BY 'AR' SETTING POS THEN
        END.VAL = R.SC.PERF.DETAIL<SC.PERF.VALUE.END.DAY,POS>
    END ELSE
        IF POS GT 1 THEN
            END.VAL = R.SC.PERF.DETAIL<SC.PERF.VALUE.END.DAY,POS-1>
        END ELSE
            END.VAL = R.SC.PERF.DETAIL<SC.PERF.BEGIN.VALUE>
        END
    END

    IF LAST.VAL = '' THEN
        LAST.VAL = END.VAL
    END

    DETAIL.ID = EC$.Y.SAM.NO:'.':EC$.SEL.START.DATE[1,6]
    GOSUB READ.SC.PERF.DETAIL
    ST.DATE = EC$.SEL.START.DATE
    LOCATE ST.DATE IN R.SC.PERF.DETAIL<SC.PERF.PERF.DATE,1> BY 'AR' SETTING POS2 THEN
        IF POS2 GT 1 THEN
            BEGIN.VAL = R.SC.PERF.DETAIL<SC.PERF.VALUE.END.DAY,POS2-1>
        END ELSE
            BEGIN.VAL = R.SC.PERF.DETAIL<SC.PERF.BEGIN.VALUE>
        END
    END ELSE
        IF POS2 GT 1 THEN
            BEGIN.VAL = R.SC.PERF.DETAIL<SC.PERF.VALUE.END.DAY,POS2-1>
        END ELSE
            BEGIN.VAL=R.SC.PERF.DETAIL<SC.PERF.BEGIN.VALUE>
        END
    END
    GOSUB COLLECT.FEES
    NET.FLOW = Y.NET.FLOW
    GOSUB BENCHMARK.CALC
    T.Y.END.VAL = END.VAL
    GOSUB OUTPUT.ARRAY

    RETURN

*------------
OUTPUT.ARRAY:
*------------
* Build output array

    OUT.ARRAY<-1> = EC$.END.DATE:"*"
    OUT.ARRAY:=BEGIN.VAL:"*"
    OUT.ARRAY:=T.Y.END.VAL:"*"
    OUT.ARRAY:=NET.FLOW:"*"
    OUT.ARRAY:=PERF.MONTH:"*"
    OUT.ARRAY:=Y.CUM.RETURN:'*'
    OUT.ARRAY:=EC$.CALC.METHOD:'*'
    OUT.ARRAY:=BENCH.PERF:'*'
    OUT.ARRAY:=BENCH.CUM:'*'
    OUT.ARRAY:=FEES.FLOW:'*'
    OUT.ARRAY:=EC$.BENCH.ID:'*'
    OUT.ARRAY:=USR.PERF.TYPE.TEXT:'*'   ;* CI_10042975 - S
    OUT.ARRAY:=EC$.CALC.METHOD[1,1]:'*'
    OUT.ARRAY:=EC$.DECIMAL.FORMAT[4,1]:'*'
    OUT.ARRAY:=USR.PERF.TYPE:'*'
    OUT.ARRAY:=LAST.VAL:'*'   ;* CI_10042975 - E
    OUT.ARRAY:=EC$.SEL.START.DATE:'*'
    OUT.ARRAY:=EC$.SEL.END.DATE:'*'
    OUT.ARRAY:=AVG.INV.CAP:'***'
    OUT.ARRAY:=DIV.ACC.AMT:"*"
    OUT.ARRAY:=REC.TAX.AMT:'*'
    OUT.ARRAY:=Y.MONTH.IN.FLOW:'*'
    OUT.ARRAY:=Y.MONTH.OUT.FLOW

    RETURN

*-------------------
READ.SC.PERF.DETAIL:
*-------------------
* Read SC.PERF.DETAIL record

    R.SC.PERF.DETAIL = ''
    ER = ''
    CALL F.READ(FN.SC.PERF.DETAIL,DETAIL.ID,R.SC.PERF.DETAIL,F.SC.PERF.DETAIL,SC.PERF.DETAIL.ER)
    IF SC.PERF.DETAIL.ER # '' THEN
        T.Y.END.VAL = 'NO DATA FOUND '
        BENCH.PERF = ''
        BENCH.CUM = ''
        NET.FLOW = ''
        PERF.MONTH = ''
        Y.CUM.RETURN = ''
        FEES.FLOW = ''
    END

    RETURN

*------------
COLLECT.FEES:
*------------
* Collect fees for the portfolio for the given period

    EC$.PROCESS.DATE = START.DATE
    PROCESS.YYYYMM = EC$.PROCESS.DATE[1,6]
    DETAIL.ID = EC$.Y.SAM.NO:'.':PROCESS.YYYYMM
    GOSUB READ.SC.PERF.DETAIL
    MGT.FEE = 0
    SAFE.FEES = 0
    FEES.FLOW = 0
    REC.TAX.AMT = 0
    DIV.ACC.AMT = 0
    LOOP
    WHILE EC$.PROCESS.DATE LE EC$.END.DATE
        IF EC$.PROCESS.DATE[1,6] EQ PROCESS.YYYYMM THEN
            LOCATE EC$.PROCESS.DATE IN R.SC.PERF.DETAIL<SC.PERF.PERF.DATE,1>SETTING POS THEN
                MGT.FEE += R.SC.PERF.DETAIL<SC.PERF.MGTFEE.OUTFLOW,POS>
                SAFE.FEES += R.SC.PERF.DETAIL<SC.PERF.SFKFEE.OUTFLOW,POS>
                REC.TAX.AMT += R.SC.PERF.DETAIL<SC.PERF.REC.TAX.AMT,POS>
                DIV.ACC.AMT += R.SC.PERF.DETAIL<SC.PERF.DIV.ACC.AMT,POS>
            END
            CALL CDT('',EC$.PROCESS.DATE,'+1C')
        END ELSE
            PROCESS.YYYYMM = EC$.PROCESS.DATE[1,6]
            DETAIL.ID = EC$.Y.SAM.NO:'.':PROCESS.YYYYMM
            GOSUB READ.SC.PERF.DETAIL
            IF ER THEN
                CONTINUE
            END
        END
    REPEAT
    FEES.FLOW = MGT.FEE + SAFE.FEES
    FEES.FLOW=FMT(FEES.FLOW,EC$.DECIMAL.FORMAT)
    REC.TAX.AMT = FMT(REC.TAX.AMT,EC$.DECIMAL.FORMAT)
    DIV.ACC.AMT = FMT(DIV.ACC.AMT,EC$.DECIMAL.FORMAT)

    RETURN

*--------------
BENCHMARK.CALC:
*--------------
* Calculate bench performance

    DETAIL.ID = EC$.Y.SAM.NO:'.':EC$.END.DATE[1,6]
    GOSUB READ.SC.PERF.DETAIL
    BENCH.DATE = START.DATE
    GOSUB BENCH.PERF.CALC
    BENCH.PERF = BENCH.PERFORMANCE

    BENCH.DATE = EC$.DATE.CUMUL.BEGIN
    GOSUB BENCH.PERF.CALC
    BENCH.CUM = BENCH.PERFORMANCE

    RETURN

*--------------
BENCH.PERF.CALC:
*--------------
    IF EC$.IS.BM.GIVEN.FROM.ENQ = 1 THEN
        CALL CALC.BENCHMARK.PERF(EC$.BENCH.ID,BENCH.DATE,EC$.END.DATE,BENCH.PERFORMANCE)
    END ELSE
        CALL AM.CALC.BENCH.PERF.BY.HIST(EC$.Y.SAM.NO,BENCH.DATE,EC$.END.DATE,BENCH.PERFORMANCE)
    END
    BENCH.PERFORMANCE = FMT(BENCH.PERFORMANCE,EC$.DECIMAL.FORMAT)

    RETURN

END
