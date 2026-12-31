* Version 1 14/06/00  GLOBUS Release No. G15.0.01 31/08/04
*-----------------------------------------------------------------------------
* <Rating>-160</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AM.GET.PERF.COMP.Y(RET)
*========================================================================
*  Nofile enquiry routine is attached to the enquiry AM.PERF.COMP.Y
*  This routine check the criteria of selection fields to pick up
*  information in AM.COMPOSITE.YEARLY.HIST, calculate the cumulative
*  weighted performance and display the annual composite performance
*  figures.
*
* Date  :22/05/02
*GLOBUS_BG_100000806 -Bug Fix
*========================================================================
*  Details of all modifications in the format :
*
* 09/11/2004 - EN_10002364
*              T24 browser compatibility
*
* 17/03/06 - BG_100010644
*            Multi-Book issues: AM.PERF.PARAMETER
*            Replace reads of AM.PERF.PARAMETER with call to
*            EB.READ.PARAMETER to comply with multi-book processing
*            rules.
*            DBRs to AM.PERF.PARAMETER removed as this has already been
*            read within initialise section.
*
* 07/07/06 - CI_10042404
*            Warning message encountered while compilation
*
* 12/02/07 - EN_10003191
*            DAS Implementation
*========================================================================
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.ENQUIRY.SELECT
    $INSERT I_F.AM.COMPOSITE.YEARLY.HIST
    $INSERT I_F.AM.COMPOSITE.HIST
    $INSERT I_F.AM.COMPOSITE
    $INSERT I_F.AM.PERF.PARAMETER
    $INSERT I_F.DATES
* EN_10003191 - S
    $INSERT I_DAS.COMMON
    $INSERT I_DAS.AM.COMPOSITE.HIST
* EN_10003191 - E
*========================================================================
* Main controlling section
*========================================================================

    EQU TRUE TO 1, FALSE TO 0

    MAX = 0
    RET = ''
    TODAY = R.DATES(EB.DAT.TODAY)

    LOCATE 'COMPOSITE.ID' IN D.FIELDS<1> SETTING POS THEN
        COMPOSITE.ID = D.RANGE.AND.VALUE<POS>
    END

    GOSUB INITIALISE
    GOSUB GET.PERF.ENQ.SELECTION



* Get the first ID for the composite in history file

* EN_10003191 - S
    DAS.FILE.NAME = 'AM.COMPOSITE.HIST'
    DAS.ARGS =  COMPOSITE.ID:'.':START.PERIOD
    DAS.FILE.SUFFIX = ''
    DAS.LIST =  dasAmCompositeHistWithDateRange
    GOSUB DAS.INTERFACE
    SELECT.LIST = DAS.LIST
* EN_10003191 - E

    IF SELECT.LIST THEN
        FIRST.ID = MINIMUM(SELECT.LIST)
        YDATE = FIELD(FIRST.ID,'.',2)
        M.NAME = ''
        CALL GET.LAST.DOM(Y.DATE,'','',M.NAME)    ;* EN_10002364 S
        YPERIOD = M.NAME[6,3] ;* EN_10002364 E
    END
    GOSUB MAIN.PROCESS
    RETURN

*----------
INITIALISE:
*----------

    FN.AM.PERF.PARAMETER = 'F.AM.PERF.PARAMETER'
    F.AM.PERF.PARAMETER = ''
    CALL OPF(FN.AM.PERF.PARAMETER,F.AM.PERF.PARAMETER)

    CALL EB.READ.PARAMETER(FN.AM.PERF.PARAMETER,'N','',R.AM.PERF.PARAMETER,'',F.AM.PERF.PARAMETER,ER)         ;* BG_100010644 S/E
    IF ER THEN
        E = ER:' FILE ':FN.AM.PERF.PARAMETER:' ID ':ID.COMPANY
        GOSUB FATAL.ERROR
    END

    FN.AM.COMPOSITE = 'F.AM.COMPOSITE'
    F.AM.COMPOSITE = ''
    CALL OPF(FN.AM.COMPOSITE,F.AM.COMPOSITE)

    CALL F.READ(FN.AM.COMPOSITE,COMPOSITE.ID,R.AM.COMPOSITE,F.AM.COMPOSITE,ER)
    IF ER THEN
        E = ER
        GOSUB FATAL.ERROR
    END

    FN.AM.COMPOSITE.HIST = 'F.AM.COMPOSITE.HIST'
    F.AM.COMPOSITE.HIST = ''
    CALL OPF(FN.AM.COMPOSITE.HIST,F.AM.COMPOSITE.HIST)

    FN.AM.COMPOSITE.YEARLY.HIST = "F.AM.COMPOSITE.YEARLY.HIST"
    F.AM.COMPOSITE.YEARLY.HIST = ""
    CALL OPF(FN.AM.COMPOSITE.YEARLY.HIST, F.AM.COMPOSITE.YEARLY.HIST)

    RETURN

*------------
MAIN.PROCESS:
*------------

* Calculate the cumulative weight and set informations in RET
    CPTD = 0        ;* counter to decrease the year
    FOR I = END.YEAR TO START.YEAR STEP -1
        PREV.YEAR = END.YEAR - CPTD
        IF I = END.YEAR THEN
            PREV.PERIOD = END.MONTH:' ':PREV.YEAR
        END ELSE
            PREV.PERIOD = START.MONTH:' ':PREV.YEAR
        END
        RET<CPTD+1,1> = COMPOSITE.ID
        RET<CPTD+1,2> = CALC.METHOD
        RET<CPTD+1,3> = START.DATE
        RET<CPTD+1,4> = END.DATE
        RET<CPTD+1,5> = PREV.PERIOD
        RET<CPTD+1,15>=G.OR.N.TEXT
        RET<CPTD+1,18>=BENCH.NAME
        RET<CPTD+1,19>=START.YEAR
        COMP.PREV.ID = COMPOSITE.ID:".":PREV.YEAR
        CALL F.READ(FN.AM.COMPOSITE.YEARLY.HIST, COMP.PREV.ID, YEARLY.REC, F.AM.COMPOSITE.YEARLY.HIST, YERR)
        IF NOT(YERR) THEN
            CPTI = 0          ;* counter to incremente the year
            CUM.WT = 1
            CUM.E.WT = 1
            GOSUB CALC.YEARLY.PERF
            RET<CPTD+1,8> = FMT(CUM.WT.Y,'R':DECIMAL)
            RET<CPTD+1,9> = FMT(CUM.E.WT.Y,'R':DECIMAL)
            RET<CPTD+1,10> = YEARLY.REC<AM.COMP.YEARLY.HIST.NB.PORTFOLIOS>
            RET<CPTD+1,11> = FMT(YEARLY.REC<AM.COMP.YEARLY.HIST.TOT.END.M.VALUE> / 1000,'R':DECIMAL)
            RET<CPTD+1,12> = FMT(YEARLY.REC<AM.COMP.YEARLY.HIST.TOT.D.PTF.V.END.M> / 1000,'R':DECIMAL)
            ASSET = (YEARLY.REC<AM.COMP.YEARLY.HIST.TOT.END.M.VALUE> / YEARLY.REC<AM.COMP.YEARLY.HIST.TOT.D.PTF.V.END.M>) * 100
            RET<CPTD+1,13> = FMT(ASSET,'R':DECIMAL)
            RET<CPTD+1,14> = YPERIOD
        END
        CALL CALC.BENCHMARK.PERF(BENCH.NAME,START.DATE,START.DATE,BENCH.RET)
        BENCH.RET = FMT(BENCH.RET,'R':DECIMAL)
        RET<CPTD+1,16> = BENCH.RET

        CALL CALC.BENCHMARK.PERF(BENCH.NAME,START.DATE,END.DATE,BENCH.CUM)
        BENCH.CUM = FMT(BENCH.CUM,'R':DECIMAL)
        RET<CPTD+1,17> =BENCH.CUM

        CPTD += 1
    NEXT I

    CONVERT VM TO "*" IN RET

    IF E THEN
        ENQ.MSG = E
        CALL TXT(ENQ.MSG)
        ENQ.ERROR = ENQ.MSG
    END
    RETURN

*========================================================================
* Subroutines
*========================================================================
*

*----------------------
GET.PERF.ENQ.SELECTION:
*----------------------

    GOSUB GET.CALC.METHOD
    GOSUB GET.BENCHMARK
    GOSUB GET.PERF.TYPE
    GOSUB GET.DECIMAL.RANGE
    GOSUB GET.START.DATE
    GOSUB GET.END.DATE
    RETURN

*---------------
GET.CALC.METHOD:
*---------------

    CALC.METHOD = R.AM.PERF.PARAMETER<AM.SSP.PERF.METHOD>   ;* BG_100010644 S/E
    LOCATE 'CALC.METHOD' IN D.FIELDS<1> SETTING POS THEN
        CALC.METHOD = UPCASE(D.RANGE.AND.VALUE<POS>)        ;* EN_10002364 S

        BEGIN CASE
        CASE CALC.METHOD[1,1] EQ 'D'
            CALC.METHOD = 'DAILY'
        CASE CALC.METHOD[1,1] EQ 'M'
            CALC.METHOD = 'MODIFIED DIETZ'
        CASE 1
            ENQ.ERROR = 'Invalid calculation method ':DQUOTE(CALC.METHOD)
            RETURN  ;* EN_10002364 E
        END CASE
    END
    RETURN

*-------------
GET.BENCHMARK:
*-------------

    LOCATE 'BENCHMARK' IN D.FIELDS<1> SETTING POS THEN
        BENCH.NAME = D.RANGE.AND.VALUE<POS>
    END ELSE
        BENCH.NAME = R.AM.COMPOSITE<AM.COMP.BENCHMARK>
    END
    RETURN

*-------------
GET.PERF.TYPE:
*-------------
* CI_10042404 - S
    G.OR.N = "N"
    G.OR.N.TEXT = "NET OF FEES"
    PERF.TYPES = R.AM.PERF.PARAMETER<AM.SSP.PERF.TYPE>

    LOCATE 'GROSS.OR.NET' IN D.FIELDS<1> SETTING POS THEN
        GROSS.NET = UPCASE(D.RANGE.AND.VALUE<POS>)
        LOCATE GROSS.NET IN PERF.TYPES<1,1> SETTING G.N.POS THEN
            G.OR.N = "G"
            G.OR.N.TEXT = "GROSS OF FEES"
        END ELSE
            IF GROSS.NET[1,1] NE "N" THEN
                ENQ.ERROR = "Invalid Performance Type"
            END
        END
    END
* CI_10042404 - E
    RETURN

*-----------------
GET.DECIMAL.RANGE:
*-----------------

    LOCATE 'DECIMAL.RANGE' IN D.FIELDS<1> SETTING POS THEN
        DECIMAL = D.RANGE.AND.VALUE<POS>
        IF DECIMAL LT 0 OR DECIMAL > 6 THEN
            DECIMAL = 6
        END
    END ELSE
        IF R.AM.PERF.PARAMETER<AM.SSP.PERF.DECIMAL> THEN
            DECIMAL = R.AM.PERF.PARAMETER<AM.SSP.PERF.DECIMAL>
        END ELSE
            DECIMAL = 6
        END
    END
    RETURN

*--------------
GET.START.DATE:
*--------------

    LOCATE 'START.DATE' IN D.FIELDS<1> SETTING POS THEN
        START.DATE = D.RANGE.AND.VALUE<POS>
        START.YEAR = D.RANGE.AND.VALUE<POS>[1,4]
        IF ICONV(START.DATE,"D") < ICONV(R.AM.COMPOSITE<AM.COMP.START.DATE>,"D") THEN
            START.PERIOD = R.AM.COMPOSITE<AM.COMP.START.DATE>[1,6]
            START.MONTH = START.PERIOD[2]
            START.YEAR = R.AM.COMPOSITE<AM.COMP.START.DATE>[1,4]
        END ELSE
            START.PERIOD = START.DATE[1,6]
            START.MONTH = START.PERIOD[2]
            IF START.MONTH = '12' THEN
                START.MONTH = '01'
                START.YEAR = START.DATE[1,4] + 1
            END ELSE
                START.MONTH = START.MONTH + 1
                START.YEAR = START.DATE[1,4]
            END
        END
    END ELSE
        START.DATE = R.AM.COMPOSITE<AM.COMP.START.DATE>
        START.PERIOD = R.AM.COMPOSITE<AM.COMP.START.DATE>[1,6]
        START.MONTH = START.PERIOD[2]
        START.YEAR = R.AM.COMPOSITE<AM.COMP.START.DATE>[1,4]
    END
    T.NAME = ''
    CALL GET.LAST.DOM(START.PERIOD,'','',T.NAME)  ;* EN_10002364 S
    START.MONTH = T.NAME[6,3] ;* EN_10002364 E
    RETURN

*------------
GET.END.DATE:
*------------

    LOCATE 'END.DATE' IN D.FIELDS<1> SETTING POS THEN
        END.DATE = D.RANGE.AND.VALUE<POS>
        END.PERIOD = D.RANGE.AND.VALUE<POS>[1,6]
        END.YEAR = D.RANGE.AND.VALUE<POS>[1,4]
        IF R.AM.COMPOSITE<AM.COMP.CLOSE.DATE> THEN
            IF ICONV(END.DATE,"D") LE ICONV(R.AM.COMPOSITE<AM.COMP.CLOSE.DATE>,"D") THEN
                END.PERIOD = END.DATE[1,6]
                END.YEAR = END.DATE[1,4]
                END.MONTH = 'DEC'
            END ELSE
                GOSUB SET.COMP.CLOSE.DATE
            END
        END ELSE
            END.PERIOD = TODAY[1,6]
            END.MONTH = 'DEC'
            END.YEAR = TODAY[1,4] - 1
        END
    END ELSE
        IF R.AM.COMPOSITE<AM.COMP.CLOSE.DATE> THEN
            END.DATE = R.AM.COMPOSITE<AM.COMP.CLOSE.DATE>
            GOSUB SET.COMP.CLOSE.DATE
        END ELSE
            END.DATE = TODAY
            END.MONTH = '12'
            END.PERIOD = TODAY[1,4]:END.MONTH
            END.YEAR = TODAY[1,4] - 1
        END

    END

    T.NAME = ''
    CALL GET.LAST.DOM(END.PERIOD,'','',T.NAME)    ;* EN_10002364 S
    END.MONTH = T.NAME[6,3]   ;* EN_10002364 E
    RETURN

*-------------------
SET.COMP.CLOSE.DATE:
*-------------------
    END.PERIOD = R.AM.COMPOSITE<AM.COMP.CLOSE.DATE>[1,6]
    END.YEAR = R.AM.COMPOSITE<AM.COMP.CLOSE.DATE>[1,4]
    MONTH = END.PERIOD[2]
    IF MONTH > 1 AND MONTH <= 12 THEN
        END.PERIOD = END.PERIOD - 1
    END ELSE
        MONTH = 12
        END.YEAR = END.YEAR - 1
        END.PERIOD = END.YEAR:MONTH
    END
    RETURN
*----------------
CALC.YEARLY.PERF:
*----------------

    IF G.OR.N[1,1] = "N" THEN
        IF CALC.METHOD[1,1] = "D" THEN
            MY.AM.COMP.YEARLY.HIST.W = AM.COMP.YEARLY.HIST.CP.RET.W.D
            MY.AM.COMP.YEARLY.HIST.EW = AM.COMP.YEARLY.HIST.CP.RET.EQW.D
        END ELSE
            MY.AM.COMP.YEARLY.HIST.W = AM.COMP.YEARLY.HIST.CP.RET.W.MD
            MY.AM.COMP.YEARLY.HIST.EW = AM.COMP.YEARLY.HIST.CP.RET.EQW.MD
        END
    END ELSE
        IF CALC.METHOD[1,1] = "D" THEN
            MY.AM.COMP.YEARLY.HIST.W = AM.COMP.YEARLY.HIST.P.CP.RET.W.D
            MY.AM.COMP.YEARLY.HIST.EW = AM.COMP.YEARLY.HIST.P.CP.RET.EQW.D
        END ELSE
            MY.AM.COMP.YEARLY.HIST.W = AM.COMP.YEARLY.HIST.P.CP.RET.W.MD
            MY.AM.COMP.YEARLY.HIST.EW = AM.COMP.YEARLY.HIST.P.CP.RET.EQW.MD
        END
    END
    GOSUB CALC.CUMULATIVE.PERF
    RETURN

*--------------------
CALC.CUMULATIVE.PERF:
*--------------------

    RET<CPTD+1,6> = FMT(YEARLY.REC<MY.AM.COMP.YEARLY.HIST.W>,'R':DECIMAL)
    RET<CPTD+1,7> = FMT(YEARLY.REC<MY.AM.COMP.YEARLY.HIST.EW>,'R':DECIMAL)
    FOR J = START.YEAR TO PREV.YEAR
        NEXT.PERIOD = START.YEAR + CPTI
        COMP.NEXT.ID = COMPOSITE.ID:".":NEXT.PERIOD
        CALL F.READ(FN.AM.COMPOSITE.YEARLY.HIST, COMP.NEXT.ID, YEARLY.REC, F.AM.COMPOSITE.YEARLY.HIST, YERR)
        IF NOT(YERR) THEN
            CUM.WT = CUM.WT * (1 + YEARLY.REC<MY.AM.COMP.YEARLY.HIST.W>/100)
            CUM.WT.Y = (CUM.WT - 1) * 100
            CUM.E.WT = CUM.E.WT * (1 + YEARLY.REC<MY.AM.COMP.YEARLY.HIST.EW>/100)
            CUM.E.WT.Y = (CUM.E.WT - 1) * 100
        END
        CPTI += 1
    NEXT J
    RETURN

* EN_10003191 - S
*---------------------------------------------------------------------------------------------
DAS.INTERFACE:
*-------------

      CALL DAS(DAS.FILE.NAME,DAS.LIST,DAS.ARGS,DAS.FILE.SUFFIX)

      RETURN
*---------------------------------------------------------------------------------------------
* EN_10003191 - E

*------------
FATAL.ERROR:
*------------

    TEXT = E
    CALL FATAL.ERROR('AM.GET.PERF.COMP.Y') 
END
