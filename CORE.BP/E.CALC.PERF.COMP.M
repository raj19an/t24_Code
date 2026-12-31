*-----------------------------------------------------------------------------
* <Rating>141</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.CALC.PERF.COMP.M(SORT.ARRAY)
!----------------------------------------------------------------------!
*GLOBUS_BG_100000806 -Bug Fix
*Date: 22/05/02
! Location     : Asset Management Team Chennai.                         !
!                                                                      !
! Nofile enquiry routine is attached TO enquiry AM.PERF.COMP.M         !
! Routine calculates Performance of composites ON A monthly basis AND  !
! displayes details FOR A month.                                       !
!                                                                      !
! Calculation Method is taken FROM AM.PERF.PARAMETER                        !
!                                                                      !
! Routine can calculate performance IN both the methods                !
! Daily method / Modified Dietz Method                                 !
!                                                                      !
! , COMP NO, CALC.METHOD are collected AS arguments IN enquiry      !
!                                                                      !
!----------------------------------------------------------------------!
*
* 09/11/2004 - EN_10002364
*              T24 browser compatibility
*
* 22/03/06 - BG_100010644
*            Multi-Book issues: AM.PERF.PARAMETER
*            Replace DBRs of AM.PERF.PARAMETER with call to
*            EB.READ.PARAMETER to comply with multi-book processing
*            rules.
*
* 30/03/06 - CI_10040167
*            Cumulative performance is wrongly calculated
*
* 05/07/06 - CI_10042404
*            Warning message encountered while compilation
*
*07/12/06 - CI_10045960
*            Variable uninitilised and divide by zero while running enquiry
************************************************************************

$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.SC.PERF.DETAIL
$INSERT I_F.AM.COMPOSITE
$INSERT I_F.AM.COMPOSITE.HIST
$INSERT I_F.SEC.ACC.MASTER
$INSERT I_ENQUIRY.COMMON
$INSERT I_F.AM.PERF.PARAMETER
$INSERT I_F.AM.BENCHMARK.PERF

      T.END.DATE=''
      T.Y.MKT.VAL=''
      T.Y.NET.FLOW=''
      T.PERF.MONTH=''
      CTR = ''
      PRT.START.DATE = ''
      ANNEE.TRAITEE = ''
      SEL.START.DATE = ''
      SEL.END.DATE = ''
      END.VAL = '0'
      START.MONTH = ''
      CLOSED.MONTH = ''
      DATE.CUMUL.BEGIN = 0
      NOT.START.DATE = ''
      CALC.DECIMAL = ''
      DECIMAL.FORMAT = ''
      FIRST.TIME = 'Y'
      BENCH.RET = 0
      BENCH.CUM = 0
      CUM.GOF = 0
      START.DATE.R = 0

*CI_10045960 -S
    VALUATION.DATE = ''
    NBR.PORT = ''
    END.MKT.VAL = ''
    TOT.MAN.ASS = ''
    PCENT.TOT.MAN.ASS = ''
    WEIGHTED = ''
    EQUAL.WT = ''
    CUM.WT = ''
    CUM.EQ.WT = ''
    MY.STATUS = ''
*CI_10045960 -E
      OUT.ARRAY= ''
      GOSUB INITIALISE

      IF E THEN              ; * EN_10002364 S
         ENQ.TRANS = E
         CALL TXT(ENQ.TRANS)
         ENQ.ERROR = E
         RETURN
      END                    ; * EN_10002364 E

      IF NOT(ENQ.ERROR) THEN ; * EN_10002364 S/E
      LOOP                               ; * boucle pour traiter toutes les annees du portfeuille
         IF SEL.END.DATE[1,4] GE ANNEE.TRAITEE THEN          ; * on traite dusqu'a la date de creation du portfeuille
            Y.C.YEAR = ANNEE.TRAITEE
            T.Y.MKT.VAL = 0
            T.Y.NET.FLOW = 0
            T.PERF.MONTH = 0
            GOSUB PROCESS.RECORDS
            ANNEE.TRAITEE = ANNEE.TRAITEE + 1
         END ELSE
            GOSUB SORT.OUT.ARRAY
            RETURN
         END
      REPEAT
      END

RETURN

*----------
INITIALISE:
*----------
      LOCATE 'COMP.NO' IN D.FIELDS<1> SETTING POS THEN
         Y.COMP.NO = D.RANGE.AND.VALUE<POS>
      END


      LOCATE 'END.DATE' IN D.FIELDS<1> SETTING POS THEN
         SEL.END.DATE = D.RANGE.AND.VALUE<POS>     ; * YEAR FROM SELECTION
      END ELSE
         END.DATE = TODAY
         SEL.END.DATE = TODAY
      END

      TODAY.DATE = TODAY
      IF SEL.END.DATE > TODAY.DATE THEN
         SEL.END.DATE = TODAY
      END

      FN.AM.PERF.PARAMETER = 'F.AM.PERF.PARAMETER' ; * BG_100010644 S
      F.AM.PERF.PARAMETER  = ''
      CALL OPF(FN.AM.PERF.PARAMETER,F.AM.PERF.PARAMETER)

      YERR = ''
      CALL EB.READ.PARAMETER(FN.AM.PERF.PARAMETER,'N','',R.AM.PERF.PARAMETER,'',F.AM.PERF.PARAMETER,YERR)
      CALC.METHOD = R.AM.PERF.PARAMETER<AM.SSP.PERF.METHOD> ; * BG_100010644 E

      LOCATE 'CALC.METHOD' IN D.FIELDS<1> SETTING POS THEN
         CALC.METHOD = UPCASE(D.RANGE.AND.VALUE<POS>)    ;* EN_10002364 S

         BEGIN CASE
            CASE CALC.METHOD[1,1] EQ 'D'
               CALC.METHOD = 'DAILY'
            CASE CALC.METHOD[1,1] EQ 'M'
               CALC.METHOD = 'MODIFIED DIETZ'
            CASE 1
                ENQ.ERROR = 'Invalid calculation method ':DQUOTE(CALC.METHOD)
                RETURN                   ;* EN_10002364 E
         END CASE
      END


      CALC.DECIMAL = R.AM.PERF.PARAMETER<AM.SSP.PERF.DECIMAL> ; * BG_100010644 S/E
      IF CALC.DECIMAL EQ '' THEN
         CALC.DECIMAL = 6
      END
      DECIMAL.FORMAT = '14R':CALC.DECIMAL

      LOCATE 'DECIMAL.RANGE' IN D.FIELDS<1> SETTING POS THEN
         CALC.DECIMAL = D.RANGE.AND.VALUE<POS>
         IF CALC.DECIMAL LT 0 OR CALC.DECIMAL GT 6 THEN
            CALC.DECIMAL = 6
         END
         DECIMAL.FORMAT = '14R':CALC.DECIMAL
      END
* CI_10042404
     PERF.TYPES = R.AM.PERF.PARAMETER<AM.SSP.PERF.TYPE>
     G.OR.N = "N"
     G.OR.N.TEXT = "NET OF FEES"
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
      F.AM.COMPOSITE = ''
      FN.AM.COMPOSITE = 'F.AM.COMPOSITE'
      CALL OPF(FN.AM.COMPOSITE,F.AM.COMPOSITE)
      R.AM.COMPOSITE = ''

      COMPID = Y.COMP.NO
      ER = ''
      CALL F.READ(FN.AM.COMPOSITE,COMPID,R.AM.COMPOSITE,F.AM.COMPOSITE,ER)
      LOCATE 'START.DATE' IN D.FIELDS<1> SETTING POS THEN
         SEL.START.DATE = D.RANGE.AND.VALUE<POS>   ; * YEAR FROM SELECTION
         Y.C.YEAR = D.RANGE.AND.VALUE<POS>[1,4]    ; * YEAR FOR CALCUL ROUTINE
         START.DATE.R = D.RANGE.AND.VALUE<POS>
         ANNEE.TRAITEE = D.RANGE.AND.VALUE<POS>[1,4]
      END ELSE
         SEL.START.DATE = R.AM.COMPOSITE<AM.COMP.START.DATE>
         ANNEE.TRAITEE =SEL.START.DATE[1,4]
      END
      LOCATE 'BENCHMARK' IN D.FIELDS<1> SETTING POS THEN
         BENCH.NAME=D.RANGE.AND.VALUE<POS>
      END ELSE
         BENCH.NAME=R.AM.COMPOSITE<AM.COMP.BENCHMARK>
      END
      REF.CURR = R.AM.COMPOSITE<AM.COMP.CURRENCY.REF>

      IF R.AM.COMPOSITE<AM.COMP.START.DATE> NE '' THEN
         PRT.START.DATE = R.AM.COMPOSITE<AM.COMP.START.DATE>
         IF DATE.CUMUL.BEGIN EQ 0 THEN   ; * IF START.DATE EMPTY
            DATE.CUMUL.BEGIN = R.AM.COMPOSITE<AM.COMP.START.DATE>
         END
         IF DATE.CUMUL.BEGIN LT R.AM.COMPOSITE<AM.COMP.START.DATE> THEN          ; * IF DATE.CUMUL.BEGIN < START.PERFORM
            DATE.CUMUL.BEGIN = R.AM.COMPOSITE<AM.COMP.START.DATE>
         END
      END
      START.MONTH = R.AM.COMPOSITE<AM.COMP.START.DATE>[5,2]  ; * MONTH OF OPENED COMPOSITE
      CLOSED.MONTH = R.AM.COMPOSITE<AM.COMP.CLOSE.DATE>[5,2]           ; * MONTH OF CLOSED COMPOSITE
****



      IF SEL.START.DATE LE PRT.START.DATE THEN
         SEL.START.DATE = PRT.START.DATE
      END

      RETURN




*---------------
PROCESS.RECORDS:
*---------------

      FOR CNT = 1 TO 12



         START.DATE = Y.C.YEAR:FMT(1,"2'0'R")
         CALL GET.LAST.DOM(START.DATE,END.DATE,'','')
         IF CNT < 10 THEN
            START.DATE = Y.C.YEAR:'0':CNT:'01'
         END ELSE
            START.DATE = Y.C.YEAR:CNT:'01'
         END

         IF CNT = 1 THEN
            END.DATE = END.DATE[1,4]:'0131'
         END
         IF CNT = 2 THEN
            END.DATE = END.DATE[1,4]:'0228'
         END
         IF CNT = 3 THEN
            END.DATE = END.DATE[1,4]:'0331'
         END
         IF CNT = 4 THEN
            END.DATE = END.DATE[1,4]:'0430'
         END
         IF CNT = 5 THEN
            END.DATE = END.DATE[1,4]:'0531'
         END
         IF CNT = 6 THEN
            END.DATE = END.DATE[1,4]:'0630'
         END
         IF CNT = 7 THEN
            END.DATE = END.DATE[1,4]:'0731'
         END
         IF CNT = 8 THEN
            END.DATE = END.DATE[1,4]:'0831'
         END
         IF CNT = 9 THEN
            END.DATE = END.DATE[1,4]:'0930'
         END
         IF CNT = 10 THEN
            END.DATE = END.DATE[1,4]:'1031'
         END
         IF CNT = 11 THEN
            END.DATE = END.DATE[1,4]:'1130'
         END
         IF CNT = 12 THEN
            END.DATE = END.DATE[1,4]:'1231'
         END


         IF DATE.CUMUL.BEGIN[1,4] = ANNEE.TRAITEE THEN
            START.DATE = DATE.CUMUL.BEGIN
         END
****
         F.AM.COMPOSITE.HIST = ''
         FN.AM.COMPOSITE.HIST = 'F.AM.COMPOSITE.HIST'
         CALL OPF(FN.AM.COMPOSITE.HIST,F.AM.COMPOSITE.HIST)
         R.AM.COMPOSITE.HIST = ''

         COMPID = Y.COMP.NO:'.':END.DATE[1,6]
         ER = ''
         CALL F.READ(FN.AM.COMPOSITE.HIST,COMPID,R.AM.COMPOSITE.HIST,F.AM.COMPOSITE.HIST,ER)

         VALUATION.DATE = R.AM.COMPOSITE.HIST<AM.COMP.HIST.VALUATION.DATE>
         NBR.PORT = R.AM.COMPOSITE.HIST<AM.COMP.HIST.NB.PORTFOLIOS>
         END.MKT.VAL = R.AM.COMPOSITE.HIST<AM.COMP.HIST.TOT.END.M.VALUE> / 1000
         TOT.MAN.ASS = R.AM.COMPOSITE.HIST<AM.COMP.HIST.TOT.D.PTF.V.END.M> / 1000
*CI_10045960 -S
         IF TOT.MAN.ASS THEN
            PCENT.TOT.MAN.ASS = END.MKT.VAL / TOT.MAN.ASS * 100
         END
*CI_10045960 -E
         IF G.OR.N = 'N' THEN
            IF CALC.METHOD = 'DAILY' THEN
               WEIGHTED = R.AM.COMPOSITE.HIST<AM.COMP.HIST.CP.RET.W.D>
               EQUAL.WT = R.AM.COMPOSITE.HIST<AM.COMP.HIST.CP.RET.EQW.D>
            END ELSE
               WEIGHTED = R.AM.COMPOSITE.HIST<AM.COMP.HIST.CP.RET.W.MD>
               EQUAL.WT = R.AM.COMPOSITE.HIST<AM.COMP.HIST.CP.RET.EQW.MD>
            END
         END ELSE
* LINE DELETED - CI_10042404
            IF CALC.METHOD = 'DAILY' THEN
                WEIGHTED = R.AM.COMPOSITE.HIST<AM.COMP.HIST.P.CP.RET.W.D>
                EQUAL.WT = R.AM.COMPOSITE.HIST<AM.COMP.HIST.P.CP.RET.EQW.D>
            END ELSE
                WEIGHTED = R.AM.COMPOSITE.HIST<AM.COMP.HIST.P.CP.RET.W.MD
                EQUAL.WT = R.AM.COMPOSITE.HIST<AM.COMP.HIST.P.CP.RET.EQW.MD>
            END
         END
*
* Few lines deleted CI_10040167 - S/E
*
         IF END.DATE[1,6] GE SEL.START.DATE[1,6] THEN
            IF END.DATE[1,6] LE SEL.END.DATE[1,6] THEN
               GOSUB DISP.AREA
            END
         END

      NEXT CNT

      RETURN

DISP.AREA:
**********



      F.AM.BENCHMARK.PERF = ''
      FN.AM.BENCHMARK.PERF = 'F.AM.BENCHMARK.PERF'
      CALL OPF(FN.AM.BENCHMARK.PERF,F.AM.BENCHMARK.PERF)
      R.AM.BENCHMARK.PERF = ''
      ER.BEN = ''
      CALL F.READ(FN.AM.BENCHMARK.PERF,BENCH.NAME,R.AM.BENCHMARK.PERF,F.AM.BENCHMARK.PERF,ER.BEN)
      IF BENCH.NAME NE '' THEN
         CALL CALC.BENCHMARK.PERF(BENCH.NAME,START.DATE,END.DATE,BENCH.RET) ; * CI_10040167 - S/E
      END

      BENCH.RET = FMT(BENCH.RET,DECIMAL.FORMAT)
      IF BENCH.NAME NE '' THEN
         BENCH.CUM = 0
         CALL CALC.BENCHMARK.PERF(BENCH.NAME,SEL.START.DATE,END.DATE,BENCH.CUM) ; * CI_10040167 - S/E
      END
      BENCH.CUM = FMT(BENCH.CUM,DECIMAL.FORMAT)

      IF END.DATE[5,2] = '01' THEN
         MONTH = 'JAN  ':END.DATE[1,4]
      END
      IF END.DATE[5,2] = '02' THEN
         MONTH = 'FEB ':END.DATE[1,4]
      END
      IF END.DATE[5,2] = '03' THEN
         MONTH = 'MAR ':END.DATE[1,4]
      END
      IF END.DATE[5,2] = '04' THEN
         MONTH = 'APR ':END.DATE[1,4]
      END
      IF END.DATE[5,2] = '05' THEN
         MONTH = 'MAY ':END.DATE[1,4]
      END
      IF END.DATE[5,2] = '06' THEN
         MONTH = 'JUN ':END.DATE[1,4]
      END
      IF END.DATE[5,2] = '07' THEN
         MONTH = 'JUL ':END.DATE[1,4]
      END
      IF END.DATE[5,2] = '08' THEN
         MONTH = 'AUG ':END.DATE[1,4]
      END
      IF END.DATE[5,2] = '09' THEN
         MONTH = 'SEP ':END.DATE[1,4]
      END
      IF END.DATE[5,2] = '10' THEN
         MONTH = 'OCT ':END.DATE[1,4]
      END
      IF END.DATE[5,2] = '11' THEN
         MONTH = 'NOV ':END.DATE[1,4]
      END
      IF END.DATE[5,2] = '12' THEN
         MONTH = 'DEC ':END.DATE[1,4]
      END




      IF ER NE '' THEN
         T.Y.END.VAL = 'NO DATA FOUND '
         Y.NET.FLOW = ''
         PERF.MONTH = ''
         BENCH.RET = ''
         BENCH.CUM = ''
         FEES.FLOW = ''
         DAILY.GOF = ''
         CUM.GOF = ''
         MY.STATUS = ''
      END
*CI_10040167 - S
     CUM.WT = WEIGHTED
     CUM.EQ.WT = EQUAL.WT
     IF OUT.ARRAY THEN
         CTR = DCOUNT(OUT.ARRAY,FM)
         CUM.WT = WEIGHTED + FIELD(OUT.ARRAY<CTR>,'*',4)
         CUM.EQ.WT = EQUAL.WT + FIELD(OUT.ARRAY<CTR>,'*',5)
     END
     WEIGHTED = FMT(WEIGHTED,DECIMAL.FORMAT)
     EQUAL.WT = FMT(EQUAL.WT,DECIMAL.FORMAT)
     END.MKT.VAL = FMT(END.MKT.VAL,DECIMAL.FORMAT)
     TOT.MAN.ASS = FMT(TOT.MAN.ASS,DECIMAL.FORMAT)
     PCENT.TOT.MAN.ASS = FMT(PCENT.TOT.MAN.ASS,DECIMAL.FORMAT)
     CUM.WT = FMT(CUM.WT,DECIMAL.FORMAT)
     CUM.EQ.WT = FMT(CUM.EQ.WT,DECIMAL.FORMAT)
*CI_10040167 - E
      OUT.ARRAY<-1> = MONTH:"*":WEIGHTED:"*":EQUAL.WT:"*":CUM.WT:"*":CUM.EQ.WT:"*":NBR.PORT:'*':CALC.METHOD:'*':BENCH.RET:'*':BENCH.CUM:'*':END.MKT.VAL:'*':TOT.MAN.ASS:'*':PCENT.TOT.MAN.ASS:'*':MY.STATUS:'*':BENCH.NAME:'*':REF.CURR:'*':G.OR.N.TEXT

      RETURN

SORT.OUT.ARRAY:
      SORT.ARRAY=''
      TOT.FM = DCOUNT(OUT.ARRAY,FM)
      FOR CNT = TOT.FM TO 0 STEP -1
         SORT.ARRAY<-1> = OUT.ARRAY<CNT>
      NEXT CNT
      RETURN
   END
