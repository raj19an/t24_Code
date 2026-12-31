*-----------------------------------------------------------------------------
* <Rating>743</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE AM.COMPOSITE.EXCL.BUILD(P.AM.COMPOSITE, P.AM.PORTFOLIO, P.AM.PERIOD, R.AM.RULES.CODE, R.AM.RULES.STATUS)
*************************************************************************
* EN10000525    - Composite Generic exclusion
* Author        - Am team Chennai.
* Date Created  - 2002.05.22
*               -
*
* This subroutine is written to build the exclusion rules with
* the parameter sent.
*
* P.Am.Composite    = (Input)  Composite Id <Single>
* P.Am.Portfolio    = (Input)  Portfolio Id <Multi> Which Are
* Validated In The Called Routine
* P.Am.Period       = (Input)  Period For Apply The Rules, format
* should be "YYYYMM", assuming that the format sent would be correct.
* R.Am.Rules.Code   = (Return) Exclusion Codes <Subvalue> For Each
* PORTFOLIO
* P.Am.Rules.Status = (Return) Status Of Exclusion <Subvalue>
* Of Each Portfolio, Associated With The Code
*
* The existing rules available in the Am.Composites are considered
* to be maintained under the codes as 999 & 998 for consistancy sake.
* 999 - Value tolerance, 998 - Cash tolerance.
* The codes should be avaliable in the Am.Composite.Sp.Excl table.
* This should be supplied along with the release of Specific Exclusion.
*
* 26/09/02 - GLOBUS_EN_10001220
*          Conversion Of all Error Messages to Error Codes
* 08/11/2002 - GLOBUS_BG_100002633
*              FDM was changed to LDM in BV.GET.VALUATION.AMT
*
* 20/05/03 - EN_10001779
*
*             Reclaimable Tax Enhancements.
*             Changes were made to BV.GET.VALUATION.AMT
*             routine.
*
* 23/02/2006 - EN_10002831
*              COB Cleanup - Composite performance.
*
* 20/03/2006 - EN_10002852
*              COB Cleanup - Composite performance.
*
* 09/02/2007 - CI_10047114
*              Innapropriate use of CACHE.READ
*
* 26/10/09 - RTC 4897 - aleggett@temenos.com
*            4897: PWMCR - Build - ValuationTotals - Code
*            New parameter added to AM.GET.VALUATION.AMT 
*
**********************************************************************
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.AM.COMPOSITE
$INSERT I_F.SEC.ACC.MASTER
$INSERT I_F.AM.COMPOSITE.SP.EXCL
$INSERT I_AM.COMP.COMMON ; * EN_10002852

*-* OPEN FILES
      FDM = P.AM.PERIOD:"01"
      COMI = FDM
      CALL CDT("",COMI,"+32C")
      LDM = COMI[1,6]:"01"
      COMI = LDM
      CALL CDT("",COMI,"-1W")
      LDM = COMI
      GOSUB INIT.PARA
      GOSUB READ.AM.COMPOSITE

      RET.AM.RULES.CODE = '' ; RET.AM.RULES.STATUS = ''
      R.AM.RULES.CODE = '' ; R.AM.RULES.STATUS = ''

      CNT.PORT = DCOUNT(P.AM.PORTFOLIO,FM)
      FOR LOOP.PORT = 1 TO CNT.PORT
         EXCL.FLAG = 'I'
         RET.AM.RULES.CODE = ''
         RET.AM.RULES.STATUS = ''
         FLD.AM.PORTFOLIO = P.AM.PORTFOLIO<LOOP.PORT>
         GOSUB EXISTING.PROCESS
         GOSUB SP.EXCL.PROCESS
         R.AM.RULES.CODE<LOOP.PORT> = RET.AM.RULES.CODE
         R.AM.RULES.STATUS<LOOP.PORT> = EXCL.FLAG
      NEXT LOOP.PORT
      RETURN


EXISTING.PROCESS:

      GOSUB READ.PORTFOLIO
      END.VAL = ''

      VAL.TOL.ERR = 'N' ; CASH.TOL.ERR = 'N'

      IF R.AM.COMP<AM.COMP.EXCL.VAL.DUR> NE '' THEN
**
* BG_100002633 - Start
         TOT.COST.REF.CCY = 0
         CALL AM.GET.VALUATION.AMT(FLD.AM.PORTFOLIO, LDM, END.VAL,TOT.COST.REF.CCY) ; * EN_10002832 S/E
* BG_100002633 - End
**
* EN_10001779 - Start
         END.VAL = FIELD(END.VAL,'*',1)
* EN_10001779 - End
         IF TOL.PCT NE '' THEN
            IF MIN.PTF.VAL THEN
               IF END.VAL LT MIN.TOL.VAL THEN
                  VAL.TOL.ERR = 'Y'
               END
            END
            IF MAX.PTF.VAL THEN
               IF END.VAL GT MAX.TOL.VAL THEN
                  VAL.TOL.ERR = 'Y'
               END
            END
         END
**
         IF MIN.PTF.VAL THEN
            IF END.VAL LT MIN.PTF.VAL THEN
               VAL.TOL.ERR = 'Y'
            END
         END
**
         IF MAX.PTF.VAL THEN
            IF END.VAL GT MAX.PTF.VAL THEN
               VAL.TOL.ERR = 'Y'
            END
         END
**
      END
      IF R.AM.COMP<AM.COMP.EXCL.CASHFLOW.DUR> NE '' THEN
         IF CASH.FLOW.TOL NE '' THEN
            CALL AM.CHECK.CASHFLOW.TOL(FLD.AM.PORTFOLIO,FDM,LDM,CASH.FLOW.TOL,CASH.TOL.ERR)
         END ELSE
            CASH.TOL.ERR = 'N'
         END
***
      END
      IF VAL.TOL.ERR = "Y" THEN
         IF R.AM.COMP<AM.COMP.EXCL.VAL.DUR> EQ '0' THEN
            EXCL.FLAG = "S"
         END ELSE
            IF EXCL.FLAG NE "S" THEN EXCL.FLAG = "E"
         END
         IF RET.AM.RULES.CODE = '' THEN
            RET.AM.RULES.CODE = "999"
         END ELSE
            RET.AM.RULES.CODE = RET.AM.RULES.CODE:VM:"999"
         END
      END
      IF CASH.TOL.ERR = "Y" THEN
         IF R.AM.COMP<AM.COMP.EXCL.CASHFLOW.DUR> EQ '0' THEN
            EXCL.FLAG = "S"
         END ELSE
            IF EXCL.FLAG NE "S" THEN EXCL.FLAG = "E"
         END
         IF RET.AM.RULES.CODE = '' THEN
            RET.AM.RULES.CODE = "998"
         END ELSE
            RET.AM.RULES.CODE = RET.AM.RULES.CODE:VM:"998"
         END
      END

      RETURN
**



READ.PORTFOLIO:
*===============
*-* some where down the line the we have to use the common routine to get
*-* the information from VEH files

      ER = ""
      CALL F.READ(FN.SEC.ACC.MASTER,FLD.AM.PORTFOLIO,R.SEC.ACC.MASTER,F.SEC.ACC.MASTER,ER) ; * CI_10047114 - S/E ; * EN_10002831 S/E
      IF ER THEN
         ETEXT = "AM-MISS.SEC.ACC.MASTER.KEY":FM:FLD.AM.PORTFOLIO ; * EN_10002831 S/E
         CALL FATAL.ERROR(ETEXT)
      END

      RETURN
***


INIT.PARA:
*------------------*

      F.PGM.FILE = ''
      CALL OPF("F.PGM.FILE", F.PGM.FILE)
      RETURN



READ.AM.COMPOSITE:
*---------------------*

      ER = ""
      R.AM.COMP = ''
      AM.COMP.KEY = P.AM.COMPOSITE:".":P.AM.PERIOD
      CALL F.READ(FN.AM.COMPOSITE.ARC, AM.COMP.KEY, R.AM.COMP, F.AM.COMPOSITE.ARC, ER) ; * CI_10047114 - S/E ; * EN_10002831 S/E
      IF ER THEN                         ; * If the ARC doesn't exist use the current record composite rec, have to check this with pascal. This to avoid crash
         AM.COMP.KEY = P.AM.COMPOSITE
         CALL CACHE.READ('F.AM.COMPOSITE', AM.COMP.KEY, R.AM.COMP, ER) ; * EN_10002831 S/E
         IF ER THEN
            ETEXT ="AM-MISS.AM.COMPOSITE":FM:AM.COMP.KEY
            CALL FATAL.ERROR(ETEXT)
            RETURN
         END
      END

      ST.DT.AM.COMP = R.AM.COMP<AM.COMP.START.DATE>
      CL.DT.AM.COMP = R.AM.COMP<AM.COMP.CLOSE.DATE>
      MIN.PTF.VAL = R.AM.COMP<AM.COMP.MINIMUM.PTF.VALUE>
      MAX.PTF.VAL = R.AM.COMP<AM.COMP.MAXIMUM.PTF.VALUE>
      IF NOT(MIN.PTF.VAL) THEN MIN.PTF.VAL = 0
      IF NOT(MAX.PTF.VAL) THEN MAX.PTF.VAL = 0
      TOL.PCT = R.AM.COMP<AM.COMP.VALUE.TOLERANCE>
      MIN.TOL.VAL = MIN.PTF.VAL - (MIN.PTF.VAL * TOL.PCT / 100)
      MAX.TOL.VAL = MAX.PTF.VAL + (MAX.PTF.VAL * TOL.PCT / 100)
      CASH.FLOW.TOL = R.AM.COMP<AM.COMP.CASHFLOW.TOLERANCE>
      EX.VAL.DUR = R.AM.COMP<AM.COMP.EXCL.VAL.DUR>
      RETURN


SP.EXCL.PROCESS:

      SP.EXCL.COUNT = DCOUNT(R.AM.COMP<AM.COMP.SP.EXCL.CODE>,VM)

      FOR SP.EXCL.CTR = 1 TO SP.EXCL.COUNT
         IF R.AM.COMP<AM.COMP.SP.EXCL.DUR, SP.EXCL.CTR> NE '' THEN
            FLD.SP.EXCL.CODE = R.AM.COMP<AM.COMP.SP.EXCL.CODE, SP.EXCL.CTR>
            FLD.SP.EXCL.P1.V = R.AM.COMP<AM.COMP.SP.EXCL.P1.V, SP.EXCL.CTR>
            FLD.SP.EXCL.P2.V = R.AM.COMP<AM.COMP.SP.EXCL.P2.V, SP.EXCL.CTR>
            FLD.SP.EXCL.P3.V = R.AM.COMP<AM.COMP.SP.EXCL.P3.V, SP.EXCL.CTR>

            R.AM.COMPOSITE.SP.EXCL = '' ; * EN_10002831 S
            AM.COMPOSITE.SP.EXCL.ID = FLD.SP.EXCL.CODE
            CALL F.READ(FN.AM.COMPOSITE.SP.EXCL , AM.COMPOSITE.SP.EXCL.ID, R.AM.COMPOSITE.SP.EXCL,F.AM.COMPOSITE.SP.EXCL,YERR) ; * CI_10047114 - S/E
            ROUTINE = R.AM.COMPOSITE.SP.EXCL<AM.COMP.SP.EXCL.SP.EXCL.ROUTINE>
            R.PGM.FILE = ''
            YERR = ''
            FLD.SP.RETURN = ''
            CALL CACHE.READ('F.PGM.FILE', ROUTINE, R.PGM.FILE, YERR)
            IF NOT(YERR) THEN
               CALL @ROUTINE(FLD.AM.PORTFOLIO, FLD.SP.EXCL.P1.V, FLD.SP.EXCL.P2.V, FLD.EXCL.P3.V, FLD.SP.RETURN)
            END ; * EN_10002831 E
            IF FLD.SP.RETURN = "Y" THEN
               IF R.AM.COMP<AM.COMP.SP.EXCL.DUR, SP.EXCL.CTR> = '0' THEN
                  EXCL.FLAG = "S"
               END ELSE
                  IF EXCL.FLAG NE "S" THEN EXCL.FLAG = "E"
               END
               IF RET.AM.RULES.CODE = '' THEN
                  RET.AM.RULES.CODE = FLD.SP.EXCL.CODE
               END ELSE
                  RET.AM.RULES.CODE = RET.AM.RULES.CODE:VM:FLD.SP.EXCL.CODE
               END
            END

         END
      NEXT SP.EXCL.CTR

      RETURN

   END
