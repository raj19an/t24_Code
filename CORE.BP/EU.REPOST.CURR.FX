* Version n dd/mm/yy  GLOBUS Release No. 200512 09/12/05
*-----------------------------------------------------------------------------
* <Rating>13</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE EU.REPOST.CURR.FX(FX.ID)
*************************************************************
* This will reverse outstanding FX accruals and FX.POSITIONS.
*  22/08/05 - EN_10002628
*             Multi-threading of EU EOD Process
*             Ref - SAR-2005-07-19-0008
*
*  28/10/05 - CI_10036031
*             Ensure that ID.NEW is set
*************************************************************
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.FOREX
$INSERT I_F.DATES
$INSERT I_F.ACCOUNT.CLASS
$INSERT I_F.EU.PARAMETER
$INSERT I_EU.REPOST.CURR.FX.COMMON

      GOSUB INITIALISE
      GOSUB REPOST.ACCRUALS
      RETURN
*
***********
INITIALISE:
***********
      ACCRUAL.LIST = ''                  ; * List of FX accruals to be re-posted
      NO.OF.ACCRUALS = ''
      ID.NEW = FX.ID
      RETURN
*
****************
REPOST.ACCRUALS:
*****************

      CALL F.MATREADU(FN.FOREX, FX.ID, MAT R.NEW, FX.AUDIT.DATE.TIME, FV.FOREX, "", "")
*
      REWRITE.IND = ''
      GOSUB FX.REB.FIELDS
*
      IF R.NEW(FX.VALUE.DATE.BUY) GT R.DATES(EB.DAT.PERIOD.END) AND R.NEW(FX.VALUE.DATE.SELL) GT R.DATES(EB.DAT.PERIOD.END) THEN
*
         MAT R.OLD = MAT R.NEW
         MAT R.NEW.LAST = ""
         STD.ENTRY = ''
*
** Post Accruals up to the period end date
*
         NEXT.DATE = R.DATES(EB.DAT.NEXT.WORKING.DAY)
         CALL FX.CHK.SPLIT.NXT.WRK.DAY(NEXT.DATE)
*
         ACCRUAL.FOREIGN.BOUGHT=0 ; ACCRUAL.FOREIGN.SOLD=0 ; ACCRUAL.LOCAL.BOUGHT=0 ; ACCRUAL.LOCAL.SOLD=0
         ACCRUAL.RATE.BOUGHT='' ; ACCRUAL.RATE.SOLD=''
         V$DATE=NEXT.DATE ; ER='' ; BOUGHT.NO.DAYS = '' ; SOLD.NO.DAYS = ''
         CALL FX.ACCRUAL.CALC(V$DATE,ACCRUAL.FOREIGN.BOUGHT,ACCRUAL.FOREIGN.SOLD,ACCRUAL.LOCAL.BOUGHT,ACCRUAL.LOCAL.SOLD,ACCRUAL.RATE.BOUGHT,ACCRUAL.RATE.SOLD,BOUGHT.NO.DAYS,SOLD.NO.DAYS,ER)
         IF ER='' THEN
            IF ACCRUAL.LOCAL.BOUGHT OR ACCRUAL.LOCAL.SOLD THEN
               ENTRIES=''
               CALL FX.ACCRUAL.ENTRIES(V$DATE,ACCRUAL.FOREIGN.BOUGHT,ACCRUAL.FOREIGN.SOLD,ACCRUAL.LOCAL.BOUGHT,ACCRUAL.LOCAL.SOLD,ACCRUAL.RATE.BOUGHT,ACCRUAL.RATE.SOLD,RESSWAPCR,RESSWAPDR,RESFWDCR,RESFWDDR,ENTRIES,ER)
               IF ER='' THEN
                  CALL FX.ACCRUAL.POSITION(ACCRUAL.FOREIGN.BOUGHT,ACCRUAL.FOREIGN.SOLD,ACCRUAL.LOCAL.BOUGHT,ACCRUAL.LOCAL.SOLD)
                  STD.ENTRY=ENTRIES ; GOSUB CALL.ACCOUNTING
                  GOSUB ACCRUALS.TO.DATE
                  REWRITE.IND=1
               END ELSE
                  CALL EXCEPTION.LOG('S','FX','EOD.FX','FX.ACCRUAL.ENTRIES','481','','',FX.ID,'',ER,'')
               END
            END
         END ELSE
            CALL EXCEPTION.LOG('S','FX','EOD.FX','FX.ACCRUAL.CALC','481','','',FX.ID,'',ER,'')
         END
*
         GOSUB REPOST.POSITIONS
*
         IF REWRITE.IND THEN
            MATWRITE R.NEW TO FV.FOREX, FX.ID
         END
*
      END
*
      RETURN
*****************
ACCRUALS.TO.DATE:
*****************
      IF ACCRUAL.LOCAL.BOUGHT THEN
         R.NEW(FX.BUY.ACC.TDATE.L)=OCONV(ICONV(R.NEW(FX.BUY.ACC.TDATE.L)-ACCRUAL.LOCAL.BOUGHT,LOCAL.FORMAT),LOCAL.FORMAT)
         IF ACCRUAL.FOREIGN.BOUGHT THEN
            IF R.NEW(FX.CURRENCY.BOUGHT)#LCCY THEN
               BUY.FORMAT='NO.OF.DECIMALS' ; CALL UPD.CCY(R.NEW(FX.CURRENCY.BOUGHT),BUY.FORMAT) ; BUY.FORMAT='MD':BUY.FORMAT
            END ELSE
               BUY.FORMAT=LOCAL.FORMAT
            END
            R.NEW(FX.BUY.ACC.TDATE.F)=OCONV(ICONV(R.NEW(FX.BUY.ACC.TDATE.F)-ACCRUAL.FOREIGN.BOUGHT,BUY.FORMAT),BUY.FORMAT)
         END
      END
      IF ACCRUAL.LOCAL.SOLD THEN
         R.NEW(FX.SEL.ACC.TDATE.L)=OCONV(ICONV(R.NEW(FX.SEL.ACC.TDATE.L)+ACCRUAL.LOCAL.SOLD,LOCAL.FORMAT),LOCAL.FORMAT)
         IF ACCRUAL.FOREIGN.SOLD THEN
            IF R.NEW(FX.CURRENCY.SOLD)#LCCY THEN
               SELL.FORMAT='NO.OF.DECIMALS' ; CALL UPD.CCY(R.NEW(FX.CURRENCY.SOLD),SELL.FORMAT) ; SELL.FORMAT='MD':SELL.FORMAT
            END ELSE
               SELL.FORMAT=LOCAL.FORMAT
            END
            R.NEW(FX.SEL.ACC.TDATE.F)=OCONV(ICONV(R.NEW(FX.SEL.ACC.TDATE.F)+ACCRUAL.FOREIGN.SOLD,SELL.FORMAT),SELL.FORMAT)
         END
      END
      RETURN
*
****************
CALL.ACCOUNTING:
****************
*
      PGM = "EOD.FX"
      TYPE = "SAO":FM:FM:"UPDATE.ACTIVITY"
      YCURR.NO = 0
      CALL EB.ACCOUNTING(PGM,TYPE,STD.ENTRY,"")
      STD.ENTRY = ''
*
      RETURN
*
*****************
REPOST.POSITIONS:
*****************
** Re-raise the positions for the FX deal
*
      MAT R.OLD = ''                     ; * Treat as new deal
      V$FUNCTION = "I":FM:'EU'           ; * Trigger rebuild of all current positions
      CALL FX.UPDATE.POSITION("", "")
*
      RETURN
*
**************
FX.REB.FIELDS:
**************
*
      IF R.NEW(FX.CURRENCY.BOUGHT) = LCCY OR R.NEW(FX.CURRENCY.SOLD) = LCCY THEN
         REWRITE.IND = 1
         R.NEW(FX.BUY.LCY.EQUIV) = ''
         R.NEW(FX.SEL.LCY.EQUIV) = ''
         R.NEW(FX.BUY.DAILY.ACC.L) = ''
         R.NEW(FX.BUY.ACC.TDATE.L) = ''
         R.NEW(FX.SEL.DAILY.ACC.L) = ''
         R.NEW(FX.SEL.ACC.TDATE.L) = ''
         R.NEW(FX.EQUIV.INT.SOLD) = ''
         R.NEW(FX.EQUIV.INT.BOUGHT) = ''
*
         CALL FX.LCY.EQUIV               ; * Recalculate the local equivalents
*
         CALL FX.ACCRUALS(RETURN.CODE)   ; *Recalculate the accruals
      END
      RETURN
   END
