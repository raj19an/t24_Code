* Version n dd/mm/yy  GLOBUS Release No. 200512 09/12/05
*-----------------------------------------------------------------------------
* <Rating>-31</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE EU.REVERSE.CURR.FX(FX.ID)
*****************************************************
*  22/08/05 - EN_10002628
*             Multi-threading of EU EOD Process
*             Ref SAR-2005-07-19-0008
*
*  28/10/05 - CI_10036031
*             Ensure that ID.NEW is set
*****************************************************
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.EU.PARAMETER
$INSERT I_F.FOREX
$INSERT I_F.DATES
$INSERT I_EU.REVERSE.CURR.FX.COMMON
*
** This will reverse outstanding FX accruals and FX.POSITIONS
*
      GOSUB INITIALISE
      GOSUB REVERSE.ACCRUALS
      RETURN
*
***********
INITIALISE:
**********
      APPLICATION = "FOREX"
      ID.NEW = FX.ID
      V = FX.AUDIT.DATE.TIME
*
      CALL FIND.CCY.MKT("FX", "1", "", "", "", "", "")
      RETURN
*
****************
REVERSE.ACCRUALS:
****************
*
      MAT R.NEW = ""
      CALL F.MATREADU(FN.FOREX, FX.ID, MAT R.NEW, FX.AUDIT.DATE.TIME, FV.FOREX, "", "")
*
      IF R.NEW(FX.VALUE.DATE.BUY) GT R.DATES(EB.DAT.PERIOD.END) AND R.NEW(FX.VALUE.DATE.SELL) GT R.DATES(EB.DAT.PERIOD.END) THEN
*
         MAT R.OLD = MAT R.NEW
         MAT R.NEW.LAST = ""
         YR.MULTI.STMT = ''
         CALL FX.REVERSE.ACCRUALS(YR.MULTI.STMT)
*
         V$FUNCTION = "R"
         CALL FX.UPDATE.POSITION("", "")
*
         IF YR.MULTI.STMT THEN
            TYPE = "SAO":FM:FM:"UPDATE.ACTIVITY"
            CALL EB.ACCOUNTING("FX", TYPE, YR.MULTI.STMT, "")
         END
*
** Re-set accrual figures to zero#
*
         R.NEW(FX.BUY.ACC.TDATE.L) = 0
         R.NEW(FX.BUY.ACC.TDATE.F) = 0
         R.NEW(FX.SEL.ACC.TDATE.L) = 0
         R.NEW(FX.SEL.ACC.TDATE.F) = 0
*
      END
*
      MATWRITE R.NEW ON FV.FOREX, FX.ID
*
      RETURN
*
   END
