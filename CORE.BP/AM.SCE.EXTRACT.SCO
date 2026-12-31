* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>199</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE AM.SCE.EXTRACT.SCO(R.AM.SCENARIO.ORDER, R.AM.SCENARIO, ORDER.RANK)

*========================================================================
* Method on AM.SCENARIO
* Extract a scenario order from a scenario record
* out   : R.AM.SCENARIO.ORDER   - scenario order record
* in    : R.AM.SCENARIO - scenario record
* in    : ORDER.RANK    - Order rank in multivalue of scenario
*========================================================================
*
* 24/07/2002 - GLOBUS_BG_100001594 - New application
*
*========================================================================

$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.AM.SCENARIO
$INSERT I_F.AM.SCENARIO.ORDER

*========================================================================
* Check parameters and default values section
*========================================================================

      R.AM.SCENARIO.ORDER = ''
      IF R.AM.SCENARIO = '' THEN RETURN
      IF ORDER.RANK <= 0 THEN RETURN

*===============================================================================
* Main controlling section
*===============================================================================

      YAV = ORDER.RANK

      R.AM.SCENARIO.ORDER<AM.SCO.SAM.CODE> = R.AM.SCENARIO<AM.SCE.SAM.CODE>

      I = AM.SCO.SC.SELECTED
      FOR YAF = AM.SCE.SC.SELECTED TO AM.SCE.SC.ORDER
         R.AM.SCENARIO.ORDER<I> = R.AM.SCENARIO<YAF,YAV>
         I += 1
      NEXT YAF

      RETURN

   END
