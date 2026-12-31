* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>99</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE AM.SCE.INSERT.SCO(R.AM.SCENARIO, R.AM.SCENARIO.ORDER)
*========================================================================
* Method on AM.SCENARIO
* Insert a scenario order in a scenario record
* out   : R.AM.SCENARIO - scenario record
* in    : R.AM.SCENARIO.ORDER   - scenario order record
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

      IF R.AM.SCENARIO.ORDER = '' THEN RETURN

*===============================================================================
* Main controlling section
*===============================================================================

      IF R.AM.SCENARIO.ORDER<AM.SCO.SAM.CODE> = R.AM.SCENARIO<AM.SCE.SAM.CODE> THEN
         YAF = AM.SCE.SC.SELECTED
         YAV = DCOUNT(R.AM.SCENARIO<YAF>, VM) + 1

         FOR I = AM.SCO.SC.SELECTED TO AM.SCO.SC.ORDER
            R.AM.SCENARIO<YAF,YAV> = R.AM.SCENARIO.ORDER<I>
            YAF += 1
         NEXT I

      END

      RETURN

   END
