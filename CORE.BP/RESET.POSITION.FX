* Version 1 14/06/00  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>88</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE RESET.POSITION.FX(SAM.CODE,OPTION,R.AM.SCENARIO,R.AM.PRICE.SET,R.AM.POS)
*************************************************************************
* External routine set in AM.PARAMETER
* Delete FX positions in AM.POS
* in     : SAM.CODE --> portfolio code
* in     : OPTION<1> : session code
*          OPTION<2> : cash.ndays
*          OPTION<3> : INCLUDE_EXCLUDE accrued interest
* in     : R.AM.SCENARIO = scenario record
* in/out : R.AM.PRICE.SET = price set record
* in/out : R.AM.POS --> AM.POS record to be update
*************************************************************************
*
* 30/01/2003 - GLOBUS_EN_10001613 - Performance optimisation.
*
*************************************************************************

$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.AM.POS
*===============================================================================
*
*
*========================================================================
* Check parameters and default values section
*========================================================================

      IF SAM.CODE = '' THEN RETURN


*========================================================================
* Init. section
*========================================================================

      YPOS.TYPE = 'POSITION'
      YAPPLICATION = 'FX'


*===============================================================================
* Main controlling section
*===============================================================================

      NB.POS = DCOUNT(R.AM.POS<AM.POS.TYPE>, VM)
      FOR I = NB.POS TO 1 STEP -1
         IF R.AM.POS<AM.POS.TYPE, I> = YPOS.TYPE THEN
            IF R.AM.POS<AM.POS.APPLICATION, I> = YAPPLICATION THEN
               DEL R.AM.POS<AM.POS.TYPE, I>
               DEL R.AM.POS<AM.POS.APPLICATION, I>
               DEL R.AM.POS<AM.POS.OPTION, I>
               DEL R.AM.POS<AM.POS.CODE, I>
               DEL R.AM.POS<AM.POS.CURRENCY, I>
               DEL R.AM.POS<AM.POS.VALUATION, I>
               DEL R.AM.POS<AM.POS.NOMINAL, I>
            END
         END
      NEXT I


      RETURN

*========================================================================
* Subroutines
*========================================================================


*------------
FATAL.ERROR:
*------------

      TEXT = E
      CALL FATAL.ERROR('RESET.POSITION.FX')

      RETURN

   END
