* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE AZ.PROCESS.N.SCH(U.AC.ID)
****************************************************************
* This job handles the 'N' schedule process. Currently it calls
* az.process.int.repay, but needs to be re-written.
****************************************************************
* MODIFICATIONS:
* --------------
* 08/07/04  - EN_10002223
*             New routine.
************************************************************************
*
$INSERT I_COMMON
$INSERT I_EQUATE
*
      CALL AZ.PROCESS.INT.REPAY(U.AC.ID)
*
      RETURN
*
   END
