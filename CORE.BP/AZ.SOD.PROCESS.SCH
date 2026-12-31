* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>-1</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE AZ.SOD.PROCESS.SCH(U.AC.ID)
************************************************************************
* This handles the schedule processing on split month ends.
* The actual processing is done by the eod routine. We just set the date
* and let the eod routine do the processing.
************************************************************************
* MODIFICATIONS:
* --------------
* 08/07/04  - EN_10002223
*             New routine.
************************************************************************
*
$INSERT I_COMMON
$INSERT I_EQUATE
*
      CALL AZ.EOD.PROCESS.SCH(U.AC.ID)   ; * Actual processingis done here...
*
      RETURN
*
   END
