*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*
*
      SUBROUTINE LI.BATCH.STAGE.I(LI.LIST.ID)
******************************************************
*
* 19/07/02 - EN_10000846
* Multi-threading of existing job LI.BATCH.STAGE.I
* This is the LOAD routine for the Multi-Threaded job
* LI.BATCH.STAGE.I
*
*         This new routine writes 'EOD.1' in field BATCH.STAGE in
*         LIMIT.PARAMETER. This indicates, current running batch
*         is SYSTEM.LIMIT.EOD1.
*********************************************************
$INSERT I_COMMON
$INSERT I_EQUATE
*
      CALL LI.SET.BATCH.STAGE('EOD.1')
*
      RETURN
   END
