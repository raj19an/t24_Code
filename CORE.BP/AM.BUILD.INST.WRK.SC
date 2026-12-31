* Version n dd/mm/yy  GLOBUS Release No. 200511 31/10/05
*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE AM.BUILD.INST.WRK.SC(SEC.TXN.ID)

*-----------------------------------------*
*
* 09/03/05 - CI10028036
*
*           Record routine for the Batch job AM.BUILD.INST.WRK.SC.
*           This routine in turn builds the workfile with a list of
*           security transactions for the various portfolios and security
*           instruments involved in the transactions.
*-----------------------------------------*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_AM.SEGMENTATION.COMMON
$INSERT I_AM.SECURITIES.COMMON

      CALL AM.SECURITIES.COMMON.PROCESS(SEC.TXN.ID)

      RETURN
   END
