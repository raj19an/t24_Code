* Version 3 29/09/00  GLOBUS Release No. G14.1.01 04/12/03
*-----------------------------------------------------------------------------
* <Rating>-1</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE GROUP.ACCRUAL.COB(LIST.KEY)
*
***********************************************************************
*
*
************************************************************************
*
* Modifications
* =============
*
*
* 25/07/05 - EN_10002526
*            Group Accrual performance
* 30/09/05 - CI_10035200
*            Don't delete if a static change record
*
************************************************************************
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_GROUP.ACCRUAL.COM
*
************************************************************************
*
    CACHE.OFF = ""
    PROCESS.DATE = FIELD(LIST.KEY,'-',2)
    IF PROCESS.DATE THEN      ;* From activation file
        CALL F.DELETE(FN.GROUP.ACCRUAL.ONLINE.LIST,LIST.KEY)
    END
    CALL BUILD.GROUP.ACCRUAL(LIST.KEY)
    RETURN
**************************************************

END
