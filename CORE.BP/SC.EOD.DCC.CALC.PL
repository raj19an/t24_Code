* Version 6 12/06/01  GLOBUS Release No. G12.0.00 29/06/01
    SUBROUTINE SC.EOD.DCC.CALC.PL(DIV.COUP.CUS.ID)
*
**********************************************************************
* This subroutine has been written to be run at end of day to update
* the file SC.SEC.ACC.PL with details of Realized and Unrealized Proft
* and loss that have occured in this working day.
*
**********************************************************************
* 10/10/2002 - GLOBUS_EN_10001404
*              Routine separated from SC.EOD.CALC.PL as part of MT.
*              This routines processes Div Coup cus transaction details
*              and updates the SC.SEC.ACC.PL of every SAM involved.
* 08/08/2003 - GLOBUS_CI_10011598
*            Program extracted for cross compilation purpose.
*            I_SC.EOD.CALC.PL.COMMON has under gone change
**********************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.DATES
    $INSERT I_F.USER
    $INSERT I_F.COMPANY
    $INSERT I_F.DIV.COUP.CUS
    $INSERT I_SC.EOD.CALC.PL.COMMON
***********************************************************************

    K.SEC.ACC = ''

    K.SEC.ACC = FIELD(DIV.COUP.CUS.ID,'.',5)
    IF K.SEC.ACC THEN
        CALL SC.EOD.COUPON.PL(K.SEC.ACC,DIV.COUP.CUS.ID,'COUPSC')
    END

*
    RETURN

*********************************************************************** 
END
