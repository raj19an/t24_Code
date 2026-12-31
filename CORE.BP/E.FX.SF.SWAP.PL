* Version 2 02/06/00  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>-31</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.FX.SF.SWAP.PL
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.FX.SF.SWAP
*
*************************************************************************
* Modifications:
* -------------
* 07/06/07 - EN_10003396
*            I-Descriptor Cleanup
*
*-----------------------------------------------------------------------
*************
MAIN.PROCESS:
*************
*

    GOSUB INITIALISATION
*
    GOSUB READ.FX.SF.SWAP.RECORD
*
    IF R.FX.SF.SWAP THEN
        IF R.FX.SF.SWAP<FX.SF.TOT.INT.BOUGHT> THEN
            O.DATA = -R.FX.SF.SWAP<FX.SF.TOT.INT.BOUGHT>
            O.DATA := '*':-R.FX.SF.SWAP<FX.SF.BUY.DAILY.ACC.F>
            O.DATA := '*':-R.FX.SF.SWAP<FX.SF.BUY.ACC.TDATE.F>
        END ELSE
            IF R.FX.SF.SWAP<FX.SF.TOT.INT.SOLD> THEN
                O.DATA = R.FX.SF.SWAP<FX.SF.TOT.INT.SOLD>
                O.DATA := '*':R.FX.SF.SWAP<FX.SF.SEL.DAILY.ACC.F>
                O.DATA := '*':R.FX.SF.SWAP<FX.SF.SEL.ACC.TDATE.F>
            END
        END
    END
*
    RETURN
*
************************************************************************
*
***************
INITIALISATION:
***************
*
    F.FX.SF.SWAP = ""
    CALL OPF("F.FX.SF.SWAP",F.FX.SF.SWAP)
*
    O.DATA = ""
    R.FOREX = ""
    FX.ID = ID
*
    RETURN
*
*************************************************************************
*
******************
READ.FX.SF.SWAP.RECORD:
******************
*
*  Read FX.SF.SWAP contract
*
    READ R.FX.SF.SWAP FROM F.FX.SF.SWAP, FX.ID ELSE
        R.FX.SF.SWAP = ""
    END
*
    RETURN
*
*************************************************************************
*
END

