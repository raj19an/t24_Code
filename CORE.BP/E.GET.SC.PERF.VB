*-----------------------------------------------------------------------------
* <Rating>-2</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.GET.SC.PERF.VB(ENQUIRY.DATA)
********************************************************************************
*  Build routine attached to VB.Perf
*  for improving performance
********************************************************************************
*  Modifications
*  dd-mon-yyyy  : xxxx
*
* 14/05/07 - EN_10003329
*            Removal of Idesc.
********************************************************************************
    $INSERT I_EQUATE
    $INSERT I_COMMON
    $INSERT I_ENQUIRY.COMMON
********************************************************************************

    LOCATE "PORTFOLIO.ID" IN ENQUIRY.DATA<2,1> SETTING POS THEN
        IF ENQUIRY.DATA<3,POS> MATCHES "EQ":VM:"LK" THEN
            PORTFOLIO.ID = ENQUIRY.DATA<4,POS>
            DOTS.POS = INDEX(PORTFOLIO.ID,"...",1)
            IF DOTS.POS>0 THEN
                PORTFOLIO.ID = PORTFOLIO.ID[1,DOTS.POS-1]
            END
            FN.CONCAT.FILE = "F.SC.PERF.DETAIL.CONCAT"
            CALL OPF(FN.CONCAT.FILE,FV.CONCAT.FILE)
            CALL F.READ(FN.CONCAT.FILE,PORTFOLIO.ID,CONCAT.REC,FV.CONCAT.FILE,RET.CODE)
            ID.LIST = CONCAT.REC
            FORMLIST ID.LIST
        END
    END

* EN_10003329 - S
    LOCATE "PERFORMANCE" IN ENQUIRY.DATA<2,1> SETTING POS.PERF THEN
        ENQUIRY.DATA<2,-1> = "PERF.END.DAY"
        ENQUIRY.DATA<3,-1> = ENQUIRY.DATA<3,POS.PERF>
        ENQUIRY.DATA<4,-1> = (ENQUIRY.DATA<4,POS.PERF> / 100) + 1
    END
* EN_10003329 - E

    RETURN

*
END
*--(EndofRoutine:EGetScPerfVb)
