************************************************************************
*
    SUBROUTINE SC.PORT.CONST.CON.BUILD(PORT.CONST.ID)
*
************************************************************************
* RECORD ROUTINE FOR SC.PORTFOLIO.CONSTRAINT.BUILD
*
* Modification History
*
* 10/06/10 - TASK 56965
*            Batch Job to create PORTFOLIO.CONSTRAINT.CONCAT file
*            which holds all the constraints set portfoliowise
*
***************************************************************************

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_SC.PORT.CONST.CON.BUILD.COMMON

    SEQ.NO = ''
    PORT.LIST = ''
    R.SC.PORTFOLIO.CONSTRAINT.CONCAT = ''

    SEQ.NO = FIELD(PORT.CONST.ID,'.',2)
    IF SEQ.NO AND NUM(SEQ.NO) THEN      ;* Ignore ID as company
        PORT.NO = FIELD(PORT.CONST.ID,'.',1)
        CALL CONCAT.FILE.UPDATE('F.PORTFOLIO.CONSTRAINT.CONCAT',PORT.NO,PORT.CONST.ID,'I',"AR")
    END
    RETURN
    END
