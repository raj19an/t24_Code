* Version 3 02/06/00  GLOBUS Release No. G12.2.00 04/04/02
*-----------------------------------------------------------------------------
* <Rating>-1</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.GET.RE.OPEN.BAL
*
** Subroutine to extract the balance for a given report line
** in the currency specified in the selection CURRENCY
** from the common array C$BAL.ARRAY built in E.BUILD.RE.OPEN.BAL
**
** IN O.DATA = Report.Line
** OUT O.DATA = Balance
*
*******************************************************************
*
* CHANGE CONTROL
* --------------
*
* 08/10/98 - GB9801203
*            The search key contains a dot whereas it is expected
*            to have a -
*            Also the C$BAL.ARRAY fields are built in fields 1,2,3
*            whereas accesed from 1,3,4
*
* MODIFICATION.HISTORY:
* 07/11/02 - CI_10004620
*            Modification done to show OPENING.BALANCE & CLOSING.BALANCE
*
* 04/10/07 - BG_100015329
*            Changes done to get close balance correctly.
*
********************************************************************
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
*
    COMMON /CRBE/C$BAL.ARRAY
*
    LOCATE 'REPORT.NAME' IN ENQ.SELECTION<2,1> SETTING POS THEN
        REPNAME = ENQ.SELECTION<4,POS>
    END ELSE
        RETURN      ;* No report specified
    END

    LOCATE 'CURRENCY' IN ENQ.SELECTION<2,1> SETTING POS THEN
        CCY = ENQ.SELECTION<4,POS>
    END ELSE
        CCY = ''
    END
*
    OPEN.BAL = 0

    RKEY = O.DATA
    RKEY1 = REPNAME
    RKEY2 = FIELD(RKEY,'.',2)
    SEARCH.KEY = RKEY1:'-':RKEY2:'*':CCY

    LOCATE SEARCH.KEY IN C$BAL.ARRAY<1,1> SETTING POS THEN
        OPEN.BAL = C$BAL.ARRAY<3,POS>
    END
*
    IF OPEN.BAL = "" THEN
        OPEN.BAL = 0
    END
    O.DATA = OPEN.BAL
*
    RETURN
*
END

