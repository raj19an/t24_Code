* Version 3 02/06/00  GLOBUS Release No. G12.2.00 04/04/02
*-----------------------------------------------------------------------------
* <Rating>-56</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.BUILD.RE.OPEN.BAL
************************************************************************
** This subroutine will build an array of opening balances for CRB lines
** for a given date. The details will be held in memory in a common variable
** balance will be extracted  by a conversion routine in the enquiry
** The layout of the balance array is:
**   C$BAL.ARRAY<1,X>    - Report.Line*Ccy
**   C$BAL.ARRAY<2,x>    - Balance in CCY
**   C$BAL.ARRAY<3,x>    - Balance in LCY
*
** The report name and dates required will be extracted from ENQ.SELECTION
** specifically with the names:
** REPORT.NAME  - NAME of report
** SYSTEM.DATE  - Dates. The first value will assumed to the start of the
**                range and is INCLUSIVE
*************************************************************************
* MODIFICATION.HISTORY:
* 12/11/02 - CI_10004620
*            Modification done to show the OPENING.BALANCE & CLOSING.BALANCE correctly
*
* 20/09/07 - CI_10051478 / REF: HD0715726
*            Wrong Opening Balance in GENERAL.LEDGER enquiry,
*
* 04/10/07 - BG_100015329
*            Changes done to ignore those RE.STAT.LINE.BAL records which
*            are specific to CRB report usage.
*
*************************************************************************
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.RE.STAT.LINE.BAL
*
    COMMON/CRBE/C$BAL.ARRAY
*
    F.RE.STAT.LINE.BAL = ''
    YF.RE.STAT.LINE.BAL = 'F.RE.STAT.LINE.BAL'
    CALL OPF(YF.RE.STAT.LINE.BAL, F.RE.STAT.LINE.BAL)
*
    C$BAL.ARRAY = ''
*
    LOCATE 'REPORT.NAME' IN ENQ.SELECTION<2,1> SETTING POS THEN
        REPNAME = ENQ.SELECTION<4,POS>
    END ELSE
        RETURN      ;* No report specified
    END
*
    LOCATE 'SEL.DATE' IN ENQ.SELECTION<2,1> SETTING POS THEN          ;* CI_10004620 S/E
        START.DATE = ENQ.SELECTION<4,POS,1>[' ',1,1]        ;* Take first value only
    END ELSE
        RETURN      ;* No date specified
    END
*
** RE.STAT.LINE.BAL is stored by PERIOD.END, so we need to find out if
** SYSTEM.DATE defined was a working day. We then need to find the PERIOD
** END date for that date
*
    PERIOD.END = START.DATE
    CALL CDT('',PERIOD.END,'+1W-1C')    ;* Next Working Day -1
    IF PERIOD.END[5,2] NE START.DATE[5,2] THEN    ;* Get the end of month
        PERIOD.END = START.DATE[1,6]:'32'
        CALL CDT('',PERIOD.END,'-1C')   ;* Get the end of month
    END
*
    BAL.LIST = ''
    LOCATE 'CURRENCY' IN ENQ.SELECTION<2,1> SETTING POS THEN
        CCY = ENQ.SELECTION<4,POS>
    END ELSE
        CCY = ""    ;* CI_10004620 S/E
    END
*
* CI_10004620 S
    IF CCY THEN
        SEL.STMT = 'SELECT ':YF.RE.STAT.LINE.BAL:' WITH REPORT.NAME = ':REPNAME:' AND CURRENCY = ':CCY:' AND PERIOD.END.DATE = ':PERIOD.END:' BY REPORT.LINE'
    END ELSE
        SEL.STMT = 'SELECT ':YF.RE.STAT.LINE.BAL:' WITH REPORT.NAME = ':REPNAME:' AND PERIOD.END.DATE = ':PERIOD.END:' BY REPORT.LINE'
    END
*
* CI_10004620 E
    CALL EB.READLIST(SEL.STMT, BAL.LIST, '', '', '')
*
    LOOP
        REMOVE REP.KEY FROM BAL.LIST SETTING YD
    WHILE REP.KEY:YD
        LOCATE 'CURRENCY' IN ENQ.SELECTION<2,1> SETTING POS THEN
            CCY = ENQ.SELECTION<4,POS>
        END ELSE
            CCY = LCCY
        END
        CURR = FIELD(REP.KEY,'-',3)
        IF CURR EQ 'LOCAL' THEN
            CONTINUE
        END
        READ BAL.REC FROM F.RE.STAT.LINE.BAL, REP.KEY THEN
            NAME.NO = REP.KEY['-',1,2]
            OPEN.LCY = BAL.REC<RE.SLB.OPEN.BAL.LCL>
            OPEN.FCY = BAL.REC<RE.SLB.OPEN.BAL>
            GOSUB ADD.TO.ARRAY
            CCY = ''          ;* Store grand total local
            OPEN.FCY = ''     ;* Not required
            GOSUB ADD.TO.ARRAY
        END
    REPEAT
*
    RETURN
*
*--------------------------------------------------------------
ADD.TO.ARRAY:
*============
*
    SEARCH.KEY = NAME.NO:'*':CCY
    LOCATE SEARCH.KEY IN C$BAL.ARRAY<1,1> SETTING POS THEN
        C$BAL.ARRAY<2,POS> += OPEN.FCY
        C$BAL.ARRAY<3,POS> += OPEN.LCY
    END ELSE
        INS SEARCH.KEY BEFORE C$BAL.ARRAY<1,POS>
        INS OPEN.FCY+0 BEFORE C$BAL.ARRAY<2,POS>
        INS OPEN.LCY+0 BEFORE C$BAL.ARRAY<3,POS>
    END
*
    RETURN
*
END

