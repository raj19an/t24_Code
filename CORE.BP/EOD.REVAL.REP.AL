* Version 19 31/05/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>-185</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE EOD.REVAL.REP.AL
*
*   This program performs the overnight processing  required to
*   print the End of Day Revaluation report for asset & liabilities.
*
* 13/06/00 - GB0001457
*            Correct call to EXCEPTION.LOG instead of EXEMPTION.LOG
*
* 24/05/01 - GB01010493
*            REVAL reports are not working in jBASE GLOBUS
*            The reason, a SELECT followed by CALL PRINTER.ON
*            The call loses the selected values. Hence change
*            to use EB.READLIST. This will have the selected
*            values in array.
* 09/02/04 - CI_10017184
*           REVAL.REPORT is not getting generated  in COB
*           due to the transaction mgmt (EB.trans)
* 19/04/05 - BG_100008615
*            AL revaluation report shows no detail. REVAL.REPORT has the company code
*            as part of the key, this should be handled by the report.
* 07/03/07 - EN_10003249
*            Replace all SELECT and EB.READLIST statements with DAS commands in FX
*
* 03/04/07 - BG_100013512
*            Rating Reduction
*
* 14/06/07 - BG_100014209
*            Changes to called routines with incorrect number of arguments.
*
**************************************************************

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.COMPANY
    $INSERT I_F.DEALER.DESK
    $INSERT I_F.REVAL.REPORT
    $INSERT I_F.FX.POS.TYPE
    $INSERT I_F.CURRENCY.MARKET
    $INSERT I_F.USER
    $INSERT I_F.CURRENCY
    $INSERT I_F.DATES
    $INSERT I_DAS.REVAL.REPORT
*
**********************************************************
*   Set up EQUATE variables and constants         *
**********************************************************
*
    REPORT.ID = 'REVALUATION.ASSET.LIABILITY'
    PRT.UNIT = 0
*
    EQUATE NUL TO "" , TRUE TO 1 ,FALSE TO 0
    ETEXT=NUL ;
    TODAYS.DATE=NUL ;
    DIM R.REVAL.REPORT(6)
    COMP.TOT.AFT=0
    COMP.TOT.PL=0
    DEAL.DESK.TOT.AFT=0
    DEAL.DESK.TOT.PL=0
    CCY.MKT.TOT.AFT=0
    CCY.MKT.TOT.PL=0
    POS.TYPE.TOT.AFT=0
    SKIP=0
    POS.TYPE.TOT.PL=0
    OLD.COMPANY=NUL ; HLINE=NUL ; PLINE=NUL ;
    LOCAL.DECIMALS=NUL ; CCY.TABLE=NUL ; DECIMALS=NUL ;
    CALL DBR('CURRENCY':FM:EB.CUR.NO.OF.DECIMALS:FM:'.A',LCCY,LOCAL.DECIMALS)
    PR.DEAL.DESK=NUL ;
    PR.CCY.MKT=NUL ;
    OLD.POS.TYPE=NUL ; OLD.CCY.MKT=NUL ; OLD.DEAL.DESK=NUL ;
    LINE.COUNT=60 ; PAGE.COUNT=0 ;
    TODAYS.DATE = TODAY
    RUN.DATE=TODAYS.DATE[7,2]:' ':TODAYS.DATE[5,2]:' ':TODAYS.DATE[1,4]
    RUN.DATE=OCONV(ICONV(RUN.DATE,'DE'),'D4E')
*
*  Open files and EXECUTE select list
*
    F.REVAL.REPORT=NUL
    F.COMPANY=NUL
    F.DATES=NUL ;
    F.REVAL.REPORT.NAME = 'F.REVAL.REPORT'
    CALL OPF(F.REVAL.REPORT.NAME,F.REVAL.REPORT)
    CALL OPF('F.COMPANY',F.COMPANY)
    CALL OPF('F.DATES',F.DATES)
    V$DEBUG=0
*
*   Read F.REVAL.REPORT file
*
    REVAL.REPORT.ARGS = ''
    REVAL.REPORT.LIST = dasRevalReportIdLikeById  ;*selects REVAL.REPORT with given Id
    REVAL.REPORT.ARGS<1> = "...-AL"
    IF C$MULTI.BOOK THEN
* Selects REVAL.REPORT with Id starts with ID.COMPANY and ends with ...AL
        REVAL.REPORT.LIST = dasRevalReportIdBeginsWithIdEndsWithById
        REVAL.REPORT.ARGS<1>= ID.COMPANY
        REVAL.REPORT.ARGS<2> = "-AL"
    END
    ID.LIST = '';TABLE.SUFFIX = ''
    CALL DAS("REVAL.REPORT",REVAL.REPORT.LIST,REVAL.REPORT.ARGS,TABLE.SUFFIX)
    ID.LIST = REVAL.REPORT.LIST

    EOL=FALSE
    NO.OF.RECS = 0
    CALL PRINTER.ON(REPORT.ID,PRT.UNIT)
    LOOP
        REMOVE K.REVAL.REPORT FROM ID.LIST SETTING POS.NO   ;* GB0101493
        REP.ID = K.REVAL.REPORT         ;*CI_10017184 S
        K.REVAL.REPORT = FIELD(K.REVAL.REPORT,"-",1)        ;*CI_10017184 E
        IF NOT(K.REVAL.REPORT:POS.NO) THEN
            EOL = TRUE        ;* GB0101493
        END
        NO.OF.RECS +=1 ; NO.OF.RECS -= EOL
    UNTIL EOL DO
        ON.FILE=TRUE
        MATREAD R.REVAL.REPORT FROM F.REVAL.REPORT, REP.ID ELSE       ;*CI_10017184 S/E
            MAT R.REVAL.REPORT = ''
            ON.FILE=FALSE
        END
        IF ON.FILE THEN
            GOSUB 100
        END ELSE
            CALL EXCEPTION.LOG('S','FX','EOD.REVAL.REPORT','',920,'','F.REVAL.REPORT',K.REVAL.REPORT,'',
            'READ ERROR - CANNOT ACCESS REVAL.REPORT RECORD',ID.COMPANY)
        END
    REPEAT
*
*   End of file processing
*   Print final totals
*
    GOSUB 500
    CALL PRINTER.OFF
    CALL PRINTER.CLOSE(REPORT.ID,PRT.UNIT,'')
*
    RETURN
*
*   Test for changes in Revaluation report file Key
*
100:
*
    ETEXT=NUL
*
*
    BEGIN CASE
    CASE ETEXT NE NUL ; NULL
    CASE SKIP=1 ; SKIP=0
    CASE K.REVAL.REPORT[10,1] NE OLD.CCY.MKT      ;* BG_100008615
        GOSUB 700
    END CASE
*
*   Print current line
*
    IF ETEXT = NUL THEN
        GOSUB 200
    END
    RETURN
*
200:
*   Print current line
*
    IF LINE.COUNT GT 59 THEN
        GOSUB 300
    END
    PLINE=SPACE(10):K.REVAL.REPORT[13,3]:'  ':K.REVAL.REPORT[10,1]    ;* BG_100008615
    BEGIN CASE
    CASE R.REVAL.REPORT(EB.REVREP.FOR.AMT) > 0 ; PR.SIGN='SHORT'
    CASE R.REVAL.REPORT(EB.REVREP.FOR.AMT) < 0 ; PR.SIGN='LONG '
    CASE 1 ; PR.SIGN=SPACE(5)
    END CASE
    FOR.AMT=R.REVAL.REPORT(EB.REVREP.FOR.AMT)
    BEF.LCY=R.REVAL.REPORT(EB.REVREP.BEF.LCY)
    AFT.LCY=R.REVAL.REPORT(EB.REVREP.AFT.LCY)
    EXCHPL=R.REVAL.REPORT(EB.REVREP.EXCHPL)
    CCY.MKT.TOT.PL += EXCHPL
    CCY.MKT.TOT.AFT += AFT.LCY
    LOCATE K.REVAL.REPORT[13,3] IN CCY.TABLE<1> SETTING CCY.INDEX ELSE
        CCY.TABLE<-1>=K.REVAL.REPORT[13,3]
        CALL DBR("CURRENCY":FM:EB.CUR.NO.OF.DECIMALS:FM:".A",K.REVAL.REPORT[13,3],FOREIGN.DECS)
        CCY.INDEX=COUNT(CCY.TABLE,@FM)+1
        DECIMALS<CCY.INDEX>=FOREIGN.DECS
    END
    FOREIGN.DECS=DECIMALS<CCY.INDEX>
    REVAL.RATE=FMT(R.REVAL.REPORT(6),'6L')[1,6]
    PR.AMOUNT=FMT(FOR.AMT,'19R':FOREIGN.DECS:',')
    PLINE=PLINE:SPACE(1):' ':REVAL.RATE:' ':PR.SIGN:PR.AMOUNT
    PR.AMOUNT=FMT(BEF.LCY,'19R':LOCAL.DECIMALS:',')         ;* 17/12/86
    PLINE=PLINE:PR.AMOUNT
    PR.AMOUNT=FMT(AFT.LCY,'19R':LOCAL.DECIMALS:',')         ;* 17/12/86
    PLINE=PLINE:PR.AMOUNT
    PR.AMOUNT=FMT(ABS(EXCHPL),'20R':LOCAL.DECIMALS:',')
    IF EXCHPL GE 0 THEN
        PR.SIGN='CR'
    END ELSE
        PR.SIGN='DR'
    END
    IF EXCHPL = 0 THEN
        PR.SIGN='  '
    END
    PLINE=PLINE:PR.AMOUNT:' ':PR.SIGN
    PRINT PLINE
    LINE.COUNT=LINE.COUNT+1
    RETURN
*
300:
*   Print heading lines
*
    POSITION.TYPE = "                 "
    DEAL.DESK = " "
    PAGE.COUNT=PAGE.COUNT+1
    LINE.COUNT=8
    HLINE = "'L'"
    HLINE := " FX000632 ":FMT(R.COMPANY(EB.COM.COMPANY.NAME)<1,R.USER<EB.USE.LANGUAGE>>,"22L")
    HLINE := "       ASSET/LIABILITY REVALUATION FOR CLOSE OF BUSINESS "
    HLINE := RUN.DATE:SPACE(19):"PAGE NO ":PAGE.COUNT:"'L'"
    HLINE := "AREA NAME ":FMT(R.COMPANY(EB.COM.MGMT.REP.AREA),"30L"):"'L'"
    HLINE := SPACE(7):"TO ":FMT(R.COMPANY(EB.COM.MGMT.REP.NAME),"20L")
    HLINE := SPACE(2):FMT(R.COMPANY(EB.COM.MGMT.REP.DELIV),"10L")
    HLINE := SPACE(55):"PRINTED AT ":TIMEDATE():"'LL'"
    HLINE := SPACE(7):"CURRENCY":SPACE(4):"RATE  ":"LONG/":SPACE(4):"CURRENCY.AMOUNT  "
    HLINE := "*-----LOCAL CURRENCY EQUIVALENT----*     *----------PROFIT OR LOSS----------*":"'L'"
    HLINE := SPACE(7):"& MKT CODE        SHORT":SPACE(25):"LAST REVALUED    TODAYS REVALUED":SPACE(12):"TODAYS":SPACE(8):"TODAYS TOTALS":"'L'"
    HLINE := STR("=",132):"'L'"
    HEADING HLINE
    RETURN
*
500:
*   Change of Company code
*
    IF LINE.COUNT GT 49 THEN
        GOSUB 300
    END
    GOSUB 700
*
*   Print overall totals for Company
*
    IF NO.OF.RECS = 0 THEN
        TLINE = SPACE(30):"  NO SELECTION CRITERIA"
        PRINT TLINE
    END ELSE
        TLINE=STR('-',132)
        PRINT TLINE
        PRINT
        TLINE = SPACE(48):'     OVERALL TOTAL :'
        PR.AMOUNT=FMT(COMP.TOT.AFT,'19R':LOCAL.DECIMALS:',')
        TLINE:=PR.AMOUNT:SPACE(23)
        IF COMP.TOT.PL GE 0 THEN
            PR.SIGN='CR'
        END ELSE
            PR.SIGN='DR'
        END
        IF COMP.TOT.PL = 0 THEN
            PR.SIGN='  '
        END
        PR.AMOUNT=FMT(ABS(COMP.TOT.PL),'17R':LOCAL.DECIMALS:',')
        TLINE=TLINE:PR.AMOUNT:' ':PR.SIGN
        PRINT TLINE
        PRINT
        PRINT
        EOR.BANNER = SPACE(50):"*** END OF REPORT ***"
        PRINT EOR.BANNER
*
        COMP.TOT.AFT=0
        COMP.TOT.PL=0
        LINE.COUNT=60 ; PAGE.COUNT=0 ;
    END
    RETURN
*
*
700:
*   Print totals for change of Currency Market
*
    IF OLD.CCY.MKT NE NUL THEN
        IF LINE.COUNT GT 57 THEN
            GOSUB 300
        END
        TLINE=STR('-',132)
        PRINT TLINE
        TLINE=SPACE(42):'TOTAL FOR '
        TLINE=TLINE:PR.CCY.MKT:':'
        PR.AMOUNT=FMT(CCY.MKT.TOT.AFT,'19R':LOCAL.DECIMALS:',')
        TLINE:=PR.AMOUNT:SPACE(23)
        IF CCY.MKT.TOT.PL GE 0 THEN
            PR.SIGN='CR'
        END ELSE
            PR.SIGN='DR'
        END
        IF CCY.MKT.TOT.PL = 0 THEN
            PR.SIGN='  '
        END
        PR.AMOUNT=FMT(ABS(CCY.MKT.TOT.PL),'17R':LOCAL.DECIMALS:',')
        TLINE=TLINE:PR.AMOUNT:' ':PR.SIGN
        PRINT TLINE
        PRINT
        PRINT
        LINE.COUNT=LINE.COUNT+4
        COMP.TOT.AFT += CCY.MKT.TOT.AFT
        COMP.TOT.PL += CCY.MKT.TOT.PL
        CCY.MKT.TOT.AFT =0
        CCY.MKT.TOT.PL = 0
    END
    CALL DBR("CURRENCY.MARKET":FM:EB.CMA.DESCRIPTION:FM:"L.A",K.REVAL.REPORT[10,1],PR.CCY.MKT)      ;* BG_100008615
    PR.CCY.MKT=FMT(PR.CCY.MKT,'15L')
    OLD.DEAL.DESK=SPACE(2)
    OLD.CCY.MKT=K.REVAL.REPORT[10,1]    ;* BG_100008615
    RETURN
*
*
*------------------------------------------------------------------------
*      Fatal Error routine - Amend as required to meet system standards
*------------------------------------------------------------------------
*
2000:     *
    STOP ETEXT
    RETURN
END
