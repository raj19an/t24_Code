* Version 11 21/06/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>5157</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE DC.REP.PH (PARAM.KEY)
REM "DC.REP.PH", 841107-001, "PHANTOM PRINT ROUTINE FOR DATA.CAPTURE"
    $INSERT I_COMMON
    $INSERT I_F.DC.BATCH.CONTROL
    $INSERT I_EQUATE
    $INSERT I_F.COMPANY       ;* CI_10046173 S/E
    $INSERT I_F.DATA.CAPTURE
    $INSERT I_F.DATES         ;* EN_10002033
    $INSERT I_DAS.COMMON
    $INSERT I_DAS.DC.BATCH.CONTROL
*
**************************************************************************
* This is a phantom print showing the status of Data Entry. It is run
* from DC.REPORTS having had the parameters for the report passed to it.
* It firstly clears file F.DC.EOD.SUSPENSE, and then writes a dummy record
* to this file, (key = 0000000000) as an 'in use' flag.  It then 'SSELECTS
* the batch control file, reads the batch control file sequentially, and,
* if it is within the report parameters (dept. name, batch and item number,
* amount), it is printed in the report. Batch totals and deletion details are
*  also included in the report UNLESS a minimum amount has been specified.
* The report page breaks at end of batch and department. Unless it is
* end of day, the parameters input are also printed.
* When all the details have been reported upon, the dummy record in F.DC.EOD.SUSPENSE
* is deleted together with the parameters for that report in the F.DC.PARAMS file.
**************************************************************************
* 30/5/00 - GB0101550
*            REVAL reports are not working in jBASE GLOBUS
*            The reason, a SELECT followed by CALL PRINTER.ON
*            The call loses the selected values. Hence change
*            to use EB.READLIST. This will have the selected
*            values in array.
* 24/09/03  - EN_10002033
*             T24 Non Stop Data Capture Processing.
*             DC.EOD.SUSPENSE will no longer be updated in this routine
*             New job DC.BATCH.COB will select the DC.BATCH.CONTROL with today's Jul Date
*             and updates the DC.EOD.SUSPENSE
* 03/08/2004 - BG_100007039
*             Use JULIAN DATE to select DC.BATCH.CONTROL and compare it
*             with BOOK.DATE as BOOK.DATE also contains only Julian date.
*
* 15/12/06 - CI_10046173
*            In a multi book, after COB system generate the reports
*            DATA.CAP.ACTIVITY.JNL and DATA.CAP.DIFF.JNL for the main
*            company but not for the DC entered in branch company.
*
* 06/03/07 - EN_10003245
*            Data Access Service - FT - Application Changes
*
* 21/03/07 - EN_10003280
*            IDESCRIPTOR CLEANUP
*
* 02/04/08 - CI_10054555(CSS REF:HD0806316)
*            Changes done such that empty pages won't be printed in DATA.CAP.ACTIVITY.JNL report.
*
* 25/08/08 - CI_10057458
*            Length of the DEL.POINT variable in Format function is changed
*            from 10L to 16L.
*
* 06/11/08 - CI_10058723
*            When there is no DATA.CAPTURE transaction present,then it will print the Blank page
*            has been resolved.
*
* 15/07/11 - Task 244823
*            The report DATA.CAP.ACTIVITY.JNL has to be updated with the corresponding DC BATCH ITEM’s 
*            CO.CODE in order to differentiate the entry between Main Company & Branch Company.
*
***********************************************************************************************

    REPORT.ID = 'DATA.CAP.ACTIVITY.JNL'
    PRT.UNIT = 0
*
    START.PRINT = 1
    PAGE.NO = 1
    V$LN = 1
    F.DEC = ""
    REV.FILE.IND = ""
    CURR.DEPT = ""
    PREV.DEPT = ""
    CURR.BATCH = ""
    NULL.BATCHES = ""
    CURR.ITEM = ""
    V = ""
********
    AREA.NAME=""
    ACC.OFF.NAME=""
    DEL.POINT=""
********
*     CONVERT " " TO @FM IN M.WRK
*     PARAM.KEY = M.WRK<2>
    F.DC.PARAMS = ""
    F.DC.BATCH.CONTROL = ""
    F.BATCH.CONTROL = "F.DC.BATCH.CONTROL"
    F.DATA.CAPTURE = ""
    F.DATA.CAPTURE$NAU = ""
    F.DATES = ""
    F.DEPT.ACCT.OFFICER = ""
    F.DC.EOD.SUSPENSE = ""
    F.DC.REVERSALS = ""
    CALL OPF("F.DC.PARAMS",F.DC.PARAMS)
    CALL OPF(F.BATCH.CONTROL,F.DC.BATCH.CONTROL)
    CALL OPF("F.DATA.CAPTURE",F.DATA.CAPTURE)
    CALL OPF("F.DATA.CAPTURE$NAU",F.DATA.CAPTURE$NAU)
    CALL OPF("F.DATES",F.DATES)
    CALL OPF("F.DEPT.ACCT.OFFICER",F.DEPT.ACCT.OFFICER)
    READ PARAM.REC FROM F.DC.PARAMS, PARAM.KEY ELSE GOTO END.PRINT
    IF PARAM.REC<8> = "E" THEN
        CALL OPF("F.DC.EOD.SUSPENSE",F.DC.EOD.SUSPENSE)
        CLEARFILE F.DC.EOD.SUSPENSE
* Remove the line where it is writing the dummy record to DC.EOD.SUSPENSE
    END
    D = ""
*  EN_10002033 S
*  Read Dates record from ID.COMPANY-COB
    READ DATE.REC FROM F.DATES, ID.COMPANY:'-COB' ELSE      ;* EN_10002033
        DATE.REC<1> = ""
    END   ;* EN_10002033
    IF DATE.REC<1> = "" THEN
        D = OCONV(@DATE,"D-") ; RUN.DATE = D[7,4]:D[1,2]:D[4,2]
    END ELSE
        D = DATE.REC<1>
        GOSUB FORMAT.DATE
        RUN.DATE = D2
    END
* EN_10002033
* Move that bit of code after we have got today's date
* Now Select DC.BATCH.CONTROL for today's date, i.e before COB was launched
    CALL !HUSHIT(1)
* GB0101550 S
* EN_10002033 - Select only those input before COB
* BG_100007029 S
* Use Julian date instead of RUN.DATE which may in format of DD MON YYYY
* This is in line with DC.BATCH.COB job.

    JUL.DATE = R.DATES(EB.DAT.JULIAN.DATE)[3,5]
    TABLE.NAME = 'DC.BATCH.CONTROL'
    THE.LIST = DAS$ALL.IDS
    THE.ARGS = ''
    TABLE.SUFFIX = ''
    CALL DAS(TABLE.NAME,THE.LIST,THE.ARGS,TABLE.SUFFIX)
    SEL.ID1 = ''
    SEL.ID1 = THE.LIST

* BG_100007039 E

* GB0101550 E
    CALL !HUSHIT(0)
*
* Set up the company name
*
    COMPANY.NAME = FMT(PARAM.REC<9,LNGG>,"26L")
*
    CALL PRINTER.ON(REPORT.ID,PRT.UNIT)
    HEADING "'N'"
    GOSUB PARAM.PRINT
*
    LOOP
* GB0101550 S
        REMOVE DC.BATCH.KEY FROM SEL.ID1 SETTING SEL.POS
        IF NOT(DC.BATCH.KEY:SEL.POS) THEN
            GOTO END.PRINT
        END
    WHILE DC.BATCH.KEY:SEL.POS
* GB0101550 E

        PROCESS.RECORD = 1
        IF LEN(DC.BATCH.KEY) GT 7 AND DC.BATCH.KEY[3,5] NE JUL.DATE THEN
            PROCESS.RECORD = 0
        END
        IF PROCESS.RECORD THEN          ;* SMIJU E
            IF DC.BATCH.KEY MATCHES "'DC'1N0N" THEN

                BATCH.KEY = FMT(DC.BATCH.KEY,'14"0"R')      ;* EN_10002033

            END ELSE
                BATCH.KEY = FMT(DC.BATCH.KEY,'7"0"R')       ;* EN_10002033
            END


            CALL PRINTER.OFF
            CALL PRINTER.ON(REPORT.ID,PRT.UNIT)
            BEGIN CASE
            CASE BATCH.KEY MATCHES "'DC'1N0N"
                IF BATCH.KEY[8,4] < PARAM.REC<1> OR BATCH.KEY[8,4] > PARAM.REC<2> THEN    ;* EN_10002033
                    GOTO NEXT.RECORD
                END
                IF BATCH.KEY[12,3] < PARAM.REC<3> OR BATCH.KEY[12,3] > PARAM.REC<4> THEN  ;* EN_10002033
                    GOTO NEXT.RECORD
                END
                CURR.DEPT = BATCH.KEY[8,4]        ;* EN_10002033
            CASE OTHERWISE
                IF BATCH.KEY[1,4] < PARAM.REC<1> OR BATCH.KEY[1,4] > PARAM.REC<2> THEN    ;* EN_10002033
                    GOTO NEXT.RECORD
                END
                IF BATCH.KEY[5,3] < PARAM.REC<3> OR BATCH.KEY[5,3] > PARAM.REC<4> THEN    ;* EN_10002033
                    GOTO NEXT.RECORD
                END
                CURR.DEPT = BATCH.KEY[1,4]        ;* EN_10002033
            END CASE


            IF CURR.DEPT <> PREV.DEPT THEN
                IF PREV.DEPT = "" THEN
                    PREV.DEPT = CURR.DEPT
                END ELSE
**      IF NULL.BATCHES > "" THEN
                    IF NULL.BATCHES NE "" THEN
                        GOSUB END.DEPT
                    END
                    V$LN = 1
                    PAGE.NO = 1
                    PREV.DEPT = CURR.DEPT
                END
                M.WRK = CURR.DEPT * 1   ;* DROP LEADING ZERO'S FOR READ
                READ ACC.OFF.REC FROM F.DEPT.ACCT.OFFICER, M.WRK ELSE
                    ACC.OFF.REC<1> = "XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX"
                    ACC.OFF.REC<2> = "XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX"
                    ACC.OFF.REC<3> = "XXXXXXXXXX"
                END
                AREA.NAME = ACC.OFF.REC<1>
                ACC.OFF.NAME = ACC.OFF.REC<2>
                DEL.POINT = ACC.OFF.REC<3>
            END
            IF BATCH.KEY MATCHES "'DC'1N0N" THEN
                CURR.BATCH = BATCH.KEY[12,3]      ;* EN_10002033
            END ELSE
                CURR.BATCH = BATCH.KEY[5,3]
            END
            READ BATCH.REC FROM F.DC.BATCH.CONTROL, DC.BATCH.KEY ELSE
                GOTO END.PRINT
            END
            IF BATCH.REC<DC.BAT.ITEMS.USED> = "" THEN
                NULL.BATCHES = INSERT(NULL.BATCHES,1,-1,0,BATCH.KEY)
                GOTO NEXT.RECORD
            END
* DO NOT INCLUDE BATCHES FROM ANOTHER COMPANY
            IF BATCH.REC<DC.BAT.COMPANY> <> ID.COMPANY AND ID.COMPANY <> R.COMPANY(EB.COM.FINANCIAL.COM) THEN ;* CI_10046173 S/E
                GOTO NEXT.RECORD
            END
*
* NOTE : BATCH.REC FIELD 2 WILL ONLY NOW CONTAIN 3 DIGIT ITEM NO
*        SO THAT FOLLOWING TESTS ON THIS FIELD SHOULD ALWAYS BE
*        NEGATIVE , DELETES,REVERSALS,
*
            B.CNT = 1
            LOOP UNTIL B.CNT > (COUNT(BATCH.REC<2>,@VM) + 1)
                CURR.ITEM = FMT(BATCH.REC<2,B.CNT>,'3"0"R')
*
* CURR.ITEM IS 3 DIGIT ITEM NO WITH LEADING ZEROS
*
*     Last updated by DATA.CAPTURE (RA) at 15:09:53 on 03/25/1985.
*
                IF BATCH.REC<2,B.CNT>[1,3] < PARAM.REC<5> OR BATCH.REC<2,B.CNT>[1,3] > PARAM.REC<6> THEN
                    GOTO NEXT.ITEM
                END
*
* Check if an amount has been specified - if so, deletions are NOT printed
*
                IF BATCH.REC<2,B.CNT>[4,1] = "D" THEN
                    IF PARAM.REC<7> GT 0 THEN
                        GOTO NEXT.ITEM
                    END ELSE
                        PRINT.LINE = STR(" ",105):"*****  DELETED   *****  ":BATCH.REC<2,B.CNT>[1,3]
                        GOSUB PRINT.L
                        GOTO NEXT.ITEM
                    END
                END
                IF BATCH.REC<2,B.CNT>[4,1] = "R" THEN
*
* Special processing for reversals
*
                    IF REV.FILE.IND = "" THEN
                        CALL OPF("F.DC.REVERSALS",F.DC.REVERSALS)
                        REV.FILE.IND = "Y"
                    END
                    ITEM.KEY = BATCH.KEY:CURR.ITEM
                    READ ITEM.REC FROM F.DC.REVERSALS, ITEM.KEY ELSE
                        PRINT.LINE = "*****  ITEM NOT ON REVERSALS FILE  *****":STR(" ",65):"*****  REVERSED  *****  ":ITEM.KEY[8,3]
                        GOSUB PRINT.L
                        GOTO NEXT.ITEM
                    END
                    GOTO GOT.ITEM
                END
*
                ITEM.KEY = BATCH.KEY:CURR.ITEM
                READ ITEM.REC FROM F.DATA.CAPTURE$NAU, ITEM.KEY ELSE
                    GOTO AUTH.READ
                END
*     X = 2
                X = 1
                GOTO GOT.ITEM
AUTH.READ:
                READ ITEM.REC FROM F.DATA.CAPTURE, ITEM.KEY ELSE
                    PRINT.LINE = "FATAL ERROR - RECORD : ":ITEM.KEY:" MISSING FROM FILES"
                    GOSUB PRINT.L
                    GOTO NEXT.ITEM
                END
                X = 1
GOT.ITEM:
*
* As this is a phantom, V needs to be calculated ( V = number of fields in the record
*
                V = COUNT(ITEM.REC,FM) + X
*
                IF ITEM.REC<3> < PARAM.REC<7> THEN
                    GOTO NEXT.ITEM
                END
                PRINT.LINE = ""
                GOSUB PRINT.L
*
* Reversal records do not get suspensed
*
*
NEXT.ITEM:
                B.CNT = B.CNT + 1
            REPEAT
            GOSUB END.BATCH
NEXT.RECORD:
        END
    REPEAT
*
END.PRINT:

********
    GOSUB END.DEPT
********
    PRINT
    PRINT
    PRINT
    PRINT
    PRINT
    PRINT STR(" ",55):"*** END OF REPORT ***"
    PRINT
*
    CALL PRINTER.OFF
    CALL PRINTER.CLOSE(REPORT.ID,PRT.UNIT,'')
*
    DELETE F.DC.PARAMS, PARAM.KEY

    RETURN
*
END.DEPT:

    IF START.PRINT THEN
       START.PRINT = ''
    END ELSE
       PAGE
    END
    HDR1 = "DA000081 ":FMT(COMPANY.NAME,"26L"):"  DATA CAPTURE "
    IF PARAM.REC<8> = "I" THEN HDR1 := "** INTERIM "
    IF PARAM.REC<8> = "E" THEN HDR1 := "END OF DAY "
    HDR1 := "ACTIVITY JOURNAL FOR RUN OF ":RUN.DATE
    HDR1 := STR(" ",18):"PAGE NO ":FMT(PAGE.NO,"4R")
    HDR2 = " AREA NAME ":FMT(AREA.NAME,"35L"):STR(" ",11):"NO."
    HDR2 := PREV.DEPT:STR(" ",36):"PRINTED AT ":OCONV(@TIME,"MT"):" "
    HDR2 := "ON ":OCONV(@DATE,"D")
    HDR3 = STR(" ",7):"TO: ":FMT(ACC.OFF.NAME,"35L"):"   ":FMT(DEL.POINT,"16L")
    PRINT HDR1
    PRINT HDR2
    PRINT HDR3
********
    IF NULL.BATCHES NE "" THEN
        PRINT
        PRINT STR(" ",37):"LIST OF BATCHES WITH NO ENTRIES"
        PRINT
        PRINT "BATCH NO"
    END
********
    PRINT
    N.CNT = 1
    LOOP UNTIL N.CNT > COUNT(NULL.BATCHES,@VM) + 1
        PRINT NULL.BATCHES<1,N.CNT>[5,3]
        N.CNT = N.CNT + 1
    REPEAT
    NULL.BATCHES = ""
    RETURN
*
PRINT.L:
* Set up the number of lines to be printed
    IF V$LN = 1 THEN GOSUB PRINT.HDG
    IF PRINT.LINE <> "" THEN
        PRINT PRINT.LINE
        PRINT
        IF V$LN > 52 THEN
            V$LN = 1 ; GOSUB PRINT.HDG
        END ELSE
            V$LN = V$LN + 2
        END
    END ELSE
        P.CNT = 1
        IF ITEM.REC<DC.DC.OVERRIDE> <> "" THEN
            P.CNT = P.CNT + COUNT(ITEM.REC<DC.DC.OVERRIDE>,@VM) + 2
* Override lines plus narrative
        END
        IF ITEM.REC<8> NE "" OR ITEM.REC<9> NE "" OR ITEM.REC<10> NE "" OR ITEM.REC<11> NE "" OR ITEM.REC<18> NE "" OR ITEM.REC<17> NE "" OR ITEM.REC<15> NE "" OR ITEM.REC<16> NE "" OR ITEM.REC<19> NE "" OR BATCH.REC<2,B.CNT>[4,1] = "R" THEN
            P.CNT = P.CNT + 1
        END
        IF ITEM.REC<6> NE "" THEN
            P.CNT = P.CNT + 1
        END
        IF (V$LN + P.CNT) > 52 THEN
            V$LN = 1
            GOSUB PRINT.HDG
        END
*
*   PRINT LINES
*
* Account/Category
        IF ITEM.REC<1> <> "" THEN
            M.TEMP = FMT(ITEM.REC<1>,"16L")
        END ELSE
            M.TEMP = STR(" ",10):FMT(ITEM.REC<7>,"L##-###")
        END
        ITEM.LINE1 = FMT(M.TEMP,"16L")
* Local amount
        F.DEC = PARAM.REC<10>
        M.TEMP = ITEM.REC<3>
        GOSUB FORMAT.AMT
        ITEM.LINE1 := M.TEMP
*
* Amount type
        IF ITEM.REC<2> = "D" THEN
            ITEM.LINE1 := "DR"
        END ELSE
            ITEM.LINE1 := "CR"
        END
* Transaction code
        ITEM.LINE1 := FMT(ITEM.REC<4>,"3R")
* User reference
        IF ITEM.REC<5> NE "" THEN
            ITEM.LINE1 := FMT(ITEM.REC<5>,"16R")
        END ELSE
            ITEM.LINE1 := STR(" ",16)
        END
* Foreign currency code
        IF ITEM.REC<12> NE "" THEN
            ITEM.LINE1 := FMT(ITEM.REC<12>,"5R")
            F.DEC = "NO.OF.DECIMALS" ; CALL UPD.CCY(ITEM.REC<12>,F.DEC)
            IF F.DEC LT 0 OR F.DEC GT 4 THEN F.DEC = 4
        END ELSE
            ITEM.LINE1 := STR(" ",5)
        END
* Foreign currency amount
        IF ITEM.REC<13> NE "" THEN
            M.TEMP = ITEM.REC<13>
            GOSUB FORMAT.AMT
            ITEM.LINE1 := M.TEMP
            IF ITEM.REC<2> = "D" THEN
                ITEM.LINE1 := "DR "
            END ELSE
                ITEM.LINE1 := "CR "
            END
        END ELSE
            ITEM.LINE1 := STR(" ",21)
        END
* Exchange rate
        IF ITEM.REC<14> NE "" THEN
            M.TEMP = ITEM.REC<14>
            GOSUB FORMAT.RATES
            ITEM.LINE1 := FMT(M.TEMP,"12L")
        END ELSE
            ITEM.LINE1 := STR(" ",12)
        END
* Inputter & Authoriser
        ITEM.LINE1 := FMT(ITEM.REC<DC.DC.INPUTTER>[1,14],"14L"):" ":FMT(ITEM.REC<DC.DC.AUTHORISER>[1,14],"14L"):" "
* Status
        IF ITEM.REC<DC.DC.RECORD.STATUS> = "" THEN
            ITEM.LINE1 := STR(" ",5)
        END ELSE
            ITEM.LINE1 := FMT(ITEM.REC<DC.DC.RECORD.STATUS>,"4L"):" "
        END
* Item
        IF ITEM.KEY MATCHES "'DC'1N0N" THEN
            ITEM.LINE1 := ITEM.KEY[15,3]
        END ELSE
            ITEM.LINE1 := ITEM.KEY[8,3]
        END
* Co.code
        COMP = ITEM.REC<DC.DC.CO.CODE>
        ITEM.LINE1 := STR(" ",3):COMP
        
* First detail line set up and ready to print
        PRINT ITEM.LINE1
*
* Check if a second line is required
        IF ITEM.REC<8> NE "" OR ITEM.REC<9> NE "" OR ITEM.REC<10> NE "" OR ITEM.REC<11> NE "" OR ITEM.REC<18> NE "" OR ITEM.REC<17> NE "" OR ITEM.REC<15> NE "" OR ITEM.REC<16> NE "" OR ITEM.REC<19> NE "" OR ITEM.REC<20> NE "" OR BATCH.REC<2,B.CNT>[4,1] = "R" THEN
* Customer id
            IF ITEM.REC<8> NE "" THEN
                ITEM.LINE2 = FMT(ITEM.REC<8>,"16L"):" "
            END ELSE
                ITEM.LINE2 = STR(" ",17)
            END
* Account Officer
            IF ITEM.REC<9> NE "" THEN
                ITEM.LINE2 := FMT(ITEM.REC<9>,"4L"):" "
            END ELSE
                ITEM.LINE2 := STR(" ",5)
            END
* Products category
            IF ITEM.REC<10> NE "" THEN
                ITEM.LINE2 := FMT(ITEM.REC<10>,"L##-###"):"   "
            END ELSE
                ITEM.LINE2 := STR(" ",10)
            END
* Value date
            IF ITEM.REC<11> NE "" THEN
                D = ITEM.REC<11>
                GOSUB FORMAT.DATE
                ITEM.LINE2 := D2:"  "
            END ELSE
                ITEM.LINE2 := STR(" ",13)
            END
* Exposure date
            IF ITEM.REC<19> NE "" THEN
                D = ITEM.REC<19>
                GOSUB FORMAT.DATE
                ITEM.LINE2 := D2:"   "
            END ELSE
                ITEM.LINE2 := STR(" ",14)
            END
* NEGOTIATED REF
            IF ITEM.REC<15> NE "" THEN
                ITEM.LINE2 := ITEM.REC<15>:"    "
            END ELSE
                ITEM.LINE2 := STR(" ",9)
            END
* POSITION TYPE
            IF ITEM.REC<16> NE "" THEN
                ITEM.LINE2 := ITEM.REC<16>:"        "
            END ELSE
                ITEM.LINE2 := "          "
            END
* CCY MARKET
***   IF ITEM.REC<20> GT "" THEN
***     ITEM.LINE2 := ITEM.REC<20>:"    "
***   END ELSE
***     ITEM.LINE2 := "     "
***   END
            IF ITEM.REC<20>="" THEN
                ITEM.LINE2=ITEM.LINE2:"1"
            END ELSE
                ITEM.LINE2=ITEM.LINE2:ITEM.REC<20>
            END
            ITEM.LINE2=ITEM.LINE2:STR(" ",4)
* OUR REFERENCE
            IF ITEM.REC<17> NE "" THEN
                ITEM.LINE2 := FMT(ITEM.REC<17>,"17L"):STR(" ",7)
            END ELSE
                ITEM.LINE2 := STR(" ",23)
            END
* Reversal marker
            IF ITEM.REC<18> NE "" THEN
                ITEM.LINE2 := ITEM.REC<18>:"  "
            END ELSE
                ITEM.LINE2 := "   "
            END
*
* Check if a reversal, otherwise space fill to the end of the line
*
            IF BATCH.REC<2,B.CNT>[4,1] = "R" THEN
                ITEM.LINE2 := STR(" ",4):"*****  REVERSED  *****     "
            END ELSE
                ITEM.LINE2 := STR(" ",31)
            END
* Print line 2 set up and ready to print
            PRINT ITEM.LINE2[1,132]
        END
*  Set up the narrative line (if required)
        IF ITEM.REC<6> NE "" THEN
            ITEM.LINE3 = "NARRATIVE":" ":FMT(ITEM.REC<6,1>,"34L"):" "
            IF ITEM.REC<6,2> NE "" THEN
                ITEM.LINE3 := FMT(ITEM.REC<6,2>,"34L"):" "
            END ELSE
                ITEM.LINE3 := STR(" ",35)
            END
            IF ITEM.REC<6,3> NE "" THEN
                ITEM.LINE3 := FMT(ITEM.REC<6,3>,"34L"):" "
            END ELSE
                ITEM.LINE3 := STR(" ",35)
            END
            ITEM.LINE3 := STR(" ",17)
            PRINT ITEM.LINE3
        END
        IF ITEM.REC<DC.DC.OVERRIDE> NE "" THEN
            ITEM.LINE4 = STR(" ",88):"*****  OVERRIDES  *****":STR(" ",21)
            PRINT ITEM.LINE4
            O.CNT = 1
            LOOP UNTIL O.CNT > COUNT(ITEM.REC<DC.DC.OVERRIDE>,@VM) + 1
                PRINT STR(" ",56):FMT(ITEM.REC<DC.DC.OVERRIDE,O.CNT>[1,76],"76R")
                O.CNT = O.CNT + 1
            REPEAT
        END
        IF V$LN GT 52 THEN
            V$LN = 1
        END ELSE
            PRINT
            V$LN = V$LN + (P.CNT + 1)
* X = "LINE NUMBER = ":LN
* X = X:STR(" ",132-LEN(X))
* PRINT X
        END
    END
    RETURN
*
PRINT.HDG:
    IF START.PRINT THEN
        START.PRINT = ''
    END ELSE
        PAGE
    END
    HDR1 = "DA000081 ":FMT(COMPANY.NAME,"26L"):"  DATA CAPTURE "
    IF PARAM.REC<8> = "I" THEN HDR1 := "** INTERIM "
    IF PARAM.REC<8> = "E" THEN HDR1 := "END OF DAY "
    HDR1 := "ACTIVITY JOURNAL FOR RUN OF ":RUN.DATE
    HDR1 := STR(" ",18):"PAGE NO ":FMT(PAGE.NO,"4R")
    HDR2 = " AREA NAME ":FMT(AREA.NAME,"35L"):STR(" ",11):"NO."
    HDR2 := CURR.DEPT:STR(" ",36):"PRINTED AT ":OCONV(@TIME,"MT"):" "
    HDR2 := "ON ":OCONV(@DATE,"D")
    HDR3 = STR(" ",7):"TO: ":FMT(ACC.OFF.NAME,"35L"):"   ":FMT(DEL.POINT,"16L")
    HDR4 = STR(" ",37):"BATCH NO:":CURR.BATCH:" "
    BATCH.STATUS = ""
    BEGIN CASE
    CASE BATCH.REC<3> = "D"
        BATCH.STATUS = "BATCH DELETED"
    CASE BATCH.REC<3> = "R"
        BATCH.STATUS = "BATCH REVERSED"
    CASE BATCH.REC<DC.BAT.RECORD.STATUS> = ""
        BATCH.STATUS = ""
    CASE BATCH.REC<DC.BAT.RECORD.STATUS> = "INAU" OR "RNAU"
        IF BATCH.REC<DC.BAT.LCY.AMOUNT.DEBIT> = BATCH.REC<DC.BAT.LCY.AMOUNT.CREDIT> THEN
            BATCH.STATUS = "BATCH CONTAINS UNAUTHORISED ENTRIES"
        END ELSE
            BATCH.STATUS = "BATCH NOT BALANCED OR CONTAINS UNAUTHORISED ENTRIES"
        END
    END CASE
    HDR4 := BATCH.STATUS
    HDR5 = "ACCOUNT/CATEGORY        AMOUNT LCY  TXN   THEIR REF.     "
    HDR5 := "CCY    FOREIGN AMOUNT  EXCH.RATE     INPUTTER       AUTHORISER  STATUS ITEM  CO.CODE"
    HDR6 = "CUSTOMER.ID    A/C OFF PROD.CAT   VAL DATE    EXPOSURE    NEG.REF POS.TYPE"
    HDR6 := " CCY.MKT OUR REFERENCE      REVERSAL"
    HDR6 := STR(" ",29)
    PRINT HDR1
    PRINT HDR2
    PRINT HDR3
    PRINT
    PRINT HDR4
    PRINT
*     IF BATCH.REC<3> <> "" THEN
*        PRINT
*     END ELSE
* ABOVE STATEMENTS COMMENTED OUT TO GET HEADINGS FOR DETAIL
*     Last updated by DATA.CAPTURE (RA) at 16:31:20 on 03/25/1985.
*
    PRINT HDR5
    PRINT HDR6
*     END
    V$LN = 9
    PAGE.NO = PAGE.NO + 1
    RETURN
*
FORMAT.AMT:
* This formats the amount according to the number of decimal places for the currency
    BEGIN CASE
    CASE F.DEC = 0
        M.TEMP = FMT(M.TEMP,"18R,")
    CASE F.DEC = 1
        M.TEMP = FMT(M.TEMP,"18R,1")
    CASE F.DEC = 2
        M.TEMP = FMT(M.TEMP,"18R,2")
    CASE F.DEC = 3
        M.TEMP = FMT(M.TEMP,"18R,3")
    CASE OTHERWISE
        M.TEMP = FMT(M.TEMP,"18R,4")
    END CASE
    RETURN
*
PARAM.PRINT:
    HDR1 = "DA000081 ":FMT(COMPANY.NAME,"26L"):"  DATA CAPTURE "
    IF PARAM.REC<8> = "I" THEN HDR1 := "** INTERIM "
    IF PARAM.REC<8> = "E" THEN HDR1 = "" ; RETURN
    HDR1 := "BATCH REPORT FOR RUN OF ":RUN.DATE
    HDR1 := STR(" ",4):"PRINTED AT ":OCONV(@TIME,"MT"):" "
    HDR1 := "ON ":OCONV(@DATE,"D")
    PRINT HDR1
    PRINT
    PRINT STR(" ",38):"PARAMETERS FOR THIS REPORT"
    PRINT
    PRINT
    PRINT
    PRINT STR(" ",47):"RANGE FROM     RANGE TO"
    PRINT
    PRINT STR(" ",30):"DEPARTMENT....":"      ":FMT(PARAM.REC<1>,"4R"):STR(" ",10):FMT(PARAM.REC<2>,"4R")
    PRINT
    PRINT STR(" ",30):"BATCH NO......":"      ":FMT(PARAM.REC<3>,"3R"):STR(" ",11):FMT(PARAM.REC<4>,"3R")
    PRINT
    PRINT STR(" ",30):"ITEM NO.......":"      ":FMT(PARAM.REC<5>,"3R"):STR(" ",11):FMT(PARAM.REC<6>,"3R")
    PRINT
    PRINT STR(" ",30):"AMOUNT GREATER":"      ":FMT(PARAM.REC<7>,"13R")
    RETURN
*
FORMAT.DATE:
    IF LEN(D) = 8 THEN
        D2 = "JAN FEB MAR APR MAY JUN JUL AUG SEP OCT NOV DEC"
        D2 = D[7,2]:" ":D2[D[5,2]*4-3,3]:" ":D[1,4]
    END ELSE
        D2 = STR(" ",11)
    END
    RETURN
*
FORMAT.RATES:
    IF M.TEMP = "" THEN RETURN
    M2 = INDEX(M.TEMP,".",1)
    IF M2 = 0 THEN
        M.TEMP = M.TEMP:".00"
        RETURN
    END
    IF M2 = 1 THEN
        M.TEMP = "0":M.TEMP
        RETURN
    END
    RETURN
*
END.BATCH:
*
* Check if the batch totals are required (if the amount parameter is greater than 0
* or a range of item numbers is specified, no batch totals are printed.)
*
    IF PARAM.REC<7> GT 0 THEN V$LN = 1 ; RETURN
    IF PARAM.REC<5> GT "001" OR PARAM.REC<6> LT "999" THEN V$LN = 1 ; RETURN
*
    TOT1 = STR(" ",10):"BATCH TOTAL LCY "
    F.DEC = PARAM.REC<10>
    M.TEMP = BATCH.REC<DC.BAT.LCY.AMOUNT.DEBIT>
    GOSUB FORMAT.AMT
    TOT1 := M.TEMP:"DR"
    M.TEMP = BATCH.REC<DC.BAT.LCY.AMOUNT.CREDIT>
    GOSUB FORMAT.AMT
    TOT1 := M.TEMP:"CR"
    IF BATCH.REC<DC.BAT.LCY.AMOUNT.DEBIT> <> BATCH.REC<DC.BAT.LCY.AMOUNT.CREDIT> THEN
        TOT1 := "   ** NOT BALANCED **"
        IF PARAM.REC<8> = "E" THEN
            IF BATCH.REC<8> = "" THEN BATCH.REC<8> = ID.COMPANY
        END
    END
    TOT2 = STR(" ",22):"FCY ":FMT(BATCH.REC<DC.BAT.FCY.AMOUNT.DEBIT>,"18R,2"):"DR"
    TOT2 := FMT(BATCH.REC<DC.BAT.FCY.AMOUNT.CREDIT>,"18R,2"):"CR"
    V$LN = V$LN + 4
    IF V$LN GT 52 THEN
        V$LN = 1
        GOSUB PRINT.HDG
    END
    PRINT
    PRINT
    PRINT TOT1
    PRINT TOT2
    V$LN = 1
    RETURN
*
END

