*-----------------------------------------------------------------------------
* <Rating>-298</Rating>
*-----------------------------------------------------------------------------
* Version 8 15/05/01  GLOBUS Release No. G12.0.00 29/06/01
* Version 9.1.0A released on 29/09/89
    SUBROUTINE RE.ACCT.TRIAL.BAL
*
*------------------------------------------------------------------------
*
* This program is used to print trial balance details for the customer
* and internal accounts
*
* For customer accounts records are selected(sort) from accounts file
* with CATEGORY less than 10000. For internal accounts, records are
* selected with id > @ (id statring with alphabets )
* For each account all entries in account entry today read & stmt entry is
*  selected based on currency amount(local/foreign) and either
* asending or descending
*
*-----------------------------------------------------------------------
*
* VARIABLE NAMING CONVENTIONS FOLLOWED IN THIS PROGRAM
* ----------------------------------------------------
*
* All variables local to this routine start with 'Y'
* File record IDs' end with 'ID'
* Dynamic arrays of record area end with 'REC'
*
* Following is the list of files used with their respective identifiers
* used in associated variables:
*
*    Identifier         File name
*    ----------         ---------
*    AET                F.ACCT.ENT.TODAY
*    SE                 F.STMT.ENTRY
*    AF                 F.ACCOUNT
* e.g.  Associated variable names for file F.STMT.ENTRY are
*       Y.SE.ID  for record ID and
*       Y.SE.REC for dynamic array record.
*
* 20/09/01 - GLOBUS_EN_10000170
*            When writing a record with null id, it causes
*            problems in Oracle GLOBUS. Hence change
*            PM.MERGE.AL.POS as it writes a null id if SYSTEM.C
*            LEAR.FILES is done on the system
*            Same with RE.ACCT.TRIAL.BAL
*
*
* 25/09/01 - GLOBUS_EN_10000173
*            Due to changes of GB0102067, @SYSTEM.RETURN.CODE
*            has been made useless. This causes the program
*            to loop indefinitly. Changes to fix this problem.
*
* 16/11/02 - GLOBUS_CI_10004552
*            When the amount exceeds 14 digits in JBASE it is reported incorrectly.
*
* 08/07/04 - GLOBUS_CI_10021150
*            Re-formatting of fields due to change in the number of
*            characters in amount fields thru PIF CI_10004552
*
* 12/09/06 - CI_10044027
*            When the trail balances exceeds 9999 pages, the report is
*            printed with junk page numbers and that increases the sizew
*            of the report Header. This leads to bigger file size and hence
*            system crashes. To avoid this the size of the page has been
*            increased by 1 character.
*
* 19/09/06 - BG_100012068
*            Wrong variable used in OPF
*
* 30/05/07 - EN_10003369
*            SAR-2007-2007-03-14-001
*            Multibook and speed improvements.
*
*07/05/08 - EN_10003635
*            Access of entries from ACCT.ENT.LWORK.DAY is stopped as entries
*            can be arrived from STMT.PRINTED and ACCT.STMT.PRINT.
*------------------------------------------------------------------------
*
* INSERT routines
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.STMT.ENTRY
    $INSERT I_F.ACCOUNT
    $INSERT I_F.COMPANY
    $INSERT I_F.RE.ACCT.OPEN.BAL
    $INSERT I_DAS.ACCOUNT
    $INSERT I_F.DATES
*
*************************************************************************
*
MAIN.PROCESS:
*============
*
* Extract report names from batch input
*

    REPORT.ID = 'TRIAL.BALANCE.DETAILS'
    PRT.UNIT = 0

* If no sort specified, default to AR.
*
    BEGIN CASE
    CASE BATCH.DETAILS<3> = "DR"
        Y.SORT.BY = "DR"
    CASE OTHERWISE
        Y.SORT.BY = "AR"
    END CASE
*
* Open required files for printing
*
    GOSUB OPEN.REQD.FILES
*
* Set up standard report headings
*
    GOSUB SET.UP.COMMON.HEADINGS
*
* Initialise environment - printer and variables
*
    GOSUB INITIALISE.STORE
*
    CALL PRINTER.ON(REPORT.ID,PRT.UNIT)
*
* Initialise report headings for the report concerned
*
    GOSUB SET.UP.REPORT.HEADINGS
*
* Define columns, positions and respective lengths
*
    GOSUB INITIALISE.COLUMN.POSITIONS
*
* Get trial balance details
    GOSUB PROCESS.TRIAL.BAL.DETAILS
    PRINT "*** END OF REPORT ***"
    CALL PRINTER.OFF
    CALL PRINTER.CLOSE(REPORT.ID,PRT.UNIT,'')
*
* Successful program run
*
    BATCH.DETAILS<1> = 2
    RETURN
*
*------------------------------------------------------------------------
*
OPEN.REQD.FILES:
****************
* Account entry today file is opened
* Stmt.entry file is opened
    F.STMT.ENTRY = ""
    YF.STMT.ENTRY = "F.STMT.ENTRY"
    CALL OPF(YF.STMT.ENTRY,F.STMT.ENTRY)
* Opening balance file is opened
    F.RE.OPEN.BAL = ""
    YF.RE.OPEN.BAL = "F.RE.ACCT.OPEN.BAL"
    CALL OPF(YF.RE.OPEN.BAL,F.RE.OPEN.BAL)
* Account file is opened
    F.ACCOUNT = ""
    YF.ACCOUNT = "F.ACCOUNT"
    CALL OPF(YF.ACCOUNT,F.ACCOUNT)
    RETURN
*
*-----------------------------------------------------------------------
*
SET.UP.COMMON.HEADINGS:
***********************
*
* Store Company name and other details
*
    YP.COMPANY.NAME = R.COMPANY(EB.COM.COMPANY.NAME)
    YP.UNIT.NAME = R.COMPANY(EB.COM.STAT.REP.NAME)
    YP.UNIT.AREA = R.COMPANY(EB.COM.STAT.REP.AREA)
    YP.DELIVERY = R.COMPANY(EB.COM.STAT.REP.DELIV)
*
    YP.DATE = TIMEDATE()
    YP.DATE[6,3] = " ON"
    YP.TODAY = ICONV((TODAY[7,2]:"/":TODAY[5,2]:"/":TODAY[1,4]),"DE")
    YP.TODAY = OCONV(YP.TODAY,"D")
*
* Report heading line-1
*
    YP.RHEAD1 = "  RE000020 ":FMT(YP.COMPANY.NAME,"22L"):SPACE(41)
    YP.RHEAD1 := " AS AT CLOSE OF ":YP.TODAY:SPACE(18):"PAGE NO "
    YP.RHEAD1 := SPACE(5)
*
* Report heading line-2
*
    YP.RHEAD2 = "  AREA NAME ":FMT(YP.UNIT.AREA,"35L"):SPACE(54)
    YP.RHEAD2 := "PRINTED AT ":YP.DATE
*
* Report heading line-3
*
    YP.RHEAD3 = SPACE(8):"TO: ":FMT(YP.UNIT.NAME,"38L"):FMT(YP.DELIVERY,"12L")
    YP.RHEAD3 := SPACE(70)
*
    RETURN
*
*------------------------------------------------------------------------
*
INITIALISE.STORE:
*****************
*
*
* Set printer characteristics for the report
*
    Y.CCY.TABLE = ""
    Y.DECIMAL.TABLE = ""

    DIM YP.TRANS.REF.POS(3)
    DIM YP.TRANS.REF.LEN(3)
    DIM YP.TRANS.AMOUNT.LEN(3)
    DIM YP.TRANS.AMOUNT.POS(3)
    DIM YP.DATE.POS(3)
    DIM YP.DATE.LEN(3)

    RETURN
*
*------------------------------------------------------------------------
*
SET.UP.REPORT.HEADINGS:
***********************
*
    YP.RHEAD1[50,22] = "TRIAL BALANCE DETAILS "
*
* Column headings
*
    YP.RHEAD4 = "     ACCOUNT NUMBER     ACCOUNT SHORT NAME                    "
    YP.RHEAD4:= "CATEGORY    CURRENCY   CURR.MKT   POS.TYPE     OPENING/CLOSING BALANCE"
*
    YP.RHEAD5 = "             AMOUNT   TRANS.REFER     DATE              AMOUNT"
    YP.RHEAD5:= "   TRANS.REFER     DATE              AMOUNT   TRANS.REFER     DATE "
*
    RETURN
*
*-----------------------------------------------------------------------
*
INITIALISE.COLUMN.POSITIONS:
****************************
*
    YP.ACT.POS = 5
    YP.ACT.LEN = 16
    YP.ACT.SHORT.POS = 25
    YP.ACT.SHORT.LEN = 35
    YP.ACT.CATEGORY.POS = 64
    YP.ACT.CATEGORY.LEN = 6
    YP.ACT.CURRENCY.POS = 76
    YP.ACT.CURRENCY.LEN = 3
    YP.ACT.CURRENCY.MKT.POS = 89
    YP.ACT.CURRENCY.MKT.LEN = 1
    YP.ACT.POS.TYPE.POS = 100
    YP.ACT.POS.TYPE.LEN = 2
    YP.ACT.OPEN.CLOS.BAL.POS = 108      ;* CI_10021150
    YP.ACT.OPEN.CLOS.BAL.LEN = 23       ;* CI_10004552
    YP.DATE.POS(1) = 42       ;* CI_10021150
    YP.DATE.LEN(1) = 5
    YP.TRANS.REF.POS(1) = 25  ;* CI_10021150
    YP.TRANS.REF.LEN(1) = 16
    YP.TRANS.AMOUNT.POS(1) = 1
    YP.TRANS.AMOUNT.LEN(1) = 23         ;* CI_10004552

    YP.DATE.POS(2) = 89       ;* CI_10021150
    YP.DATE.LEN(2) = 5
    YP.TRANS.REF.POS(2) = 72  ;* CI_10021150
    YP.TRANS.REF.LEN(2) = 16
    YP.TRANS.AMOUNT.POS(2) = 48         ;* CI_10021150
    YP.TRANS.AMOUNT.LEN(2) = 23         ;* CI_10004552

    YP.DATE.POS(3) = 136      ;* CI_10021150
    YP.DATE.LEN(3) = 5
    YP.TRANS.REF.POS(3) = 119 ;* CI_10021150
    YP.TRANS.REF.LEN(3) = 16
    YP.TRANS.AMOUNT.POS(3) = 95         ;* CI_10021150
    YP.TRANS.AMOUNT.LEN(3) = 23         ;* CI_10004552

*
    YP.DATA.LINE = SPACE(142) ;* CI_10004552
    YP.PAGE.COUNT = 0
    YP.LINES.PER.PAGE = 60
    YP.LINE.COUNT = YP.LINES.PER.PAGE + 1
    YP.LINE.SPACING = ""
*

    RETURN
*
*-----------------------------------------------------------------------------
*
CHECK.PRINT.LINE:
*****************
*
* Check page end conditions
*
    YP.LINE.COUNT = YP.LINE.COUNT + YP.LINE.SPACING + 1
    IF (YP.LINE.COUNT + YP.CHECK.LINES) > YP.LINES.PER.PAGE THEN
        GOSUB PRINT.REPORT.HEADER
        YP.LINE.COUNT = YP.LINE.COUNT + YP.LINE.SPACING + 1
    END
*
* Print space lines as required
*
    IF YP.LINE.SPACING > 0 THEN
        FOR YPI = 1 TO YP.LINE.SPACING
            PRINT
        NEXT
    END
*
* Print data line
*
    PRINT YP.DATA.LINE
    RETURN
*
*-----------------------------------------------------------------------------
*
PRINT.REPORT.HEADER:
********************
*
    YP.PAGE.COUNT += 1
    YP.RHEAD1[129,5] = FMT(YP.PAGE.COUNT,"5RZ")
    HEADING YP.RHEAD1
    PRINT YP.RHEAD2
    PRINT YP.RHEAD3
    PRINT
    PRINT YP.RHEAD4
    PRINT YP.RHEAD5
    PRINT
    YP.LINE.COUNT = 6
    RETURN
*
*-----------------------------------------------------------------------------
*
PROCESS.TRIAL.BAL.DETAILS:
**************************
* SELECT ALL ACCOUNTS WITH CATEGORY < 10000 & INTERNAL ACCOUNTS
    FOR Z =1 TO 2

        GOSUB SELECT.ACCOUNTS

*--------------------------------------------------------------
* FOR EACH ACCOUNT NO ,ENTRIES ARE ARRIVED FROM STMT.PRINTED.
* READ AND PROCESSED
        K = 1
        Y.SELECT.ACT.NO = Y.ACT.NO<K>
        LOOP UNTIL Y.SELECT.ACT.NO = "" DO
            Y.AET.ID = Y.SELECT.ACT.NO
            Y.AF.ID = Y.SELECT.ACT.NO
            YP.TOT.TRANS = 0
            GOSUB READ.ACCOUNT.FILE     ;* Return Y.AF.REC
*  FOR EACH ACCOUNT NO ACCT.ENT.TODAY IS READ
            AC.NO = ""
            AC.NO<1> = Y.AET.ID
            AC.NO<2> = 2      ;*get entries from ACCT.ENT.LWORK.DAY
            ENT.LIST = ""
            ERROR.MSG = ""
            CALL AC.GET.ACCT.ENT.TODAY.LWORKDAY(AC.NO,ENT.LIST,ERROR.MSG)
            R.ACCT.ENT.TODAY = ENT.LIST
*  SELECT LIST IS MADE ACTIVE

            IF R.ACCT.ENT.TODAY NE "" THEN
* ACCOUNT DETAILS ARE PRINTED ALONGWITH OPENING BALANCE
                GOSUB PRINT.ACCOUNT.DETAILS
* CORRESSPONDING STMT.ENTRY RECORDS ARE SORTED BY AMOUNT DEPENDING
* ON CURENCY
                GOSUB PROCESS.FURTHER
                GOSUB PRINT.CLOSING.BAL.WITH.TRANSACTIONS
            END ELSE
* If there are no transactions print account line & closing balance
* If opening balance is zero then closing balance is also zero
* else opening balance = closing balance
                GOSUB PRINT.ACCOUNT.DETAILS
                GOSUB PRINT.CLOSING.BAL.NO.TRANSACTIONS
            END
            K += 1
            Y.SELECT.ACT.NO = Y.ACT.NO<K>
        REPEAT
    NEXT Z
    RETURN
*
*-----------------------------------------------------------------------------
*
PRINT.CLOSING.BAL.NO.TRANSACTIONS:
**********************************
    YP.DATA.LINE = SPACE(142) ;* CI_10004552
    IF YP.OPEN.BAL = 0 THEN
        IF Y.CCY.DECS = 0 THEN
            YP.AMT.VARI = 0
        END ELSE
            YP.AMT.VARI = "0.":STR("0",Y.CCY.DECS)
        END
        YP.DATA.LINE[YP.ACT.OPEN.CLOS.BAL.POS,YP.ACT.OPEN.CLOS.BAL.LEN] = FMT(YP.AMT.VARI,23:'R')   ;* CI_10004552
    END ELSE
        YP.DATA.LINE[YP.ACT.OPEN.CLOS.BAL.POS,YP.ACT.OPEN.CLOS.BAL.LEN] = FMT(YP.AMT,23:'R')        ;* CI_10004552
    END
    YP.LINE.SPACING = 0
    GOSUB CHECK.PRINT.LINE
    RETURN
*
*-----------------------------------------------------------------------------
*
PRINT.CLOSING.BAL.WITH.TRANSACTIONS:
************************************
    IF YP.CLOS.BAL = 0 THEN
        IF Y.CCY.DECS = 0 THEN
            YP.AMT.VARI = 0
        END ELSE
            YP.AMT.VARI = "0.":STR("0",Y.CCY.DECS)
        END
        YP.DATA.LINE[YP.ACT.OPEN.CLOS.BAL.POS,YP.ACT.OPEN.CLOS.BAL.LEN] = FMT(YP.AMT.VARI,23:'R')   ;* CI_10004552
    END ELSE
        YP.DATA.LINE[YP.ACT.OPEN.CLOS.BAL.POS,YP.ACT.OPEN.CLOS.BAL.LEN] = FMT(YP.AMT,23:'R')        ;* CI_10004552
    END
    YP.LINE.SPACING = 0
    GOSUB CHECK.PRINT.LINE
    RETURN
*
*-----------------------------------------------------------------------------
*
PROCESS.FURTHER:
****************
*  CHECK FOR CURRENCY

    IF LCCY = Y.AF.REC<AC.CURRENCY> THEN
        LCY = 1
        FCY = 0
    END ELSE
        LCY = 0
        FCY = 1
    END

    J = 1
    YP.DATA.LINE = SPACE(142) ;* CI_10004552
*
* Read STMT.ENTRY for each id and create a sorted list Y.SORTED.LIST.
*
    Y.SORTED.LIST = ''        ;* currency amounts in AR or DR order.
    Y.SORTED.LIST.DETAILS = ''          ;* details to print for each amount.
    YP.SELECT.STMT.ENT.ID = R.ACCT.ENT.TODAY<J>
    LOOP UNTIL YP.SELECT.STMT.ENT.ID = "" DO
        Y.SE.ID = YP.SELECT.STMT.ENT.ID
        GOSUB READ.STMT.ENTRY
        GOSUB BUILD.SORT
        YP.SELECT.STMT.ENT.ID = R.ACCT.ENT.TODAY<J>
    REPEAT
*
* Print transactions in sorted order from Y.SORTED.LIST.
*
    J = 1
    M = 1
    YP.AC.STE.CURRENCY = Y.SORTED.LIST<J>
    LOOP UNTIL YP.AC.STE.CURRENCY = "" DO
        GOSUB PROCESS.PRINT.TRANSACTION
        YP.AC.STE.CURRENCY = Y.SORTED.LIST<J>
    REPEAT
*
    GOSUB CHECK.PRINT.LINE
    YP.DATA.LINE = SPACE(142) ;* CI_10004552
    YP.CLOS.BAL = YP.TOT.TRANS + YP.OPEN.BAL
    YP.AMT = YP.CLOS.BAL
    YREF.CCY = Y.AF.REC<AC.CURRENCY>
    GOSUB GET.CCY.DECIMALS
    GOSUB FORMAT.AMT
    GOSUB UPDATE.OPEN.BAL.FILE
    RETURN
*
*-----------------------------------------------------------------------------
*
BUILD.SORT:
***********
* Sort transactions by the sort passed through batch data field.
*
    IF LCY = 1 THEN
        YP.AC.STE.CURRENCY = Y.SE.REC<AC.STE.AMOUNT.LCY>
    END ELSE
        YP.AC.STE.CURRENCY = Y.SE.REC<AC.STE.AMOUNT.FCY>
    END
    YP.STE.TRANS.REFERENCE = FIELD(Y.SE.REC<AC.STE.TRANS.REFERENCE>,";",1)

    LOCATE YP.AC.STE.CURRENCY IN Y.SORTED.LIST BY Y.SORT.BY SETTING POS THEN
        NULL
    END
*
* Insert details into the sorted position in the list.
*
    Y.DETAILS      = Y.SE.REC<AC.STE.VALUE.DATE>
    Y.DETAILS<1,2> = Y.AF.REC<AC.CURRENCY>
    Y.DETAILS<1,3> = YP.STE.TRANS.REFERENCE

    INS YP.AC.STE.CURRENCY BEFORE Y.SORTED.LIST<POS>
    INS Y.DETAILS BEFORE Y.SORTED.LIST.DETAILS<POS>
    J +=1

    RETURN
*
*-----------------------------------------------------------------------------
*
PROCESS.PRINT.TRANSACTION:
**************************
    YP.AC.STE.VALUE.DATE = Y.SORTED.LIST.DETAILS<J,1>
    YP.AMT = YP.AC.STE.CURRENCY
    YREF.CCY = Y.SORTED.LIST.DETAILS<J,2>
    GOSUB GET.CCY.DECIMALS
    GOSUB FORMAT.AMT
    IF YP.AC.STE.VALUE.DATE = "" THEN
        YMTHDAY = ""
    END ELSE
        YMTH.REF1 = YP.AC.STE.VALUE.DATE[5,2]
        YMTH.DAY = YP.AC.STE.VALUE.DATE[7,2]
        GOSUB GET.MONTH.NAME
        YMTHDAY = YMTH.NAME:YMTH.DAY
    END
    YP.STE.TRANS.REFERENCE = Y.SORTED.LIST.DETAILS<J,3>
    YP.LINE.SPACING = 0

    YP.DATA.LINE[YP.TRANS.REF.POS(M),YP.TRANS.REF.LEN(M)] = YP.STE.TRANS.REFERENCE
    YP.DATA.LINE[YP.TRANS.AMOUNT.POS(M),YP.TRANS.AMOUNT.LEN(M)] = FMT(YP.AMT,23:'R')
    YP.DATA.LINE[YP.DATE.POS(M),YP.DATE.LEN(M)] = YMTHDAY
    YP.TOT.TRANS += YP.AC.STE.CURRENCY

    J += 1
    M += 1
    IF M > 3 THEN
        M = 1
        YP.LINE.SPACING = 0
        GOSUB CHECK.PRINT.LINE
        YP.DATA.LINE = SPACE(142)       ;* CI_10004552
    END
    RETURN
*
*-----------------------------------------------------------------------------
*
PRINT.ACCOUNT.DETAILS:
**********************
    YP.LINE.SPACING = 2
    YP.CHECK.LINES = 3
    YP.DATA.LINE = SPACE(142) ;* CI_10004552
    YP.DATA.LINE[YP.ACT.POS,YP.ACT.LEN] = Y.AET.ID
    YP.DATA.LINE[YP.ACT.SHORT.POS,YP.ACT.SHORT.LEN] = Y.AF.REC<AC.SHORT.TITLE>
    YP.DATA.LINE[YP.ACT.CATEGORY.POS,YP.ACT.CATEGORY.LEN] = Y.AF.REC<AC.CATEGORY>
    YP.DATA.LINE[YP.ACT.CURRENCY.POS,YP.ACT.CURRENCY.LEN] = Y.AF.REC<AC.CURRENCY>
    YP.DATA.LINE[YP.ACT.CURRENCY.MKT.POS,YP.ACT.CURRENCY.MKT.LEN] = Y.AF.REC<AC.CURRENCY.MARKET>
    YP.DATA.LINE[YP.ACT.POS.TYPE.POS,YP.ACT.POS.TYPE.LEN] = Y.AF.REC<AC.POSITION.TYPE>
    GOSUB OPENING.BALANCE
    YP.AMT = YP.OPEN.BAL
    YREF.CCY = Y.AF.REC<AC.CURRENCY>
    GOSUB GET.CCY.DECIMALS
    GOSUB FORMAT.AMT
    IF YP.OPEN.BAL = 0 THEN
        IF Y.CCY.DECS = 0 THEN
            YP.AMT.VARI = 0
        END ELSE
            YP.AMT.VARI = "0.":STR("0",Y.CCY.DECS)
        END
        YP.DATA.LINE[YP.ACT.OPEN.CLOS.BAL.POS,YP.ACT.OPEN.CLOS.BAL.LEN] = FMT(YP.AMT.VARI,23:'R')   ;* CI_10004552
    END ELSE
        YP.DATA.LINE[YP.ACT.OPEN.CLOS.BAL.POS,YP.ACT.OPEN.CLOS.BAL.LEN] = FMT(YP.AMT,23:'R')        ;* CI_10004552
    END
    GOSUB CHECK.PRINT.LINE
    YP.CHECK.LINES = 0
    YP.LINE.SPACING = 0
    RETURN
*
*-----------------------------------------------------------------------------
*
OPENING.BALANCE:
****************
    Y.OB.ID = Y.AET.ID

    READ Y.OB.REC FROM F.RE.OPEN.BAL, Y.OB.ID ELSE
        Y.OB.REC = ""
    END
    YP.OPEN.BAL = Y.OB.REC<RE.AOB.OPEN.BAL>
    IF YP.OPEN.BAL = "" THEN
        YP.OPEN.BAL = 0
    END
    RETURN
*
*------------------------------------------------------------------------
*
GET.CCY.DECIMALS:
*****************
*
* Pick up currency decimals directly from memory if available
* else call standard routine to get the decimals
*
    YNO.OF.DECS = ""
    LOCATE YREF.CCY IN Y.CCY.TABLE<1> SETTING YCCY.LOC THEN
        IF YCCY.LOC <> "" THEN
            Y.CCY.DECS = Y.DECIMAL.TABLE<YCCY.LOC>
        END
    END ELSE
        YNO.OF.DECS = "NO.OF.DECIMALS"
        CALL UPD.CCY(YREF.CCY,YNO.OF.DECS)
        Y.CCY.TABLE<YCCY.LOC> = YREF.CCY
        Y.DECIMAL.TABLE<YCCY.LOC> = YNO.OF.DECS
        Y.CCY.DECS = YNO.OF.DECS
        YCCY.LOC = ""
    END

    RETURN
*
*------------------------------------------------------------------------
*
FORMAT.AMT:
***********
*
    YP.AMT = OCONV(ICONV(YP.AMT,'MD':Y.CCY.DECS),'MD':Y.CCY.DECS:',Z')
    RETURN
*
*------------------------------------------------------------------------
*
*
*-----------------------------------------------------------------------------
*
UPDATE.OPEN.BAL.FILE:
    Y.OB.REC<RE.AOB.OPEN.BAL> = YP.CLOS.BAL
    Y.OB.REC<RE.AOB.BAL.DATE> = TODAY
    WRITE Y.OB.REC ON F.RE.OPEN.BAL,Y.OB.ID
    RETURN
*
*------------------------------------------------------------------------
*
READ.STMT.ENTRY:
****************
    Y.SE.REC = ""
    READ Y.SE.REC FROM F.STMT.ENTRY,Y.SE.ID ELSE
        YERROR = "& MISSING IN &":FM:Y.SE.ID:VM:YF.STMT.ENTRY
        GOSUB FATAL.ERROR
    END
    AMOUNT.LCY = Y.SE.REC<AC.STE.AMOUNT.LCY>
    AMOUNT.FCY = Y.SE.REC<AC.STE.AMOUNT.FCY>
    RETURN
*
*-----------------------------------------------------------------------------
*
READ.ACCOUNT.FILE:
******************
    Y.AF.REC = ""
    READ Y.AF.REC FROM F.ACCOUNT,Y.AF.ID ELSE
        YERROR = "& MISSING IN &":FM:Y.AF.ID:VM:YF.ACCOUNT
        GOSUB FATAL.ERROR
    END
    RETURN
*
*-----------------------------------------------------------------------------
*
GET.MONTH.NAME:
***************
*
    IF LEN(YMTH.REF1) = 1 THEN
        YMTH.REF1 = "0":YMTH.REF1
    END
*
* Month names are stored in T.REMTEXT according to the
* language used in order separated by space
*
    YMTH.NAME = FIELD(T.REMTEXT(19)," ",YMTH.REF1)
    RETURN
*
*-----------------------------------------------------------------------------
*
SELECT.ACCOUNTS:
****************
* Select the Account file. First pass, all accounts with Category <10000
* Second pass, all accounts with @ID not numeric.

    IF Z = 1 THEN
*Category < 10000
        THE.ARGS = '10000'
        IF C$MULTI.BOOK THEN
            Y.ACT.NO = dasAccountCategoryLtCoCodeById
            THE.ARGS<2>= ID.COMPANY
        END ELSE
            Y.ACT.NO = dasAccountCategoryLtById
        END
    END ELSE
*@ID > '@'
        YP.LINE.COUNT = 60

        THE.ARGS = '@'
        IF C$MULTI.BOOK THEN
            Y.ACT.NO = dasAccountIdGtCoCodeById
            THE.ARGS<2>= ID.COMPANY
        END ELSE
            Y.ACT.NO = dasAccountIdGtById
        END
    END

    CALL DAS("ACCOUNT",Y.ACT.NO,THE.ARGS,'')

    RETURN
*
*-----------------------------------------------------------------------------
*
FATAL.ERROR:
************
*
    CALL PRINTER.CLOSE(REPORT.ID,PRT.UNIT,'')
    PRINT YERROR
    TEXT = YERROR
    CALL FATAL.ERROR("RE.ACCT.TRIAL.BAL")
*
*----------------------------------------------------------------------
END

