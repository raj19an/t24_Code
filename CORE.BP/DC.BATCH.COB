    SUBROUTINE DC.BATCH.COB(BATCH.KEY)
*************************************************************************
* <Rating>-200</Rating>
*
* This routine has been written from the previous DC.REP.PH and DC.SUS routines, leaving
* only the reporting side to the routines while the update of DC.EOD.SUPSENSE and
* the Suspense processing is done here.
*
* It will read the DC.BATCH.CONTROL record, if the batch is unbalanced
* then the DC.BATCH.CONTROL record is written to DC.EOD.SUSPENSE, a DIFFERENCE entry
* is raised  and the raised DC entry is moved to history.
*
* It will check each DC item, if unauthorised and not in HLD it will write the record to
* DC.EOD.SUSPENSE. raise a suspense entry  move the new DC item to History and delete.
* the item from the DATA.CAPTURE$NAU file.
*
* The DC.BATCH.CONTROL record is deleted and written to a new file DC.BATCH.CONTROL.HIST
*
* Note: DC.DEPT.BATCH.CONTROL for the COB date will be cleared as a post job.
*
*****************************************************************************
*
**** MODIFICATIONS****
*
* 06/04/05 - CI_10029007
*            Load correct company in multibook
*
* 19/07/05 - CI_10032455
*            POSITION Entries are being raised when there is an unauthorized
*            DATA.CAPTURE for a Contingent Account.
*
* 14/09/05 - CI_10034595
*            Initialising the undefined variables
*
* 27/02/07 - BG_100013081
*            CODE.REVIEW changes.
*
* 21/03/07 - EN_10003280
*            IDESCRIPTOR CLEANUP
*
* 13/04/09 - EN_10004040
*            Ref: SAR-2008-09-18-0003. Multi GAAP Reporting
*            For Balancing process getting hardcoded ACCOUNT.CLASS to raise
*            Suspense entries is removed. Instead its retrieved from DC.PARAMETER for the
*            respective POSITION.TYPE of the BATCH in process.
*
* 24/07/09 - BG_100024646
*            Populate the POSITION.TYPE of the BATCH in the SUSPENSE or DIFFERENCE raised.
*
* 08/11/11 - Task 303589
*            In STMT.ENTRY the field CRF.MAT.DATE is updated wrongly for difference entries,
*            changes done to update the history record ie R.NEW.DC.
*_______________________________________________________________________
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.COMPANY
    $INSERT I_DC.BATCH.COB.COMMON
    $INSERT I_F.DC.BATCH.CONTROL
    $INSERT I_F.STMT.ENTRY
    $INSERT I_F.DATA.CAPTURE
    $INSERT I_F.DC.PARAMETER
*_______________________________________________________________________
*
MAIN.PROCESS:
*----------*
    PROCESS.RECORD = 1
    IF LEN(BATCH.KEY) GT 7 AND BATCH.KEY[3,5] NE JUL.DATE THEN
        PROCESS.RECORD = 0
    END
    IF PROCESS.RECORD THEN
        GOSUB INITIALISE
        GOSUB PROCESS.DC.ENTRIES
        GOSUB PROCESS.BATCH
    END
    RETURN
*
*________________________________________________________________________
*
INITIALISE:
*--------*
    BATCH.REC = ''
    DC.BAT.CONTINGENT = ''
    SUS.ENTRY.CAT = ''
    DIFF.ENTRY.CAT = ''
    PROCESSDATE = TODAY
    NO.OF.ITEMS = 0
    R.NEW.TEMP = '' ;* CI_10034595 S/E
    R.DC.PARAM = ''
    POS.TYPE = ''

    RETURN
*________________________________________________________________________
*
PROCESS.DC.ENTRIES:
*----------------*
    READ BATCH.REC FROM F.DC.BATCH.CONTROL, BATCH.KEY ELSE
        BATCH.REC = ''        ;* BG_100013081 - S
    END   ;* BG_100013081 - E

    IF BATCH.REC<DC.BAT.ITEMS.USED> = "" THEN
        RETURN      ;* BG_100013081 - S
    END   ;* BG_100013081 - E

    BATCH.COMPANY = BATCH.REC<DC.BAT.COMPANY>

    IF BATCH.COMPANY NE ID.COMPANY THEN
        CALL LOAD.COMPANY(BATCH.COMPANY)
    END
*
* The category to raise suspense entry is retrieved from DC.PARAMETER for the
* repective POSITION.TYPE of the BATCH.
*
    DC.BAT.CONTINGENT = BATCH.REC<DC.BAT.CONTINGENT.ACCT>
    POS.TYPE = BATCH.REC<DC.BAT.POSITION.TYPE>
* If there is no POS type updated in the DC.BATCH.CONTROL then assume it as TR.
    IF NOT(POS.TYPE) THEN
        POS.TYPE = "TR"
    END
    GOSUB GET.DC.PARAM.CATEGORY

*Loop through each item of the batch
    NO.OF.ITEMS = (COUNT(BATCH.REC<DC.BAT.ITEMS.USED>,@VM) + 1)

    B.CNT = 1
    LOOP UNTIL B.CNT > NO.OF.ITEMS
        CURR.ITEM = FMT(BATCH.REC<DC.BAT.ITEMS.USED ,B.CNT>,'3"0"R')
*

        IF BATCH.KEY MATCHES "'DC'1N0N" THEN
            ITEM.KEY = FMT(BATCH.KEY,'14"0"R'):CURR.ITEM    ;* EN_10002033

        END ELSE
            ITEM.KEY = FMT(BATCH.KEY,'7"0"R'):CURR.ITEM     ;* EN_10002033
        END


        READ ITEM.REC FROM F.DATA.CAPTURE$NAU, ITEM.KEY ELSE

            READ ITEM.REC FROM F.DATA.CAPTURE, ITEM.KEY ELSE
                ITEM.REC = "" ;* BG_100013081 - S
            END     ;* BG_100013081 - E
        END

        BEGIN CASE
        CASE ITEM.REC<DC.DC.RECORD.STATUS>[2,3] = "HLD"
* Delete the held record  moving it to history.
            CALL DC.HISTORY.MOVE(ITEM.KEY,ITEM.REC,'')

        CASE ITEM.REC<DC.DC.RECORD.STATUS> <> ""
            ID.NEW = ITEM.KEY

* Process suspense processing for the unauthorised item

            GOSUB SUSPENSE.PROCESSING

* After the suspense processing the new authorised DC entry and original DC item to history, the routine
* will take care of deleting the unauthorised record from DATA.CAPTURE$NAU

            CALL DC.HISTORY.MOVE(ID.NEW,R.NEW.DC,ITEM.REC)

* Write the record to DC.EOD.SUSPENSE, it will be used

            WRITE ITEM.REC TO F.DC.EOD.SUSPENSE, ITEM.KEY
* Write also the R.NEW.TEMP to F.DC.EOD.SUSPENSE with ';1' to the key
            WRITE R.NEW.TEMP TO F.DC.EOD.SUSPENSE, ITEM.KEY:';':1     ;*  WILL BE USED IN DC.SUS FOR REPORTING


        CASE OTHERWISE
* If it is an authorised item then move it to history and delete the live record
            CALL DC.HISTORY.MOVE(ITEM.KEY,ITEM.REC,'')
        END CASE
        B.CNT = B.CNT + 1
    REPEAT

    RETURN
*________________________________________________________________________________
*
GET.DC.PARAM.CATEGORY:
*---------------------*
* Read DC.PARAMETER and locate the POSITION.TYPE to get SUSP and DIFF categories.

    READ R.DC.PARAM FROM F.DC.PARAMETER, "SYSTEM" ELSE
        R.DC.PARAM = ''
    END
    LOCATE POS.TYPE IN R.DC.PARAM<DC.PA.DC.POS.TYPE,1> SETTING POS THEN
        DIFF.ENTRY.CAT = R.DC.PARAM<DC.PA.DC.DIFF.CATEG,POS>
        SUS.ENTRY.CAT = R.DC.PARAM<DC.PA.DC.SUSP.CATEG,POS>
        IF DC.BAT.CONTINGENT EQ 'Y' THEN
            DIFF.ENTRY.CAT = R.DC.PARAM<DC.PA.DC.CONT.DIF.CAT,POS>
            SUS.ENTRY.CAT = R.DC.PARAM<DC.PA.DC.CONT.SUS.CAT,POS>
        END
    END ELSE
        TEXT = "CATEGORY NOT DEFINED FOR POSITION TYPE '":POS.TYPE:"' IN DC.PARAMETER"
        CALL FATAL.ERROR("DC.BATCH.COB")
    END
    RETURN
*________________________________________________________________________________
*
PROCESS.BATCH:
*-----------*
    IF BATCH.REC<DC.BAT.LCY.AMOUNT.DEBIT> <> BATCH.REC<DC.BAT.LCY.AMOUNT.CREDIT> THEN
        IF BATCH.REC<DC.BAT.COMPANY> = "" THEN
            BATCH.REC<DC.BAT.COMPANY> = ID.COMPANY          ;* BG_100013081 - S
        END         ;* BG_100013081 - E
        IF BATCH.KEY MATCHES "'DC'1N0N" THEN
            ID.NEW = BATCH.KEY:"999"
        END ELSE
            ID.NEW = FMT(BATCH.KEY,'7"0"R'):"999"
        END
        GOSUB SUSPENSE.PROCESSING
* Move the difference entry to History
        CALL DC.HISTORY.MOVE(ID.NEW, R.NEW.DC,'')

        WRITE BATCH.REC TO F.DC.EOD.SUSPENSE, BATCH.KEY:"999"
* Write the R.NEW.TEMP TO F.DC.EOD.SUSPENSE WITH ';1' added to the key
        WRITE R.NEW.TEMP TO F.DC.EOD.SUSPENSE, BATCH.KEY:"999":';':1


    END
* Now  write the DC.BATCH.CONTROL record to DC.BATCH.CONTROL.HIST and delete
* the record
    WRITE BATCH.REC TO F.DC.BATCH.CONTROL.HIST, BATCH.KEY
    DELETE F.DC.BATCH.CONTROL, BATCH.KEY
    RETURN
*_______________________________________________________________________________
*
SUSPENSE.PROCESSING:
*-----------------*
    V = DC.DC.AUDIT.DATE.TIME


    IF ID.NEW[3] = "999" THEN
*
* MUST BE A BATCH RECORD - NEED TO FORMAT DIFFERENCE ENTRY
*

        GOSUB PROCESS.BATCH.RECORD      ;* BG_100013081 - S / E

    END ELSE

*
* MUST BE A SUSPENSE ENTRY - FOR A SINGLE ITEM
*
        GOSUB PROCESS.SINGLE.ITEM       ;* BG_100013081 - S / E

    END
* Complete the R.NEW.DC array
    R.NEW.DC<DC.DC.ACCOUNT.NUMBER> = R.NEW.TEMP<AC.STE.ACCOUNT.NUMBER>
    R.NEW.DC<DC.DC.AMOUNT.LCY> = R.NEW.TEMP<AC.STE.AMOUNT.LCY>
    R.NEW.DC<DC.DC.NARRATIVE> = R.NEW.TEMP<AC.STE.NARRATIVE>
    R.NEW.DC<DC.DC.INPUTTER> = "***_SYSGEN"
    R.NEW.DC<DC.DC.AUTHORISER> = "***_SYSGEN"
    B.TEMP = TIMEDATE()
    R.NEW.DC<DC.DC.DATE.TIME> = PROCESSDATE[3,6]:B.TEMP[1,2]:B.TEMP[4,2]
    R.NEW.DC<DC.DC.STMT.NO> = R.NEW(V-10)


    RETURN
*________________________________________________________________________________
*
PROCESS.BATCH.RECORD:
*------------------*
    R.NEW.DC = ""
    ACCOUNT.NO = LCCY:DIFF.ENTRY.CAT:"0001"
    IF C$MULTI.BOOK THEN
        ACCOUNT.NO := R.COMPANY(EB.COM.SUB.DIVISION.CODE)
    END
*
    ENTRIES.TOT=0
    LCCY.DR.TOT=0
    LCCY.CR.TOT=0
    FCCY.DR.TOT=0
    FCCY.CR.TOT=0
*
    IF BATCH.REC<DC.BAT.ITEMS.USED> NE "" THEN
        VALUE.COUNT=COUNT(BATCH.REC<DC.BAT.ITEMS.USED>,VM)+1
        ENTRIES.TOT=BATCH.REC<DC.BAT.ITEMS.USED,VALUE.COUNT>
    END
    IF BATCH.REC<DC.BAT.LCY.AMOUNT.DEBIT> NE "" THEN
        LCCY.DR.TOT=BATCH.REC<DC.BAT.LCY.AMOUNT.DEBIT>
    END
    IF BATCH.REC<DC.BAT.LCY.AMOUNT.CREDIT> NE "" THEN
        LCCY.CR.TOT=BATCH.REC<DC.BAT.LCY.AMOUNT.CREDIT>
    END
    IF BATCH.REC<DC.BAT.FCY.AMOUNT.DEBIT> NE "" THEN
        FCCY.DR.TOT=BATCH.REC<DC.BAT.FCY.AMOUNT.DEBIT>
    END
    IF BATCH.REC<DC.BAT.FCY.AMOUNT.CREDIT> NE "" THEN
        FCCY.CR.TOT=BATCH.REC<DC.BAT.FCY.AMOUNT.CREDIT>
    END
*
    R.NEW.TEMP<AC.STE.ACCOUNT.NUMBER> = ACCOUNT.NO

    R.NEW.TEMP<AC.STE.COMPANY.CODE> = BATCH.REC<DC.BAT.COMPANY>       ;* COMPANY FROM BATCH REC.

    R.NEW.TEMP<AC.STE.AMOUNT.LCY> = BATCH.REC<DC.BAT.LCY.AMOUNT.DEBIT> - BATCH.REC<DC.BAT.LCY.AMOUNT.CREDIT>

    IF R.NEW.TEMP<AC.STE.AMOUNT.LCY> > 0 THEN
        R.NEW.TEMP<AC.STE.TRANSACTION.CODE> = "98"          ;* TRANSACTION CODE

        R.NEW.DC<DC.DC.TRANSACTION.CODE> = "98"
        R.NEW.DC<DC.DC.SIGN> = "C"
    END ELSE
        R.NEW.TEMP<AC.STE.TRANSACTION.CODE> = "99"          ;* TRANSACTION CODE

        R.NEW.DC<DC.DC.TRANSACTION.CODE> = "99"
        R.NEW.DC<DC.DC.SIGN> = "D"
    END
    R.NEW.TEMP<AC.STE.NARRATIVE> = "DIFFERENCE ENTRY DATA CAPTURE"

    FOR X = AC.STE.PL.CATEGORY TO AC.STE.DEPARTMENT.CODE
        R.NEW.TEMP<X> = ""
    NEXT X
    R.NEW.TEMP<AC.STE.POSITION.TYPE> = POS.TYPE   ;* Position type of the BATCH in process.
    R.NEW.TEMP<AC.STE.TRANS.REFERENCE> = ID.NEW
    R.NEW.TEMP<AC.STE.SYSTEM.ID> = "DC"
    R.NEW.TEMP<AC.STE.BOOKING.DATE> = TODAY
    R.NEW.TEMP<AC.STE.ACCOUNTING.DATE> = BATCH.REC<DC.BAT.ACCOUNTING.DATE>
    R.NEW.TEMP<AC.STE.STMT.NO> = ""
    R.NEW.TEMP<AC.STE.OVERRIDE> = ""
    R.NEW.TEMP<AC.STE.PRODUCT.CATEGORY> = DIFF.ENTRY.CAT    ;* CI_10032455 S/E
    X = LOWER(R.NEW.TEMP)
    CALL EB.ACCOUNTING("DATA.CAPTURE","SAO",X,'')
    R.NEW.TEMP<AC.STE.STMT.NO> = R.NEW(V-10)
    RETURN
*__________________________________________________________________________________
*
PROCESS.SINGLE.ITEM:
*-----------------*
    R.NEW.DC = ''
*
    IF ITEM.REC<DC.DC.RECORD.STATUS>[2,3] <> "HLD" THEN
        R.NEW.TEMP<AC.STE.ACCOUNTING.DATE> = ITEM.REC<DC.DC.ACCOUNTING.DATE>
        R.NEW.TEMP<AC.STE.STMT.NO> = ITEM.REC<DC.DC.STMT.NO>          ;* SET STMT NO. FOR EOD.ACCOUNTING
        R.NEW(DC.DC.STMT.NO) = ITEM.REC<DC.DC.STMT.NO>      ;* SET STMT NO. FOR EOD.ACCOUNTING
        CALL EB.ACCOUNTING("DC","DEL","","")
    END
*
* NEEDS CODE FOR ACCOUNT NO.
*
*
* If there is no account no. ie the entry is a category entry, the key
* to suspend to should be the local currency suspense account. EB8800119
*
    IF ITEM.REC<DC.DC.CURRENCY> = "" OR ITEM.REC<DC.DC.ACCOUNT.NUMBER> = "" THEN
        ACCOUNT.NO = LCCY:SUS.ENTRY.CAT:"0001"
    END ELSE
        ACCOUNT.NO = ITEM.REC<DC.DC.CURRENCY>:SUS.ENTRY.CAT:"0001"
    END
*
    R.NEW.TEMP<AC.STE.ACCOUNT.NUMBER> = ACCOUNT.NO
    FOR X = AC.STE.COMPANY.CODE TO AC.STE.NARRATIVE
        R.NEW.TEMP<X> = ITEM.REC<X>
    NEXT X
    FOR X = AC.STE.PL.CATEGORY TO AC.STE.VALUE.DATE
        R.NEW.TEMP<X> = ""
    NEXT X
*
* Set R.NEW.TEMP 12 - 14 to null for the call to accounting if the entry
* is a category entry, as these fields are for information purposes only.
* EB8800119.
*
    IF ITEM.REC<1> = "" THEN
        R.NEW.TEMP<AC.STE.CURRENCY> = ""
        R.NEW.TEMP<AC.STE.AMOUNT.FCY> = ""
        R.NEW.TEMP<AC.STE.EXCHANGE.RATE> = ""
        TMP.ACC.NO=FMT(ITEM.REC<7>,"L##-###")
        R.NEW.TEMP<AC.STE.NARRATIVE,1> = "ORIG PL CATEGORY=":TMP.ACC.NO
    END ELSE
        R.NEW.TEMP<AC.STE.CURRENCY> = ITEM.REC<DC.DC.CURRENCY>
        R.NEW.TEMP<AC.STE.AMOUNT.FCY> = ITEM.REC<DC.DC.AMOUNT.FCY>
        R.NEW.TEMP<AC.STE.EXCHANGE.RATE> = ITEM.REC<DC.DC.EXCHANGE.RATE>
        TMP.ACC.NO=FMT(ITEM.REC<DC.DC.ACCOUNT.NUMBER>,"16L")
        R.NEW.TEMP<AC.STE.NARRATIVE,1> = "ORIG ACCT NO=":TMP.ACC.NO
    END
    R.NEW.TEMP<AC.STE.NARRATIVE,2> = "SUSPENSED BY DATA CAPTURE"
    R.NEW(DC.DC.STMT.NO) = ITEM.REC<DC.DC.STMT.NO>          ;* SET STMT NO. FOR EOD.ACCOUNTING
********
**
*******
    IF R.NEW.TEMP<AC.STE.COMPANY.CODE> = "D" THEN
        R.NEW.TEMP<AC.STE.AMOUNT.LCY> = -R.NEW.TEMP<AC.STE.AMOUNT.LCY>
        IF R.NEW.TEMP<AC.STE.AMOUNT.FCY> NE "" THEN
            R.NEW.TEMP<AC.STE.AMOUNT.FCY> = -R.NEW.TEMP<AC.STE.AMOUNT.FCY>
        END
    END
    R.NEW.TEMP<AC.STE.COMPANY.CODE> = ITEM.REC<DC.DC.CO.CODE>         ;* COMPANY CODE

*-
    R.NEW.TEMP<AC.STE.CURRENCY.MARKET> = ITEM.REC<DC.DC.CURRENCY.MARKET>
*-
    R.NEW.TEMP<AC.STE.POSITION.TYPE> = POS.TYPE   ;* Position type of the BATCH in process.
    R.NEW.TEMP<AC.STE.TRANS.REFERENCE> = ID.NEW
    R.NEW.TEMP<AC.STE.SYSTEM.ID> = "DC"
    R.NEW.TEMP<AC.STE.BOOKING.DATE> = TODAY
    R.NEW.TEMP<AC.STE.STMT.NO> = ""
    R.NEW.TEMP<AC.STE.OVERRIDE> = ""

    R.NEW.TEMP<AC.STE.INPUTTER> = "***_SYSGEN"
    R.NEW.TEMP<AC.STE.AUTHORISER> = "***_SYSGEN"
    B.TEMP = TIMEDATE()
    R.NEW.TEMP<AC.STE.DATE.TIME> = PROCESSDATE[3,6]:B.TEMP[1,2]:B.TEMP[4,2]
    R.NEW.TEMP<AC.STE.PRODUCT.CATEGORY> = SUS.ENTRY.CAT     ;* CI_10032455 S/E
    X = LOWER(R.NEW.TEMP)     ;*  USE X AS ARRAY
    CALL EB.ACCOUNTING("DATA.CAPTURE","SAO",X,'')
    R.NEW.TEMP<AC.STE.STMT.NO> = R.NEW(V-10)
* Set the new DC entry as the previous one then will change
    R.NEW.DC = ITEM.REC
*
    RETURN          ;* BG_100013081 - E
*____________________________________________________________________________________
*
END

