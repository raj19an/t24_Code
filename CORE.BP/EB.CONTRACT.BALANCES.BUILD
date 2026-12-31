* Version n dd/mm/yy  GLOBUS Release No. 200509 29/07/05
*-----------------------------------------------------------------------------
* <Rating>-212</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE EB.CONTRACT.BALANCES.BUILD(OPEN.BALANCE,OPEN.BAL.LCL, OPEN.ASSET.TYPE, OPEN.CURRENCY,ACCT.REC,
    ENTRY.TYPE, ENTRY.ID, ENTRY.REC, CONTRACT.BAL.ID, CONSOL.KEY,ASSET.TYPE,
    APPLICATION.ID,VALUE.DATE, MAT.DATE,WRITE.REC,R.CONTRACT.BALANCES)
*
* This routine will create and update the EB.CONTRACT.BALANCES file
* for the contract id.
*
* It may be used to build or rebuild the  EB.CONTRACT.BALANCES from various
* application
* IN PARAM DEFINIIONS:
* ====================
* OPEN.BALANCE:      The Opening Balance for the asset type and maturity date, will be blank if
*                    building the movements, e.g OPEN.ACTUAL.BAL for account
* OPEN.BAL.LCL:      The local equivalent for Contingent only.
* OPEN.ASSET.TYPE:   The open asset type as defined in the contract
* OPEN.CURRENCY:     If building the balance, then this would be the currency of the contract.
* ACCT.REC:          Passed for Account only.
* ENTRY.TYPE:        Will be passed if building the movement, e.g 'S' for STMT.ENTRY
* ENTRY.ID  :        Will be passed if building the movement, e.g STMT.ID
* ENTRY.REC :        Will be passed if building the movement, e.g the STMT.ENTRY record
* CONTRACT.BAL.ID:   Will be the contract id , e.g ACCOUNT id
* CONSOL.KEY:        Will be passed if building the balance.
* ASSET.TYPE:        Will be the Open.Asset.type if building the balance
*                    or the CATEGORY if building the interest and charges,
*                    or the type of the balance from the contract.
* APPLICATION.ID<1>:    The application of the contract, e.g 'ACCOUNT'
* APPLICATION.ID<2>:    The product code, e.g 'AC'
* APPLICATION.ID<3>:    The company code to populate in ECB
* VALUE.DATE:        For forward types
* MAT.DATE:
* WRITE.REC:         If set to '1' then EB.CONTRACT.BALANCES will be written, otherwise
*                    R.EB.CONTRACT.BALANCES will be returned.
*
* OUT PARAM DEFINITIONS:
* =====================
* R.CONTRACT.BALANCES:   If WRITE.REC is not set the record for EB.CONTRACT.BALANCES
*                        is returned, otherwise, the record is written and
*                        R.EB.CONTRACT.BALANCES is returned as blank.
*-----------------------------------------------------------------------------------------
* Maintenance
* ===========
* 04/05/06 - BG_100011162
*            The Curr.Asset.Type is not populated for all asset types.
* 16/05/06 - BG_10001187
*            Open.Asset.Type is blank for account with contingent entries only
* 24/05/06 - BG_100011274
*            Make sure Contingent local equv balance is updated
* 01/08/06 - EN_10002974
*            Update STATIC.CHANGE.TODAY if possible sign change.
* 27/10/06 - BG_100012333
*            Change COMPANY.CODE to CO.CODE
* 31/01/07 - EN_10003112
*            In Multi-book, to get the company code from the consol key.
*
*
*19/06/08 - CI_10056190
*            Though OPEN.ASSET.TYPE and CONSOL.KEY are updated in ACCOUNT record,
*            EB.CONTRACT.BALANCES is not updated with OPEN.ASSET.TYPE as OPEN.ACTUAL.BAL
*            of account is 0. Fix has been done to update OPEN.ASSET.TYPE and CONSOL.KEY
*            in EB.CONTRACT.BALANCES if updated in ACCOUNT record.
*
* 24/09/08 - CI_10057934
*            CUSTOMER in EB.CONTRACT.BALANCES is not getting updated
*
* 15/12/08 - BG_100021319
*            EB.CONTRACT.BALANCES not built properly.
*
* 30/03/09 - BG_100023030
*            To initialise the variable "RETRY"
*
* 02/07/09 - CI_10064199
*            Mismatch after upgrading to R08.004.
*            TYPE.SYSDATE updated without processing date.
*
* 20/08/09 - EN_10004280
*            Changes done to pouplate the CO.CODE field in ECB, if company code is passed
*            through in parameter APPLICATION.ID.
*
* 03/12/09 - CI_10067600
*            Changes done to calculate the new balance correctly by considering all the multi values
*            for particular asset type as we do in AC.CONTRACT.BALANCES.UPDATE routine .
*
* 10/12/09 - CI_10068132
*            No need to update OPEN.BALANCE field in ECB when an account has OPEN.ASSET.TYPE as "NILOPEN"
*
*
* 28/07/2010 - DEFECT 70550 / TASK 71748
*              Made changes in CONV.ACCOUNT.ECB not to call this routine to update
*              open balance '0' when OPEN.ASSET.TYPE as "NILOPEN"
*
**********************************************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ACCOUNT.PARAMETER
    $INSERT I_F.DATES
    $INSERT I_F.STMT.ENTRY
    $INSERT I_F.ACCOUNT
    $INSERT I_F.CONSOLIDATE.COND
    $INSERT I_F.CATEG.ENTRY
    $INSERT I_F.USER
    $INSERT I_F.EB.CONTRACT.BALANCES
    $INSERT I_EOD.AC.CONV.ENTRY.COMMON
    $INSERT I_RE.INIT.COMMON


    GOSUB INITIALISE

    BEGIN CASE
    CASE OPEN.BALANCE OR (OPEN.BALANCE = "0")
        BALANCES.BAL.ID = CONTRACT.BAL.ID
        GOSUB CHECK.RECORD
    CASE ENTRY.REC
        GOSUB DETERMINE.ASSET.TYPE
        GOSUB CHECK.RECORD
        GOSUB UPDATE.MOVEMENT
        GOSUB CHECK.CURR.TYPE
    CASE OTHERWISE
    END CASE

    IF WRITE.REC THEN
        GOSUB WRITE.RECORD
        R.CONTRACT.BALANCES = ''
    END
*
    RETURN
*
*-----------------------------------------------------------------------
INITIALISE:
*==========
*
    IF C$MULTI.BOOK THEN
        CO.CODE = FIELD(CONSOL.KEY,".",17)
    END ELSE
        CO.CODE = ID.COMPANY
    END

* If called from EOD.AC.CONV.ENTRY then do not need to open file.
    IF NOT(EOD.AC.CONV.ENTRY) THEN
        FN.EB.CONTRACT.BALANCES = 'F.EB.CONTRACT.BALANCES'
        F.EB.CONTRACT.BALANCES = ''
        CALL OPF(FN.EB.CONTRACT.BALANCES, F.EB.CONTRACT.BALANCES)
*
** Call RE.APPLICATIONS to get a list of COMBined products
** COMB.APP.ABBREV<1> will contain a list of SPLIT applications
** COMB.APP.ABBREV<2> contains a sub valued list of valid split abbrevs
*
        COMB.APP.ABBREV = "COMB" ; COMB.RETURN = ""
        CALL RE.APPLICATIONS(COMB.APP.ABBREV, COMB.RETURN)
*
*
** Build a list of Forward crf Types
*
        FWD.TYPES = ""
        CALL RE.TYPES("ALL.F", FWD.TYPES)
*
** Build a list of contingent types
*
        Y.CONTINGENT.TYPES = ""
        CALL RE.TYPES("ALL.C", Y.CONTINGENT.TYPES)
*
** Get the list of fields and attributes required
*
        APP.ABBREV = "COND.LOC.FILES" ; APP.RETURN = ''
        CALL RE.APPLICATIONS(APP.ABBREV, APP.RETURN)
        APP.NAMES = APP.RETURN<1>

    END

    R.CONTRACT.BALANCES = ''
    MAT.DATE = ''
    ECB.COMPANY.CODE = ''

    APP.NAME = APPLICATION.ID<1>        ;* Application name e.g 'ACCOUNT'
    APP.ID = APPLICATION.ID<2>          ;* Product code e.g 'AC'
    ECB.COMPANY.CODE = APPLICATION.ID<3>          ;* Company code

* In case of company code is populated in third field of APPLICATION.ID,
* CO.CODE should be populated with that one
*
    IF ECB.COMPANY.CODE THEN
        CO.CODE = ECB.COMPANY.CODE
    END

    IF ENTRY.REC AND ENTRY.ID THEN

        GOSUB GET.BALANCES.ID

    END ELSE
        BALANCES.ID = CONTRACT.BAL.ID
    END



** Read and create the EB.CONTRACT.BALANCES record if required for an ACCOUNT only.
*
    R.CONTRACT.BALANCES = ''
    YERR = ''
    RETRY=''
* If updating the file then lock the record
    IF WRITE.REC THEN
        CALL F.READU(FN.EB.CONTRACT.BALANCES,BALANCES.ID,R.CONTRACT.BALANCES,F.EB.CONTRACT.BALANCES,YERR,RETRY)
    END ELSE
        CALL F.READ(FN.EB.CONTRACT.BALANCES,BALANCES.ID,R.CONTRACT.BALANCES,F.EB.CONTRACT.BALANCES,"")
    END

*
    RETURN
*
*----------------------------------------------------------------------
GET.BALANCES.ID:
*==============
    IF ENTRY.TYPE = "S" AND ENTRY.REC<AC.STE.ACCOUNT.NUMBER> THEN
        APP.ID = "AC"
    END ELSE
        APP.ID = ENTRY.REC<AC.STE.SYSTEM.ID>
    END

    BEGIN CASE
    CASE ENTRY.TYPE = "S"
        BALANCES.ID = CONTRACT.BAL.ID

    CASE ENTRY.TYPE = "C"     ;* Update only required for contract related P&L
        LOCATE APP.ID[1,2] IN COMB.APP.ABBREV<1,1> SETTING CPOS THEN
            LOCATE APP.ID IN COMB.APP.ABBREV<2,CPOS,1> SETTING CPOS2 THEN
                MAIN.APP.ABB = APP.ID
            END ELSE
                MAIN.APP.ABB = APP.ID[1,2]
            END
        END ELSE
            MAIN.APP.ABB = APP.ID[1,2]
        END
        LOCATE MAIN.APP.ABB IN APP.ABBREV<1> SETTING APP.POS THEN
            BALANCES.ID = CONTRACT.BAL.ID
        END ELSE    ;* No application
            BALANCES.ID = ''
        END
    CASE ENTRY.TYPE = "F"
        BALANCES.ID = ''      ;* Nothing to do
    CASE 1
        IF ENTRY.REC<AC.STE.CONTRACT.BAL.ID> THEN
            BALANCES.ID = ENTRY.REC<AC.STE.CONTRACT.BAL.ID>
        END ELSE
            BALANCES.ID = ENTRY.REC<AC.STE.OUR.REFERENCE>
        END

    END CASE
    RETURN



*----------------------------------------------------------------------
CHECK.RECORD:
*===========
    IF R.CONTRACT.BALANCES<ECB.CO.CODE> = '' THEN ;* Create new record

        R.CONTRACT.BALANCES<ECB.CURRENCY> = OPEN.CURRENCY
        R.CONTRACT.BALANCES<ECB.OPEN.ASSET.TYPE> = OPEN.ASSET.TYPE
        R.CONTRACT.BALANCES<ECB.CO.CODE> = CO.CODE          ;* BG_100012333
        R.CONTRACT.BALANCES<ECB.CONSOL.KEY> = CONSOL.KEY
        R.CONTRACT.BALANCES<ECB.DATE.LAST.UPDATE> = TODAY
        R.CONTRACT.BALANCES<ECB.PRODUCT> = APP.ID
        R.CONTRACT.BALANCES<ECB.APPLICATION> = APP.NAME
        R.CONTRACT.BALANCES<ECB.CUSTOMER> = ACCT.REC<AC.CUSTOMER>

    END
    IF OPEN.BALANCE OR OPEN.BALANCE = "0" THEN
        GOSUB UPDATE.SYSBAL.FIELDS
    END
*

    RETURN
*
*----------------------------------------------------------------------
DETERMINE.ASSET.TYPE:
*====================
** Determine the Asset Type and mat date here
** This is returned to EB.ENRTY.REC.UPDATE and used in later processing
*
    ASSET.TYPE = '' ; MAT.DATE = ''
    BEGIN CASE
    CASE ENTRY.TYPE = "S" AND ENTRY.REC<AC.STE.ACCOUNT.NUMBER>
        ASSET.TYPE = R.CONTRACT.BALANCES<ECB.OPEN.ASSET.TYPE>
    CASE ENTRY.TYPE = "C"
        ASSET.TYPE = ENTRY.REC<AC.STE.CURRENCY>
        IF ASSET.TYPE = '' THEN
            ASSET.TYPE = LCCY
        END
    CASE ENTRY.TYPE = "R" OR ENTRY.TYPE = "S"     ;* Crf entry
        ASSET.TYPE = ENTRY.REC<AC.STE.CRF.TYPE>
        MAT.DATE = ENTRY.REC<AC.STE.CRF.MAT.DATE>
    END CASE

    IF ASSET.TYPE = ''  THEN
        ASSET.TYPE = OPEN.ASSET.TYPE
    END
*
    RETURN
*----------------------------------------------------------------------
UPDATE.SYSBAL.FIELDS:
*====================

    PROCESSING.DATE = '' ; TYPE.SYS = ''
    IF ENTRY.REC THEN
        ENTRY.IN = ''
        ENTRY.IN = ENTRY.REC
        CALL AC.VALUE.DATED.ACCTNG('', ENTRY.IN, '', '', '', VD.SYS)
        BEGIN CASE
        CASE ENTRY.REC<AC.STE.PROCESSING.DATE>
            PROCESSING.DATE = ENTRY.REC<AC.STE.PROCESSING.DATE>
        CASE VD.SYS AND ENTRY.REC<AC.STE.VALUE.DATE> > R.DATES(EB.DAT.PERIOD.END) AND ENTRY.REC<AC.STE.SUSPENSE.CATEGORY>
            PROCESSING.DATE = ENTRY.REC<AC.STE.VALUE.DATE>
        CASE 1
            PROCESSING.DATE = TODAY
        END CASE
    END
    IF PROCESSING.DATE > R.DATES(EB.DAT.LAST.WORKING.DAY) THEN
        TYPE.SYS = ASSET.TYPE:"-":PROCESSING.DATE
    END ELSE
        TYPE.SYS = ASSET.TYPE
    END
    IF ASSET.TYPE[2] = 'BL' THEN
        CHK.TYPE = ASSET.TYPE[1,LEN(ASSET.TYPE)-2]
    END ELSE
        CHK.TYPE = ASSET.TYPE
    END

* Update Asset Type
    LOCATE CHK.TYPE IN Y.CONTINGENT.TYPES<1> SETTING CONTINGENT ELSE
        CONTINGENT = ''
    END

    LOCATE TYPE.SYS IN R.CONTRACT.BALANCES<ECB.TYPE.SYSDATE,1> SETTING TYPE.POS ELSE

        R.CONTRACT.BALANCES<ECB.TYPE.SYSDATE, TYPE.POS> = TYPE.SYS

        R.CONTRACT.BALANCES<ECB.CURR.ASSET.TYPE,TYPE.POS> = ASSET.TYPE          ;* BG_100011187


    END
    LOCATE ASSET.TYPE IN FWD.TYPES<1> SETTING FWD.TYPE THEN ;* Store VALUE.DATE
        IF VALUE.DATE THEN
            R.CONTRACT.BALANCES<ECB.VALUE.DATE,TYPE.POS> = VALUE.DATE
        END
    END

*
    IF MAT.DATE THEN
        LOCATE MAT.DATE IN R.CONTRACT.BALANCES<ECB.MAT.DATE, TYPE.POS, 1> SETTING MD.POS ELSE

            R.CONTRACT.BALANCES<ECB.MAT.DATE, TYPE.POS, MD.POS> = MAT.DATE
        END
    END ELSE
        MD.POS = 1
    END
    IF OPEN.BALANCE OR OPEN.BALANCE = "0" THEN
        R.CONTRACT.BALANCES<ECB.OPEN.BALANCE,TYPE.POS,MD.POS>= OPEN.BALANCE

    END
    IF CONTINGENT  AND CHK.TYPE[1,3] NE 'OFF' THEN
        R.CONTRACT.BALANCES<ECB.OPEN.BAL.LCL,TYPE.POS,MD.POS> = OPEN.BAL.LCL
    END

*
*
    R.CONTRACT.BALANCES<ECB.DATE.LAST.UPDATE> = TODAY

*
    RETURN

*-----------------------------------------------------------------------

UPDATE.MOVEMENT:
*===============
*
    GOSUB UPDATE.SYSBAL.FIELDS

*
    IF ENTRY.REC<AC.STE.REVERSAL.MARKER> = "R" AND R.ACCOUNT.PARAMETER<AC.PAR.CRF.REVERSAL.FLAG> = "YES" THEN
        IF ENTRY.REC<AC.STE.AMOUNT.LCY> > 0 THEN
            LOCAL.FIELD = ECB.DB.MVMT.LCL
            FGN.FIELD = ECB.DEBIT.MVMT
        END ELSE
            LOCAL.FIELD = ECB.CR.MVMT.LCL
            FGN.FIELD = ECB.CREDIT.MVMT
        END
    END ELSE
        IF ENTRY.REC<AC.STE.AMOUNT.LCY> > 0 THEN
            LOCAL.FIELD = ECB.CR.MVMT.LCL
            FGN.FIELD = ECB.CREDIT.MVMT
        END ELSE
            LOCAL.FIELD = ECB.DB.MVMT.LCL
            FGN.FIELD = ECB.DEBIT.MVMT
        END
    END
*
** We only store the original local equiv for contingent items otherwise
** have to revalue them
*
    IF CONTINGENT AND CHK.TYPE[1,3] NE 'OFF'  THEN
        R.CONTRACT.BALANCES<LOCAL.FIELD, TYPE.POS,MD.POS> += ENTRY.REC<AC.STE.AMOUNT.LCY>
    END
    IF R.CONTRACT.BALANCES<ECB.CURRENCY> NE LCCY THEN
        R.CONTRACT.BALANCES<FGN.FIELD, TYPE.POS, MD.POS> += ENTRY.REC<AC.STE.AMOUNT.FCY>
    END ELSE
        R.CONTRACT.BALANCES<FGN.FIELD, TYPE.POS, MD.POS> += ENTRY.REC<AC.STE.AMOUNT.LCY>
    END
*
*
** We could also hold a total for P&L for the contract if it would be
** useful
*
    IF ENTRY.TYPE = "C" THEN
        R.CONTRACT.BALANCES<ECB.CATEG.ENT.IDS,-1> = ENTRY.ID          ;* Detailed key not merged
    END
*
    RETURN
*-----------------------------------------------------------------------
CHECK.CURR.TYPE:
*===============
** For accounts and SC check to see there is a change of sign in the current
** type, if so update the CURR.TYPE field and possibly raise RE.STATIC.CHANGE
** .TODAY record
** Possibly do this elsewhere and not for every entry possibly this becomes
** a subroutine
*

    CHECK.TYPE = '' ; NEW.TYPE = ''
    BEGIN CASE
    CASE ENTRY.TYPE = 'S'
        IF R.CONTRACT.BALANCES<ECB.OPEN.ASSET.TYPE> NE "SUSPENS" THEN
            CHECK.TYPE = R.CONTRACT.BALANCES<ECB.OPEN.ASSET.TYPE>
            IF CHECK.TYPE = '' THEN
                CHECK.TYPE = OPEN.ASSET.TYPE
            END
        END
    CASE ENTRY.REC<AC.STE.SYSTEM.ID>[1,2] = "SC" AND ASSET.TYPE[1,4] = 'LIVE'
        CHECK.TYPE = R.CONTRACT.BALANCES<ECB.OPEN.ASSET.TYPE>
    END CASE
*
    IF CHECK.TYPE THEN
*
** Add all movements to get the current type we may actually need to do this for each
** sysdate as if we are running COB we need to exclude tomorrows movements
** and for online we need to include everything
*
        NEW.BAL = '' ; TODAY.POS = ''


        NO.TYPES = DCOUNT(R.CONTRACT.BALANCES<ECB.TYPE.SYSDATE>,VM)
        FOR IDX = 1 TO NO.TYPES
            GOSUB GET.NEW.BAL
        NEXT IDX

        GOSUB DETERMINE.NEW.TYPE

*
        IF TODAY.POS THEN
            R.CONTRACT.BALANCES<ECB.CURR.ASSET.TYPE, TODAY.POS> = NEW.TYPE
            IF NEW.TYPE NE R.CONTRACT.BALANCES<ECB.OPEN.ASSET.TYPE> THEN
                R.CONTRACT.BALANCES<ECB.POSS.SIGN.CHANGE> = "Y"
* Update STATIC.CHANGE.TODAY to trigger sign change process in generic static change process
                OLD.CONSOL.KEY = R.CONTRACT.BALANCES<ECB.CONSOL.KEY>
                SYSTEM.ID = R.CONTRACT.BALANCES<ECB.PRODUCT>
                CALL UPDATE.STATIC.CHANGE.TODAY(CONTRACT.BAL.ID,OLD.CONSOL.KEY,'',SYSTEM.ID)
            END
        END
*
    END
    RETURN

*--------------------------------------------------------------------

GET.NEW.BAL:
***********
    IF R.CONTRACT.BALANCES<ECB.TYPE.SYSDATE,IDX>['-',1,1] = CHECK.TYPE THEN
        IF R.CONTRACT.BALANCES<ECB.TYPE.SYSDATE,IDX>['-',2,1] LE PROCESSING.DATE THEN
            IF R.CONTRACT.BALANCES<ECB.TYPE.SYSDATE,IDX>['-',2,1] = PROCESSING.DATE THEN
                TODAY.POS = IDX         ;* Value to put type into
            END
            NEW.BAL += SUM(R.CONTRACT.BALANCES<ECB.OPEN.BALANCE, IDX>) + SUM(R.CONTRACT.BALANCES<ECB.CREDIT.MVMT, IDX>) + SUM(R.CONTRACT.BALANCES<ECB.DEBIT.MVMT, IDX>)
        END
    END

    RETURN
*--------------------------------------------------------------------

DETERMINE.NEW.TYPE:
*==================

*
    BEGIN CASE
    CASE ENTRY.TYPE = 'S'
        NEW.TYPE = CHECK.TYPE
        CALL AC.DETERMINE.INIT.ASSET.TYPE(BALANCES.ID, ACCT.REC,  NEW.TYPE, NEW.BAL)
    CASE CHECK.TYPE = 'LIVEDB' AND NEW.BAL > 0
        NEW.TYPE = 'LIVECR'   ;* Gone short
    CASE CHECK.TYPE = 'LIVECR' AND NEW.BAL < 0
        NEW.TYPE = 'LIVEDB'   ;* Long position
    CASE CHECK.TYPE = 'DEBIT' AND NEW.BAL > 0
        NEW.TYPE = 'CREDIT'
    CASE CHECK.TYPE = 'OFFDEBIT' AND NEW.BAL > 0
        NEW.TYPE = 'OFFCREDIT'
    CASE CHECK.TYPE = 'CREDIT' AND NEW.BAL < 0
        NEW.TYPE = 'DEBIT'
    CASE CHECK.TYPE = 'OFFCREDIT' AND NEW.BAL < 0
        NEW.TYPE = 'OFFDEBIT'
    CASE CHECK.TYPE = 'NILOPEN' AND NEW.BAL < 0

        NEW.TYPE = 'LIVEDB'
    CASE CHECK.TYPE = 'NILOPEN' AND NEW.BAL > 0

        NEW.TYPE = 'LIVECR'
    CASE 1
        NEW.TYPE = CHECK.TYPE ;* No change
    END CASE

    RETURN
************************************************************

WRITE.RECORD:
*===========
*
    CALL F.WRITE(FN.EB.CONTRACT.BALANCES, BALANCES.ID, R.CONTRACT.BALANCES)

*
    RETURN
*-----------------------------------------------------------------------------
FATAL.ERROR:
*
    TEXT = E ; CALL FATAL.ERROR ("EB.CONTRACT.BALANCES.UPDATE")
    RETURN
*

END

