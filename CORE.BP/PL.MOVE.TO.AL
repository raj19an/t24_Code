*-----------------------------------------------------------------------------
* <Rating>-202</Rating>
*-----------------------------------------------------------------------------
* Version 31 09/02/05  GLOBUS Release No. G15.2.00 19/02/05
*
*-----------------------------------------------------------------------
    SUBROUTINE PL.MOVE.TO.AL(WRK.ID)
*-----------------------------------------------------------------------
* The PL.CLOSE.OUT has been multi-threaded and split in multiple jobs.
* This job will generate a CATEG.ENTRY for each currency in the CPL to
* offset the balance. It will also group the total into a work file
* PL.CLOSE.OUT.WORK using AL.GROUPING. The AL.GROUPING holds the elements
* that makes up the  CPL.
*------------------------------------------------------------------------
* 23/04/07 - BG_100013447
*            To ensure the correct Internal account is checked
*            for MB environment.
*            Change of field name
*
* 12/05/08 - EN_10003635
*            Based on ACCOUNT.PARAMETER setup, update to ACCT.ENT.TODAY and
*            ACCT.ENT.LWORK.DAY is made optional.
*
* 02/04/09 - BG_100022995
*            Need to populate TRANS.REFERENCE field for raising stmt entries
*
* 13/04/09 - EN_10004040 Ref: SAR-2008-09-18-0003
*            Multi GAAP Reporting
*            From the PL.AL.POS.LIST we can get the CLOSE.CATEGORY and PL.PREFIX.
*            So that the hardcoding is removed.
*
* 02/09/09 - EN_10004309
*            Ref: SAR-2009-08-19-0002
*            Multi GAAP redesign
*            1. The second component in the PL.CLOSE.OUT.WORK ID is retrieved for APPLIC.ID.
*            2. SYSTEM.ID holds 'PL.':POSITION.TYPE
*            3. Fatal out if Position type is not present in FX.POS.TYPE.
*            4. Now close category is taken from PL.CLOSE.PARAMETER under position type.
*               if category is not given in PL.CLOSE.PARAMETER then fatal out.
*
* 04/03/10 - RTC WORK ITEM 26925
*            Changes done to update the opening balance of the account
*            before deleting the ACCT.ENT.TODAY
*
* 27/05/11 - Enhancement 182581 / Task 209173
*            Move Account Balance Fields to ECB.
*            Introduced Service routines to get, update and set the account balances.
*
* 19/08/11 - Defect 262690 / Task 262720
*            F.READ called with incorrect arguments.
*
* 07/12/2011 - DEFECT 281731 / TASK 335852
*              Wrong Updation of Online Cleared Balance and Working Balance
*              in Value Dated Accounting system
*
* 18/01/12 - Defect 340165  / Task 340720
*            Initialised the variable RETRY
*
*-----------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.STMT.ENTRY
    $INSERT I_F.CONSOLIDATE.PRFT.LOSS
    $INSERT I_F.CONSOLIDATE.COND
    $INSERT I_F.ACCOUNT
    $INSERT I_F.CATEG.ENTRY
    $INSERT I_F.DATES
    $INSERT I_F.COMPANY
    $INSERT I_PL.MOVE.TO.AL.COMMON
    $INSERT I_F.PL.CLOSE.PARAMETER
    $INSERT I_F.ACCOUNT.PARAMETER
    $INSERT I_ParameterDetails

*
MAIN.PARA:
*---------
*
    GOSUB INITIALISE


    GOSUB ACCUMULATE.WRK.RECORDS


    GOSUB GET.ACCT.DETAILS
    GOSUB STMT.ACCOUNTING
    IF R.ACCOUNT.PARAMETER<AC.PAR.ENT.TODAY.UPDATE>[1,1] NE "N" THEN
        GOSUB UPDATE.ACCT.ENT ;*
    END

    IF SAVE.ID.COMPANY <> ID.COMPANY  THEN
        ID.COMPANY = SAVE.ID.COMPANY
        CALL LOAD.COMPANY(ID.COMPANY)
    END
    RETURN

*--------------------------------------------------------------------------
*
INITIALISE:
*----------

    SAVE.ID.COMPANY = ID.COMPANY

    Y.STMT.ARRAY = ""
    DIM YR.ACCOUNT(AC.AUDIT.DATE.TIME)
    MAT YR.ACCOUNT = ""
    MAT R.NEW = ""
    POS.TYPE = ""
    PL.PREFIX = ""
    Y.PL.CATEGORY = ""
    SYS.ID = ''
    V = 11
    RETURN
*-------------------------------------------------------------------------
GET.ACCT.DETAILS:
*===============

    DIM YR.ACCOUNT(AC.AUDIT.DATE.TIME)
    MAT YR.ACCOUNT = ""
    Y.ACL.REC = ""
*-- Locate the Prefix of the key in the PL.AL.POS.LIST to get the FX.POS.TYPE record.
*-- The position type and Pl.close.category is retreived from that record.

    LOCATE APPLIC.ID IN PL.AL.POS.LIST<2,1> SETTING POS THEN
        POS.TYPE = PL.AL.POS.LIST<1,POS>
        PL.PREFIX = PL.AL.POS.LIST<2,POS>
        SYS.ID = 'PL.':POS.TYPE
    END ELSE
        E = 'RE-FX.POS.TYPE.MISS'
        ARG.3 = APPLIC.ID
        GOSUB FATAL.ERROR
    END
    LOCATE POS.TYPE IN R.PLC.PARAM<PL.PAR.POSITION.TYPE,1> SETTING CATEG.POS THEN
        Y.PL.CATEGORY = R.PLC.PARAM<PL.PAR.CLOSE.CATEGORY,CATEG.POS>
    END
    IF NOT(Y.PL.CATEGORY) THEN
        E = 'RE.RTN.FX.POS.TYPE.PLCATEGORY.NOT.DEFINED'
        ARG.3 = APPLIC.ID
        GOSUB FATAL.ERROR
    END

    GOSUB FIND.ACCOUNT
    Y.PL.ACCT.CATEGORY = YR.ACCOUNT(AC.CATEGORY)
    Y.PL.ACCT.OFFICER = YR.ACCOUNT(AC.ACCOUNT.OFFICER)
    Y.PL.CUSTOMER = YR.ACCOUNT(AC.CUSTOMER)

    RETURN
*---------------------------------------------------------------------------------------
FIND.ACCOUNT:
*-----------
    IF Y.PL.CATEGORY THEN     ;* proceed only if CHECK.CAT has a value
        Y.ACCT = LCCY:Y.PL.CATEGORY:"0001"

        SIZE=AC.AUDIT.DATE.TIME
        ERR.MSG = ""
        CALL F.MATREAD(FN.ACCOUNT,Y.ACCT,MAT YR.ACCOUNT,SIZE,F.ACCOUNT,ERR.MSG)

        * Check whether I should raise an error again
        IF  ERR.MSG THEN

            ARG.3 = ""
            GOSUB CHECK.BRANCH.ACCOUNT  ;*
        END
        IF  ERR.MSG  THEN
            MAT YR.ACCOUNT = ""
            ERR.MSG = ""
            E = "ACCOUNT ":Y.ACCT:" IS MISSING IN ":FN.ACCOUNT
            ARG.3 = Y.ACCT
            GOSUB FATAL.ERROR
        END

    END

    RETURN

*---------------------------------------------------------------------
ACCUMULATE.WRK.RECORDS:
*=====================
    PLC.WRK.LIST = WRK.ID
    CONVERT "|" TO @FM IN PLC.WRK.LIST
    TOT.PLC.WRK = 0
    PLC.WRK.REC = ""

    IF PLC.WRK.LIST THEN
        LOOP
            REMOVE PLC.WRK.ID FROM PLC.WRK.LIST SETTING DELIM
        WHILE PLC.WRK.ID:DELIM
            SUB.DIV.CODE = ""
            APPLIC.ID = PLC.WRK.ID['.',2,1]
            GROUP.ID = FIELD(PLC.WRK.ID,"*",1)    ;*  Will be used in Narrative by which CPL has been grouped.

            CO.CODE = FIELD(PLC.WRK.ID,'.',1)

            IF CO.CODE <> ID.COMPANY THEN
                CALL LOAD.COMPANY(CO.CODE)
            END
            * If processing MB then get the Sub division code for the Lead company
            * If an Internal account does not exist in the 12 digit format, there should be
            * one with 16 digit at least for the Lead company.
            IF CO.CODE <> R.COMPANY(EB.COM.FINANCIAL.COM) THEN
                GOSUB GET.SUB.DIV.CODE
            END ELSE
                SUB.DIV.CODE = R.COMPANY(EB.COM.SUB.DIVISION.CODE)
            END


            * PLC.WRK.ID consist of the following:
            * Company.Aplicid.Ccy.Algrp.Algrp....-CR(or DR):"*":@User.No

            CALL F.READ(FN.PL.CLOSE.OUT.WORK,PLC.WRK.ID,PLC.WRK.REC, F.PL.CLOSE.OUT.WORK,ERR.MSG)

            * Accumulate the totals
            TOT.PLC.WRK += PLC.WRK.REC<1>         ;* Net Amount
            CALL F.DELETE(FN.PL.CLOSE.OUT.WORK,PLC.WRK.ID)
        REPEAT

    END
    RETURN
*-------------------------------------------------------------------------------
FILL.STMT.CONSTANTS:
*==================
    Y.SE.REC = ""

    Y.SE.REC<AC.STE.ACCOUNT.NUMBER> = Y.ACCT
    Y.SE.REC<AC.STE.CUSTOMER.ID> = Y.PL.CUSTOMER
    Y.SE.REC<AC.STE.PRODUCT.CATEGORY> = Y.PL.ACCT.CATEGORY
    Y.SE.REC<AC.STE.ACCOUNT.OFFICER> = Y.PL.ACCT.OFFICER
    Y.SE.REC<AC.STE.POSITION.TYPE> = POS.TYPE
    Y.SE.REC<AC.STE.SYSTEM.ID> = SYS.ID
    Y.SE.REC<AC.STE.COMPANY.CODE> = CO.CODE
    Y.SE.REC<AC.STE.CURRENCY.MARKET> = 1
    Y.SE.REC<AC.STE.BOOKING.DATE> = TODAY
    Y.SE.REC<AC.STE.PROCESSING.DATE> = R.PLC.PARAM<PL.PAR.PROCESSING.DATE>
    Y.SE.REC<AC.STE.INPUTTER> = TNO:'_':OPERATOR
    Y.SE.REC<AC.STE.AUTHORISER> = TNO:'_':OPERATOR

    RETURN

*-----------------------------------------------------------------------
STMT.ACCOUNTING:
*===============

    IF TOT.PLC.WRK > 0 THEN
        GOSUB FILL.STMT.CONSTANTS
        Y.SE.REC<AC.STE.AMOUNT.LCY> = TOT.PLC.WRK
        Y.SE.REC<AC.STE.TRANSACTION.CODE> = "198"
        Y.SE.REC<AC.STE.NARRATIVE> = "YEAR END PL ENTRY ":R.PLC.PARAM<PL.PAR.PROCESSING.DATE>[1,4]
        Y.SE.REC<AC.STE.OUR.REFERENCE> = GROUP.ID
        Y.SE.REC<AC.STE.TRANS.REFERENCE> = GROUP.ID
        CONVERT FM TO VM IN Y.SE.REC
        Y.STMT.ARRAY<-1> = Y.SE.REC
    END

    IF TOT.PLC.WRK < 0 THEN
        GOSUB FILL.STMT.CONSTANTS
        Y.SE.REC<AC.STE.AMOUNT.LCY> = TOT.PLC.WRK
        Y.SE.REC<AC.STE.TRANSACTION.CODE> = "199"
        Y.SE.REC<AC.STE.NARRATIVE> = "YEAR END PL ENTRY ":R.PLC.PARAM<PL.PAR.PROCESSING.DATE>[1,4]
        Y.SE.REC<AC.STE.OUR.REFERENCE> = GROUP.ID
        Y.SE.REC<AC.STE.TRANS.REFERENCE> = GROUP.ID
        CONVERT FM TO VM IN Y.SE.REC
        Y.STMT.ARRAY<-1> = Y.SE.REC
    END
    IF Y.STMT.ARRAY <> "" THEN
        CALL EB.ACCOUNTING("PLCLOSE","SAO",Y.STMT.ARRAY,"")
    END

    Y.STMT.ACCT = Y.STMT.ARRAY<AC.STE.ACCOUNT.NUMBER,1>
    RETURN

*-----------------------------------------------------------------------
*** <region name= <GET.SUB.DIV.CODE>
GET.SUB.DIV.CODE:
*===================
    EB.ERR = ""
    LEAD.COMP = R.COMPANY(EB.COM.FINANCIAL.COM)
    LEAD.CO.REC = ""
    CALL CACHE.READ("F.COMPANY", LEAD.COMP, LEAD.CO.REC, EB.ERR)
    SUB.DIV.CODE = LEAD.CO.REC<EB.COM.SUB.DIVISION.CODE>
    RETURN
*-----------------------------------------------------------------------
*** <region name= CHECK.BRANCH.ACCOUNT>
CHECK.BRANCH.ACCOUNT:
*===================
    MAT YR.ACCOUNT = ""
    IF C$MULTI.BOOK THEN      ;* look for an account in the master company
        SAVE.YACCT = Y.ACCT
        Y.ACCT := SUB.DIV.CODE
        ERR.MSG = ""
        CALL F.MATREAD(FN.ACCOUNT,Y.ACCT,MAT YR.ACCOUNT,SIZE,F.ACCOUNT,ERR.MSG)
        Y.ACCT = SAVE.YACCT:'0000'
    END

    RETURN
*------------------------------------------------------------------------
FATAL.ERROR:
*-----------
* It will crash if there is no Internal account
* or Position type setup is not done.

    BATCH.DETAILS<1> = 3
    TEXT = E
    CALL.ARG = ''
    CALL.ARG<1> = 'PL.MOVE.TO.AL'
    CALL.ARG<3> = ARG.3       ;* Missing Account
    CALL.ARG<4> = E
    CALL.ARG<5> = 'YES'       ;* Requires a fix
    CALL.ARG<6> = ''


    CALL FATAL.ERROR(CALL.ARG)

    RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= UPDATE.ACCT.ENT>
UPDATE.ACCT.ENT:
***
* Get the Stmt Ids, remove them from ACCT.ENT.TODAY and write them to ACCT.ENT.LWORK.DAY
    YSTMT.NO.ALL = R.NEW(V-10)
    IF YSTMT.NO.ALL = "" THEN

        RETURN
    END

    YENT.DT = YSTMT.NO.ALL<1,1>
    YAF = 2         ;* Stmt.Ids are in the 2nd place
    YENT.BEGIN1 = FIELD(YSTMT.NO.ALL<1,YAF>,"-",1)
    YENT.END1 = FIELD(YSTMT.NO.ALL<1,YAF>,"-",2)
    IF YENT.END1 = "" THEN
        YENT.END1 = YENT.BEGIN1
    END

    FOR YSTMT.NO = YENT.BEGIN1 TO YENT.END1
        YENT.ID = YENT.DT:STR("0",4-LEN(YSTMT.NO)):YSTMT.NO
        GOSUB REMOVE.ACCT.ENT.TODAY     ;*  Remove the Id from ACCT.ENT.TODAY and add it to ACCT.ENT.LWORK.DAY

    NEXT YSTMT.NO

    RETURN
    RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= REMOVE.ACCT.ENT.TODAY>
REMOVE.ACCT.ENT.TODAY:
***
    AET.REC = ""
    FN.CONCAT.NAME = FN.ACCT.ENT.TODAY
    F.CONCAT = F.ACCT.ENT.TODAY
    ACTION = 'D'

    GOSUB UPDATE.AET          ;*

    AET.REC = ""
    FN.CONCAT.NAME = FN.ACCT.ENT.LWORK.DAY
    F.CONCAT = F.ACCT.ENT.LWORK.DAY
    ACTION = 'W'
    GOSUB UPDATE.AET


    RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= UPDATE.AET>
UPDATE.AET:
***
    RETRY = ''
    CALL F.READU(FN.CONCAT.NAME, Y.STMT.ACCT, AET.REC,F.CONCAT, YERR,RETRY)

    BEGIN CASE
        CASE ACTION EQ 'D'
            LOCATE YENT.ID IN AET.REC<1> SETTING YPOS THEN
                DEL AET.REC<YPOS>
                GOSUB UPDATE.OPEN.BAL
            END
            IF AET.REC THEN
                CALL F.WRITE(FN.CONCAT.NAME, Y.STMT.ACCT, AET.REC)
            END ELSE
                CALL F.DELETE(FN.CONCAT.NAME, Y.STMT.ACCT)
            END

        CASE ACTION EQ 'W'

            LOCATE YENT.ID IN AET.REC<1> SETTING YPOS ELSE
                AET.REC<-1> = YENT.ID
            END

            CALL F.WRITE(FN.CONCAT.NAME, Y.STMT.ACCT, AET.REC)


    END CASE
    RETURN
*** </region>
*----------------------------------------------------------------------------------------
UPDATE.OPEN.BAL:
*---------------
    ERR.TEXT = ''
    R.ACCOUNT = ''
    R.STMT.ENTRY = ''
    CALL F.READ(FN.STMT.ENTRY,YENT.ID,R.STMT.ENTRY,F.STMT.ENTRY,ERR.ENTRY)

* Check if account exists
    CALL F.READ(FN.ACCOUNT,Y.STMT.ACCT,R.ACCOUNT,F.ACCOUNT,ERR.TEXT)
    IF ERR.TEXT THEN
        RETURN
    END

* Lock ECB for update by calling generic routine for ECB.
    RECORD.LOCK = 'LOCK'
    CONTRACT.DETAILS = ''
    YERR = ''
    CALL EB.READ.CONTRACT.BALANCES(Y.STMT.ACCT, CONTRACT.DETAILS, YERR, RECORD.LOCK)

* Build the entry information and pass the rule to be used for update of balances
    PARAMETER.DETAILS = ''
    PARAMETER.DETAILS<In.amount> = R.STMT.ENTRY<AC.STE.AMOUNT.LCY>
    PARAMETER.DETAILS<In.basedOnEntry> = "PL.MOVE.TO.AL"

    GOSUB UPDATE.OPEN.ACTUAL.BAL

    GOSUB UPDATE.OPEN.CLEARED.BAL

* Call the generic routine to write updated ECB record.
    CALL EB.WRITE.CONTRACT.BALANCES(Y.STMT.ACCT, CONTRACT.DETAILS)
*
    RETURN
*
    RETURN
*-----------------------------------------------------------------------------------------
UPDATE.OPEN.ACTUAL.BAL:
*----------------------
* Get open actual balance from account, update with the entry amount and map to the ECB record

    CALL AccountService.getOpenActualBalance(Y.STMT.ACCT, openActualBal, response)
    CALL AccountService.updateOpenActualBalance(PARAMETER.DETAILS, openActualBal, balanceUpdate, response)
    CALL AccountService.setOpenActualBalance(openActualBal, CONTRACT.DETAILS, response)

    RETURN
*-----------------------------------------------------------------------------------------
UPDATE.OPEN.CLEARED.BAL:
*-----------------------
* Get open cleared balance from account, update with the entry amount and map to the ECB record

    CALL AccountService.getOpenClearedBalance(Y.STMT.ACCT, openClearedBal, response)
    CALL AccountService.updateOpenClearedBalance(PARAMETER.DETAILS, openClearedBal, balanceUpdate, response)
    CALL AccountService.setOpenClearedBalance(openClearedBal, CONTRACT.DETAILS, response)

    RETURN
*-----------------------------------------------------------------------------------------
    END

