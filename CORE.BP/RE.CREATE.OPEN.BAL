*-----------------------------------------------------------------------------
* <Rating>24</Rating>
*-----------------------------------------------------------------------------
* Version 5 29/09/00  GLOBUS Release No. G11.0.00 29/06/00
* Version 9.1.0A released on 29/09/89
    SUBROUTINE RE.CREATE.OPEN.BAL
*
*------------------------------------------------------------------------
*
* This program is used to create opening balance file for the customer
* and internal accounts
*
* For customer accounts records are selected(sort) from accounts file
* with CATEGORY less than 9999. For internal accounts, records are
* selected with id > @ (id statring with alphabets )
* F or each account, account file is read and a record is written in
* opening balance file with account no as id and opening balance as a
* field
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
*     OB              F.RE.OPEN.BAL
*    AF                 F.ACCOUNT
* e.g.  Associated variable names for file F.STMT.ENTRY are
*       Y.SE.ID  for record ID and
*       Y.SE.REC for dynamic array record.
*
*------------------------------------------------------------------------
*
* 15/05/06 - EN_10002924
*            Use core routine and set the flag ENT.TODAY.UPDATE in
*            in ACCOUNT.PARAMETER to get OPEN.ACTUAL.BAL and OPEN.CLEARED.BAL
*            to avoid the usage of OPEN balances fields in ACCOUNT application
*            and hence allow removal of ACCT.ENT.TODAY .
*************************************************************************************
* INSERT routines
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ACCOUNT
    $INSERT I_F.RE.ACCT.OPEN.BAL
    $INSERT I_F.DATES
*
*------------------------------------------------------------------------
*
*
*************************************************************************
*
MAIN.PROCESS:
*============
*
* equate for opening bal
*
* Open required files for printing
*
    GOSUB OPEN.REQD.FILES
*
*      Create opening balance file
    GOSUB PROCESS.OPEN.BALANCE
* Successful program run
*
    RETURN
*
*-----------------------------------------------------------------------
***************   END OF MAIN ROUTINE   ********************
*------------------------------------------------------------------------
*
OPEN.REQD.FILES:
*===============
*
    F.RE.ACCT.OPEN.BAL = ""
    YF.RE.OPEN.BAL = "F.RE.ACCT.OPEN.BAL"
    CALL OPF(YF.RE.OPEN.BAL,F.RE.ACCT.OPEN.BAL)
*
    F.ACCOUNT = ""
    YF.ACCOUNT = "F.ACCOUNT"
    CALL OPF(YF.ACCOUNT,F.ACCOUNT)
    RETURN
*-----------------------------------------------------------------------
PROCESS.OPEN.BALANCE:
    Y.OB.REC = ""
    YP.SELECTION = "SSELECT ":YF.ACCOUNT:""
    Y.ACT.NO = ""
    CALL !HUSHIT(1)
    CLEARSELECT
    EXECUTE YP.SELECTION
    CALL !HUSHIT(0)
    IF @SYSTEM.RETURN.CODE < 0 THEN
        NULL
    END ELSE
        LOOP
            READNEXT ACCID ELSE NULL
        WHILE ACCID DO
            Y.ACT.NO<-1> = ACCID
        REPEAT
    END
    K = 1
    Y.SELECT.ACT.NO = Y.ACT.NO<K>
    LOOP UNTIL Y.SELECT.ACT.NO = "" DO
        Y.AF.ID = Y.SELECT.ACT.NO
        Y.OB.ID = Y.SELECT.ACT.NO
* Read account file
        GOSUB READ.ACCOUNT.FILE
        Y.OB.REC<RE.AOB.CURRENCY> = Y.AF.REC<AC.CURRENCY>
        Y.OB.REC<RE.AOB.BAL.DATE> = R.DATES(EB.DAT.LAST.WORKING.DAY)
* Get balances
        GOSUB GET.ACCOUNT.BALANCES
        YOPEN.ACTUAL.BAL = YBALANCE
        Y.OB.REC<RE.AOB.OPEN.BAL> = YOPEN.ACTUAL.BAL
        GOSUB UPDATE.OPEN.BAL.FILE
        K += 1
        Y.SELECT.ACT.NO = Y.ACT.NO<K>
    REPEAT
    RETURN

*
UPDATE.OPEN.BAL.FILE:
    WRITE Y.OB.REC ON F.RE.ACCT.OPEN.BAL,Y.OB.ID
    RETURN
**************************************************************************
READ.ACCOUNT.FILE:
    Y.AF.REC = ""
    READ Y.AF.REC FROM F.ACCOUNT,Y.AF.ID ELSE
        YERROR = "& MISSING IN &":FM:Y.AF.ID:VM:YF.ACCOUNT
    END
    RETURN
*******************************************************************************************************
GET.ACCOUNT.BALANCES:
********************
* Get OPEN.ACTUAL.BAL using the core routine
    BALANCE.DATE = R.DATES(EB.DAT.LAST.WORKING.DAY)
    YBALANCE = ""
    CR.MVMT = ""
    DR.MVMT = ""
    ERR = ""
    CALL EB.GET.ACCT.BALANCE(Y.AF.ID,Y.AF.REC,"BOOKING",BALANCE.DATE,"",YBALANCE,CR.MVMT,DR.MVMT,ERR)
    RETURN
*********************************************************************************************************
END

