* Version 23 31/05/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>500</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE SC.EXT.BR.BAL
*************************************************************************
*
* THIS ROUTINE EXTRACTS BALANCES FOR THOSE SECURITIES IDENTIFIED IN
* THE INPUT REQUEST FILE AS READY FOR SOME FORM OF REDEMPTION
*
* THE REQUEST RECORD IS ALSO UPDATED WITH TOTAL NO.NOMINAL
*
* A BALANCES RECORD IS CREATED FOR EACH POSITION RECORD FOR THE REQUESTED
* SECURITY/DEPOSITORY
*
* THE BALANCES RECORD IS WRITTEN TO F.REDEMPTION.CUS$NAU
*
*************************************************************************
*
* CHANGE CONTROL
* --------------
*
* 19/02/97 - GB9700190
*            A Depository record is built for Redemption.Cus by this
*            routine. It must calculate and populate the Gross.Amt field
*            correctly
*
* 14/09/98 - GB9801068
*            Apply the factor to the gross amount.
*
* 21/03/01 - GB0100224
*            The REDEMPTION.CUS key should include the new sub account
*
* 27/04/2001 - GB0100402
*              For own book portfolio single holding, REDEMPTION.CUS
*              is not generated. GROSS.AMT and NET.AMT in REDEMPTION.CUS
*              also not populated. This pif corrects it
*
* 23/09/02 - EN_10001214
*            Conversion of error messages to error codes.
*
* 07/02/03 - CI_10006717
*            After the upgrade running conversion programs check
*            for the company code in LIVE file and unauthorized
*            files. Records are converted for which the company code
*            is present.  Hence the changes are done to populate
*            company code and department code while creating record
*            in INAU status.
*
* 20/02/03 - CI_10006951
*            Fatal error message is stopped if the system fails
*            to read a closed Account.
*
* 28/08/03 - CI_10012130
*            Authorisation of Partial redemption creates Nostro entry
*            where entry should not be created for Partial redemption.
*            This is due to incorrect updation of Gross and Net amount
*            in pif GB0100402.
*
* 21/12/04 - EN_10002382
*            Securities Phase I non stop processing.
*
* 05/04/05 - GLOBUS_EN_10002471
*            Remove pos.con.dp.
*
* 22/04/05 - GLOBUS_EN_10002479
*            Remove pos.con.sec
*
* 30/04/06 - GLOBUS_EN_10002900
*            SC Parameter records to be read using EB.READ.PARAMETER
*
* 22/08/06 - GLOBUS_EN_10003050
*            Removal of -777 & -999 SECURITY.POSITION records
*
* 22/02/07 - EN_10003206
*            Securities DAS Phase II (Product: SC)
*            Call(s) to SC.GET.SECURITY.POSITION.LIST
*            replaced by DAS() calls in core routines
*
* 20/07/10 - 68871: Amend SC routines to use the Customer Service API's
*
* 31/01/11 - Task 126521
*            Change the call to service operation exists to checkExists.
*
*------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ACCOUNT
    $INSERT I_F.CUSTOMER.SECURITY
    $INSERT I_F.COMPANY
    $INSERT I_F.SECURITY.POSITION
    $INSERT I_F.SECURITY.TRANS
    $INSERT I_F.CURRENCY
    $INSERT I_F.REDEMPTION.CUS
    $INSERT I_F.REDEMPTION.DET
    $INSERT I_F.SECURITY.MASTER
    $INSERT I_F.SEC.ACC.MASTER
    $INSERT I_F.PRICE.TYPE
    $INSERT I_F.SC.TRANS.TYPE
    $INSERT I_F.NOMINEE.CODE
    $INSERT I_F.USER
    $INSERT I_F.SUB.ASSET.TYPE
    $INSERT I_F.SC.PARAMETER
    $INSERT I_F.SC.STD.BOND.RED
    $INSERT I_DAS.COMMON
    $INSERT I_DAS.SECURITY.POSITION
    $INSERT I_CustomerService_Exists
*
    EQU TRUE TO 1 , FALSE TO 0
    GOSUB INITIALISE
    IF ER THEN
        RETURN
    END
    GOSUB PROCESS
    RETURN
*--------------------------------------------------------------------------
PROCESS:
*-------
    FACTOR = ""
    CALL SC.GET.CPN.INFO(R.NEW(SC.BAL.VALUE.DATE),FACTOR,"","",SEC)
    ECUR = R.SECURITY.MASTER<SC.SCM.SECURITY.CURRENCY>
    BOND.SHARE = R.SECURITY.MASTER<SC.SCM.BOND.OR.SHARE>
    INTEREST.RATE = R.SECURITY.MASTER<SC.SCM.INTEREST.RATE>
    PRICE.TYPE = R.SECURITY.MASTER<SC.SCM.PRICE.TYPE>
    ACCRUAL.START.DATE = R.SECURITY.MASTER<SC.SCM.ACCRUAL.START.DATE>
    K.SUB.ASSET.TYPE = R.SECURITY.MASTER<SC.SCM.SUB.ASSET.TYPE>
*
    READV KO.FLAG FROM F.SUB.ASSET.TYPE,K.SUB.ASSET.TYPE,SC.CSG.KASSENOBLIGATIONEN ELSE
        KO.FLAG = ''
    END
    IF KO.FLAG = 'YES' & ACCRUAL.START.DATE EQ '' THEN
        KO.PROCESSING = TRUE  ;* Kassenobligationen
    END ELSE
        KO.PROCESSING = FALSE ;* All other processing
    END
*
    RETURNED.LIST    = dasSecurityPositionCustomerSecurity ; * EN_10003206 S
    THE.ARGS         = ID.COMPANY
    THE.ARGS<2>      = SEC
    DAS.TABLE.SUFFIX = ""

    CALL DAS('SECURITY.POSITION', RETURNED.LIST, THE.ARGS, DAS.TABLE.SUFFIX)
    IF E THEN
       RETURNED.LIST = ""
    END                                                    ; * EN_10003206 E
   
    IF DEP NE '' THEN
        GOSUB FILTER.BY.DEP
    END   ;* EN_10002479 e

    IF RETURNED.LIST = "" THEN          ;* EN_10002479
        E ='SC.RTN.NO.DETAIL.RECORDS.CREATED'
        IF RUNNING.UNDER.BATCH THEN
            GOSUB WRITE.EXCEPTION.LOG
        END ELSE
            YCURR.NO = COUNT(R.NEW(SC.RRQ.OVERRIDE),VM) + (R.NEW(SC.RRQ.OVERRIDE) # '')
            YCURR.NO += 1
            TEXT = E
            CALL STORE.OVERRIDE(YCURR.NO)
        END
        RETURN
    END
    NOMINAL.TOTAL = 0
    LOOP  ;* EN_10002471 s
        REMOVE ID.SECURITY.POSITION FROM RETURNED.LIST SETTING MORE.ISP         ;* EN_10002479
    WHILE ID.SECURITY.POSITION:MORE.ISP ;* EN_10002471 e
        GOSUB MAIN.PROCESS
    REPEAT          ;* EN_10002471
*******************************
*  UPDATE TOTAL.NO.NOMINAL
*******************************
*
    IF R.NEW(SC.RRQ.NO.CREATED) = '' THEN
        E ='SC.RTN.NO.DETAIL.RECORDS.CREATED'
        IF RUNNING.UNDER.BATCH THEN
            GOSUB WRITE.EXCEPTION.LOG
        END ELSE

            YCURR.NO += 1
            TEXT = E
            CALL STORE.OVERRIDE(YCURR.NO)
        END
    END
    R.NEW(SC.RRQ.TOTAL.NO.NOMINAL) = NOMINAL.TOTAL
    RETURN
*-------------
MAIN.PROCESS:
*-------------
    YDEP = FIELD(FIELD(ID.SECURITY.POSITION,'.',1),'-',2)
    PROCESS.OK = TRUE
    IF KO.PROCESSING THEN
        MATURITY.DATE = FIELD(ID.SECURITY.POSITION,".",5)
        IF MATURITY.DATE NE EXT.DATE THEN
            IF BOND.SHARE = "B" THEN
                PROCESS.OK = FALSE
            END
        END
    END
    IF PROCESS.OK THEN
        GOSUB READ.SECURITY.POSITION
        IF BANK.MAN[1,1] = 'Y' THEN
            GOSUB READ.TRANS$HIS
            IF NOMINAL THEN
                GOSUB SETUP.REDEMPTION.BAL
                IF PROCESS.POSITION THEN
                    GOSUB WRITE.REDEMPTION.BAL
                    GOSUB DEP.DETAIL.SETUP
                    NOMINAL.TOTAL = NOMINAL.TOTAL+NOMINAL
                END
            END
        END
    END
    RETURN
*-----------------------
DEP.DETAIL.SETUP:
*-----------------------
*
***********************************************************************
* SETUP DUMMY DEPOSITORY RECORD FOR USE AS PRIME RECORD FOR ACCOUNTING
* POSTING OF DEPOSITORY HALF OF ENTRY
***********************************************************************
    REDEMPTION.ID = SEC:PT:DEPO:PT:RTYPE:PT:EXT.DATE:PT:DEPO:"-999."
    REDEMPTION.ID := '.'      ;*GB0100224
    ER = '' ; RETRY = '' ; REDEMPTION.BAL = ""
    CALL F.READU('F.REDEMPTION.CUS$NAU',REDEMPTION.ID,REDEMPTION.BAL,F.REDEMPTION.BAL,ER,RETRY)
    IF ER THEN
        REDEMPTION.BAL<SC.BAL.VALUE.DATE> = R.NEW(SC.RRQ.VALUE.DATE)
        REDEMPTION.BAL<SC.BAL.DEPOSITORY> = DEPO
        REDEMPTION.BAL<SC.BAL.ACC.NO> = DEP.ACC
        REDEMPTION.BAL<SC.BAL.ACCOUNT.CURR> = DEP.CUR
        REDEMPTION.BAL<SC.BAL.REFERENCE.CUR> = R.COMPANY(EB.COM.LOCAL.CURRENCY)
        REDEMPTION.BAL<SC.BAL.REDEMPTION.CCY> = R.NEW(SC.RRQ.SECURITY.CURR)
        RET.CODE = '' ; XCHANGE = ''
        CALL EXCHRATE(CCY.MKT,REDEMPTION.BAL<SC.BAL.REDEMPTION.CCY>,'',R.COMPANY(EB.COM.LOCAL.CURRENCY),'','',XCHANGE,'','',RET.CODE)
        IF RET.CODE<1> THEN
            E = ETEXT ; GOSUB FATAL.ERR
        END
        REDEMPTION.BAL<SC.BAL.REDEM.BASE.RATE> = XCHANGE
        REDEMPTION.BAL<SC.BAL.REQUEST.DEPOSITORY> = DEP
        REDEMPTION.BAL<SC.BAL.RECORD.STATUS> = "INAU" ; REDEMPTION.BAL<SC.BAL.INPUTTER> = TEXT
        TIME.STAMP = TIMEDATE()
        REDEMPTION.BAL<SC.BAL.DATE.TIME> = R.DATES(1)[3,6]:TIME.STAMP[1,2]:TIME.STAMP[4,2]
        REDEMPTION.BAL<SC.BAL.AUTHORISER> = ""
        REDEMPTION.BAL<SC.BAL.CURR.NO> = "1"
        REDEMPTION.BAL<SC.BAL.REFERENCE.NO> = ""
        REDEMPTION.BAL<SC.BAL.STATEMENT.NOS> = ""
        REDEMPTION.BAL<SC.BAL.OVERRIDE> = ""

        REDEMPTION.BAL<SC.BAL.CO.CODE> = ID.COMPANY
        REDEMPTION.BAL<SC.BAL.DEPT.CODE> = R.USER<EB.USE.DEPARTMENT.CODE>

    END
    REDEMPTION.BAL<SC.BAL.NOMINAL.BAL> = REDEMPTION.BAL<SC.BAL.NOMINAL.BAL> + NOMINAL
*
* GB9700190 - Calculate the Gross Amt for a Depository
*
    REDEM.CCY = REDEMPTION.BAL<SC.BAL.REDEMPTION.CCY>
* GB9801068 (Starts Apply the factor if needed)
    UNF.GROSS.LCY.AMT = ""
    UNF.GROSS.SEC.AMT = ""
    UNF.GROSS.ACC.AMT = ""
    IF FACTOR THEN
        GROSS.AMT.RED = R.NEW(SC.RRQ.NOMINAL.REDEEMED)*R.NEW(SC.RRQ.RATE)*FACTOR          ;* GB0100402 S/E
        UNF.GROSS.SEC.CCY = REDEMPTION.BAL<SC.BAL.NOMINAL.BAL>*R.NEW(SC.RRQ.RATE)
        IF R.NEW(SC.RRQ.SECURITY.CURR) NE LCCY THEN
            CCY2 = LCCY ; CCY1 = R.NEW(SC.RRQ.SECURITY.CURR)
            Y1 = UNF.GROSS.SEC.CCY
            GOSUB CALC.EXCHRATE
            IF E THEN
                GOSUB FATAL.ERR
            END
            UNF.GROSS.LCY.AMT = Y2
        END ELSE
            UNF.GROSS.LCY.AMT = UNF.GROSS.SEC.CCY
        END
        ACC.CUR = REDEMPTION.BAL<SC.BAL.ACCOUNT.CURR>
        IF R.NEW(SC.RRQ.SECURITY.CURR) NE ACC.CUR THEN
            CCY2 = ACC.CUR ; CCY1 = R.NEW(SC.RRQ.SECURITY.CURR)
            Y1 = UNF.GROSS.SEC.CCY
            GOSUB CALC.EXCHRATE
            IF E THEN
                GOSUB FATAL.ERR
            END
            UNF.GROSS.ACC.AMT = Y2
        END ELSE
            UNF.GROSS.ACC.AMT = UNF.GROSS.SEC.CCY
        END
    END ELSE
        GROSS.AMT.RED = R.NEW(SC.RRQ.NOMINAL.REDEEMED)*R.NEW(SC.RRQ.RATE)       ;* GB0100402 S/E
    END
    REDEMPTION.BAL<SC.BAL.UNF.GROSS.SEC.CCY> = UNF.GROSS.SEC.AMT
    REDEMPTION.BAL<SC.BAL.UNF.GROSS.LCY.CCY> = UNF.GROSS.LCY.AMT
    REDEMPTION.BAL<SC.BAL.UNF.GROSS.ACC.CCY> = UNF.GROSS.ACC.AMT
* GB9801068 (Ends Apply the factor if needed)
    IF R.NEW(SC.RRQ.UNIT.CURR) = "" THEN
        GROSS.AMT.RED = GROSS.AMT.RED/100
    END
    IF REDEM.CCY = 'CHF' THEN
        CALL SC.CHF.ROUNDING(GROSS.AMT.RED)
    END
    YCCY = REDEM.CCY
    YAMT = GROSS.AMT.RED
    CALL SC.FORMAT.CCY.AMT(YCCY,YAMT)
    IF ETEXT THEN
        E = ETEXT ; GOSUB FATAL.ERR
    END
    REDEMPTION.BAL<SC.BAL.GROSS.AMT> = YAMT
    GOSUB WRITE.DEP.DETAIL
    RETURN
*-----------------------
FILTER.BY.DEP:
*-----------------------
***********************************************************************
* IF DEPOSITORY CODE IS GIVEN THEN OBTAIN THE SECURITY.POSITION FILE
* ID FROM FILTERING THE LIST
***********************************************************************

    NEW.RETURNED.LIST = ''    ;* EN_10002479 s
    LOOP
        REMOVE ID.SECURITY.POSITION FROM RETURNED.LIST SETTING MORE.IDS
    WHILE ID.SECURITY.POSITION:MORE.IDS
        IF DEP = FIELD(ID.SECURITY.POSITION,'.',3) THEN
            NEW.RETURNED.LIST<-1> = ID.SECURITY.POSITION
        END
    REPEAT
    RETURNED.LIST = NEW.RETURNED.LIST   ;* EN_10002479 e

    RETURN

READ.SECURITY.POSITION:
    SP.ID = ID.SECURITY.POSITION
    LOCK.RECORD = 0
    PROCESS.MAIN.SP = 0
    GOSUB READ.SEC.POSITION
    SECURITY.REC = SP.RECORD
    IF READ.ERROR NE '' THEN
        SECURITY.REC = ""
    END
    DEPO = SECURITY.REC<SC.SCP.DEPOSITORY>
    NOMINEE = PT:SECURITY.REC<SC.SCP.NOMINEE.CODE>
    SUB.ACCOUNT = SECURITY.REC<SC.SCP.SUB.ACCOUNT>          ;*GB0100224
    DEP.ACC = "" ; DEP.CUR = "" ; MDEP.ACC = ""
    R.CUST.SECURITY = '' ; YERR = ''
    CALL F.READ('F.CUSTOMER.SECURITY',DEPO,R.CUST.SECURITY,'',YERR)
    MDEP.ACC = R.CUST.SECURITY<SC.CSC.DEPOSITORY.ACC>
    IF YERR > "" THEN
        E = YERR ; GOSUB FATAL.ERR
    END
    IF MDEP.ACC THEN
        ACC.CCY = ""
*
        NO.OF.ACCTS = COUNT(MDEP.ACC,VM) + (MDEP.ACC # '')
        FOR P = 1 TO NO.OF.ACCTS
            R.ACCT = '' ; YERR1 = ''
            CALL F.READ('F.ACCOUNT',MDEP.ACC<1,P>,R.ACCT,'',YERR1)
            ACC.CCY = R.ACCT<AC.CURRENCY>
            IF NOT(YERR1) THEN
                IF ACC.CCY # R.NEW(SC.RRQ.SECURITY.CURR) THEN
                    DEP.ACC = ""
                END ELSE
                    DEP.ACC = MDEP.ACC<1,P> ; P = NO.OF.ACCTS
                END
            END     ;* CI_10006951 S/E
        NEXT P
    END
*
    IF DEP.ACC = '' THEN
        ETEXT = ''
        IN.CCY = R.NEW(SC.RRQ.SECURITY.CURR) ; IN.ACCT = '' ; OUT.COMP = '' ; OUT.ACC.NO = '' ; RETURN.CODE = ''
        K.CUST.CCY = DEPO:IN.CCY:1
        R.CUSTOMER.CCY.ACCT = '' ; YERR2 = ''
        CALL F.READ('F.CUSTOMER.CCY.ACCT',K.CUST.CCY,R.CUSTOMER.CCY.ACCT,'',YERR2)
        OUT.ACC.NO = R.CUSTOMER.CCY.ACCT<1>
        OUT.ACC.NO = OUT.ACC.NO<1>
        IF NOT(ETEXT) THEN
            DEP.ACC = OUT.ACC.NO
        END ELSE
            ETEXT = '' ; DEP.ACC = ''
        END
    END
*
    IF DEP.ACC = '' THEN
        IN.CCY = R.NEW(SC.RRQ.SECURITY.CURR) ; IN.ACCT = '' ; OUT.COMP = '' ; OUT.ACC.NO = '' ; RETURN.CODE = ''
        CALL GET.NOSTRO(IN.CCY,'SC',IN.ACCT,'','',OUT.COMP,OUT.ACC.NO,'','',RETURN.CODE,'')
        BEGIN CASE
        CASE RETURN.CODE = 0
            DEP.ACC = OUT.ACC.NO
        CASE 1
            IF RETURN.CODE = -1 THEN
                E ='SC.RTN.NO.DEFAULT.AC.1':FM:DEPO
            END ELSE
                E = ETEXT
            END
            GOSUB FATAL.ERR
        END CASE
    END
    R.ACCT = '' ; YERR1 = ''
    CALL F.READ('F.ACCOUNT',DEP.ACC,R.ACCT,'',YERR1)
    DEP.CUR = R.ACCT<AC.CURRENCY>
    IF YERR1 > "" THEN
        E = YERR1 ; GOSUB FATAL.ERR
    END
    BANK.MAN = ''
    IF SECURITY.REC<SC.SCP.NOMINEE.CODE> THEN
        R.NOMINEE.CODE = '' ; YERR2 = ''
        CALL F.READ('F.NOMINEE.CODE',SECURITY.REC<SC.SCP.NOMINEE.CODE>,R.NOMINEE.CODE,'',YERR2)
        BANK.MAN = R.NOMINEE.CODE<SC.NOM.BANK.SUPERVISED>
        IF YERR2 THEN
            BANK.MAN = "Y"
        END
    END ELSE
        BANK.MAN = 'Y'
    END
    REDEMPTION.BAL = ""
    RETURN
*************************************************************
* WRITE REDEMPTION.CUS RECORD USING REDEMPTION.ID
*************************************************************
*-----------------------
WRITE.REDEMPTION.BAL:
*-----------------------
    REDEMPTION.ID = SEC:PT:DEPO:PT:RTYPE:PT:EXT.DATE:PT:SEC.ACC:NOMINEE
    REDEMPTION.ID := '.':SUB.ACCOUNT    ;*GB0100224
*-----------------------
WRITE.DEP.DETAIL:
*-----------------------
    CALL F.WRITE('F.REDEMPTION.CUS$NAU',REDEMPTION.ID,REDEMPTION.BAL)
***********************************************************************
* CALL TO UPDATE CONCAT FILE TO RELATE THE DETAIL RECORD BACK TO REQUEST
***********************************************************************
    YID = ID.NEW:"$NAU"
    YFIELD = REDEMPTION.ID
    CALL CONCAT.FILE.UPDATE("F.BAL.CON.REQUEST",YID,YFIELD,"I","AR")
    RETURN
***********************************************************************
* SET UP BALANCES RECORD READY TO WRITE TO F.REDEMPTION.BAL$NAU
***********************************************************************
*-----------------------
SETUP.REDEMPTION.BAL:
*-----------------------

    SEC.ACC = SECURITY.REC<SC.SCP.SECURITY.ACCOUNT>
*
    PROCESS.POSITION = ''     ;* Set if position to be processed
    DEALER.BOOK = ''
    R.SAM = '' ; YERR3 = ''
    CALL F.READ('F.SEC.ACC.MASTER',SEC.ACC,R.SAM,'',YERR3)
    DEALER.BOOK = R.SAM<SC.SAM.DEALER.BOOK>
    IF R.SC.STD.BOND.RED<SC.SBR.DEALER.BOOK> = 'Y' THEN
        IF DEALER.BOOK THEN
            PROCESS.POSITION = 1
        END
    END ELSE
        PROCESS.POSITION = 1
    END
*
    IF PROCESS.POSITION THEN
        GOSUB CUST.NO
        REDEMPTION.BAL<SC.BAL.CUSTOMER> = CUST
        
        customerKey = DEPO
        exists = ''
        CALL CustomerService.checkExists(customerKey, exists) 
        IF NOT(exists<Exists.valid>) THEN
           E = 'EB-CU.NOT.ON.FILE'
           GOSUB FATAL.ERR
        END
        
        REDEMPTION.BAL<SC.BAL.DEPOSITORY> = DEPO
        REDEMPTION.BAL<SC.BAL.ACC.NO> = ""
        REDEMPTION.BAL<SC.BAL.ACCOUNT.CURR> = ""
        REF.CCY = '' ; R.SAM = '' ; YERR5 = ''
        CALL F.READ('F.SEC.ACC.MASTER',SEC.ACC,R.SAM,'',YERR5)
        REF.CCY = R.SAM<SC.SAM.REFERENCE.CURRENCY>
        IF YERR5 THEN
            E = YERR5 ; GOSUB FATAL.ERR
        END
        REDEMPTION.BAL<SC.BAL.REFERENCE.CUR> = REF.CCY
        REDEMPTION.BAL<SC.BAL.REF.BASE.RATE> = ""
        REDEMPTION.BAL<SC.BAL.REDEM.BASE.RATE> = ""
        REDEMPTION.BAL<SC.BAL.NOMINAL.BAL> = NOMINAL
        Z = 0
        REDEMPTION.BAL<SC.BAL.GROSS.AMT> = Z ; REDEMPTION.BAL<SC.BAL.FOREIGN.CHGES.AMT> = Z ; REDEMPTION.BAL<SC.BAL.NOMINAL.REDEEMED> = Z   ;* GB0100402 S/E   ; * CI_10012130 S/E
        REDEMPTION.BAL<SC.BAL.COMMISSION.AMT> = Z
        REDEMPTION.BAL<SC.BAL.NET.AMT> = Z ; REDEMPTION.BAL<SC.BAL.NET.AMT.ACC.CUR> = Z
        REDEMPTION.BAL<SC.BAL.COMMISSION.BCUR> = Z ; REDEMPTION.BAL<SC.BAL.NET.AMT.BCUR> = Z
        REDEMPTION.BAL<SC.BAL.FOREIGN.CHGES.BCUR> = Z
        REDEMPTION.BAL<SC.BAL.ACC.RED.RATE> = ""
        REDEMPTION.BAL<SC.BAL.NET.AMT> = REDEMPTION.BAL<SC.BAL.GROSS.AMT> - REDEMPTION.BAL<SC.BAL.FOREIGN.CHGES.AMT> + REDEMPTION.BAL<SC.BAL.COMMISSION.AMT>    ;* GB0100402 E
        REDEMPTION.BAL<SC.BAL.RECORD.STATUS> = "INAU" ; REDEMPTION.BAL<SC.BAL.INPUTTER> = TEXT
        TIME.STAMP = TIMEDATE()
        REDEMPTION.BAL<SC.BAL.DATE.TIME> = R.DATES(1)[3,6]:TIME.STAMP[1,2]:TIME.STAMP[4,2]
        REDEMPTION.BAL<SC.BAL.AUTHORISER> = ""
        REDEMPTION.BAL<SC.BAL.CURR.NO> = "1"

        REDEMPTION.BAL<SC.BAL.CO.CODE> = ID.COMPANY
        REDEMPTION.BAL<SC.BAL.DEPT.CODE> = R.USER<EB.USE.DEPARTMENT.CODE>

        REDEMPTION.BAL<SC.BAL.SECURITY.ACC> = SEC.ACC
        REDEMPTION.BAL<SC.BAL.REQUEST.DEPOSITORY> = DEP
        PERCENTAGE = '' ; R.PRICE.TYPE = '' ; YERR6 = ''
        CALL F.READ('F.PRICE.TYPE',PRICE.TYPE,R.PRICE.TYPE,'',YERR6)
        PERCENTAGE = R.PRICE.TYPE<SC.PRT.PERCENTAGE>
        IF YERR6 > "" THEN
            E = YERR6 ; GOSUB FATAL.ERR
        END
        IF PERCENTAGE[1,1] = 'Y' THEN
            MULT.FACTOR = 100
        END ELSE
            MULT.FACTOR = 1
        END
        REDEMPTION.BAL<SC.BAL.AVERAGE.PRICE> = (SECURITY.REC<SC.SCP.COST.INVST.SEC.CCY> / NOMINAL) * MULT.FACTOR
        REDEMPTION.BAL<SC.BAL.REFERENCE.NO> = ""
        REDEMPTION.BAL<SC.BAL.STATEMENT.NOS> = ""
        REDEMPTION.BAL<SC.BAL.OVERRIDE> = ""
*
        YY = 1
        IF YCOUNT = 0 THEN
            YCOUNT = YCOUNT + 1 ; R.NEW(SC.RRQ.NO.CREATED)<1,YCOUNT> = 1
            R.NEW(SC.RRQ.DEP.NO)<1,YCOUNT> = DEPO
        END ELSE
            LOOP UNTIL YY > YCOUNT
                IF R.NEW(SC.RRQ.DEP.NO)<1,YY> = DEPO THEN
                   XX = YY ; YY = YCOUNT + 1
                END ELSE
                    YY = YY + 1 ; XX = YY
                END
            REPEAT
            IF R.NEW(SC.RRQ.DEP.NO)<1,XX> = "" THEN
                R.NEW(SC.RRQ.NO.CREATED)<1,XX> = 1
                R.NEW(SC.RRQ.DEP.NO)<1,XX> = DEPO
                YCOUNT = YCOUNT + 1
            END ELSE
                R.NEW(SC.RRQ.NO.CREATED)<1,XX> = R.NEW(SC.RRQ.NO.CREATED)<1,XX> + 1
            END
        END
*
    END
    RETURN
*
*=====================
    READ.TRANS$HIS:
*=====================
*
* OBTAIN SECURITY.TRANS (HIST) ID FROM THE FOLLOWING CONCAT FILE
* ID FOR CONCAT FILE WILL BE SAME ID AS FOR SECURITY.POSITION FILE
*
    READ.ERROR = ''
    CONCAT.IDS = ''
    CALL SC.READ.TRN.CON.DATE(ID.SECURITY.POSITION,CONCAT.IDS,READ.ERROR)
*
* READ ALL TRANSACTIONS FROM HIST FILE AND OBTAIN THE NET
* NOMINAL VALUE TOTAL FOR TRANSACTIONS PRIOR TO AND INCLUDING
* TRADE DATE
* AND ADD THIS FIGURE TO THE CLOSING NOMINAL BALANCE WHICH IS
* OBTAINED FROM THE SECURITY.POSITION FILE
*
    ZZ = COUNT(CONCAT.IDS,FM)+1
    NOMINAL = SECURITY.REC<SC.SCP.CLOSING.BAL.NO.NOM>
    DEPO = SECURITY.REC<SC.SCP.DEPOSITORY>
*
    IF CONCAT.IDS = "" THEN
        RETURN
    END
*
    IF NOT(DEPO) THEN
        RETURN
    END
*
    LOOP  ;* EN_10002471 s
        REMOVE HIST.ID FROM CONCAT.IDS SETTING MORE.HIST
    WHILE HIST.ID:MORE.HIST   ;* EN_10002471 e
        DOT.POS = COUNT(HIST.ID,'.')
        K.HIST = FIELD(HIST.ID,'.',DOT.POS,2)
        READ TRANS.REC FROM F.SECURITY.TRANS,K.HIST ELSE
            E = 'RECORD & NOT FOUND ON FILE & ':FM:K.HIST:VM:'F.SECURITY.TRANS'
            TRANS.REC = ''
        END
        IF TRANS.REC<SC.SCT.DATE.UPDATED> = '' THEN
*********************************
* IGNORE SECURITY TRANSACTIONS
* WHICH HAVE BEEN REVERSED .
*********************************
            IF TRANS.REC<SC.SCT.REVERSAL.DATE> THEN
                CONTINUE
            END
*****************************************
* OBTAIN TRANSACTION TYPE DR/CR CODES
*****************************************
            TRANS.KEY = '' ; CR.CODE = '' ; DR.CODE = '' ; R.TRA.CODE = '' ; YERR7 = ''
            CALL F.READ('F.SC.TRA.CODE',TRANS.REC<SC.SCT.TRANS.TYPE>,R.TRA.CODE,'',YERR7)
            TRANS.KEY = R.TRA.CODE<SC.TRN.SECURITY.DR.CODE>
            IF YERR7 THEN
                E = YERR7 ; GOSUB FATAL.ERR
            END
            R.TRANS.TYPE = '' ; YERR8 = ''
            CALL F.READ('F.SC.TRANS.TYPE',TRANS.KEY,R.TRANS.TYPE,'',YERR8)
            DR.CODE = R.TRANS.TYPE<SC.TRN.SECURITY.DR.CODE>
            CR.CODE = R.TRANS.TYPE<SC.TRN.SECURITY.CR.CODE>
            IF YERR8 THEN
                E = YERR8 ; GOSUB FATAL.ERR
            END
            IF TRANS.REC<SC.SCT.TRANS.TYPE> = DR.CODE THEN
                NOMINAL = NOMINAL+TRANS.REC<SC.SCT.NO.NOMINAL.TOTAL>
            END
            IF TRANS.REC<SC.SCT.TRANS.TYPE> = CR.CODE THEN
                NOMINAL = NOMINAL-TRANS.REC<SC.SCT.NO.NOMINAL.TOTAL>
            END

        END
    REPEAT          ;* EN_10002471
    RETURN
*
*****************************************
* OBTAIN CUSTOMER NO VIA SECURITIES A/C
*****************************************
*-----------------------
CUST.NO:
*-----------------------
    CUST = FIELD(SEC.ACC,'-',1)
    customerKey = CUST
    exists = ''
    CALL CustomerService.checkExists(customerKey, exists) 
    IF NOT(exists<Exists.valid>) THEN
       E = 'EB-CU.NOT.ON.FILE'
       GOSUB FATAL.ERR
    END

    RETURN

*---------------------
CALC.EXCHRATE:
*---------------------
    E = "" ; ETEXT = "" ; RET.CODE = ""
    Y2 = '' ; Y3 = '' ; Y4 = REDEMPTION.BAL<SC.BAL.REDEM.BASE.RATE> ; Y5 = '' ; Y6 = ''
    IF CCY1 = '' OR CCY2 = '' THEN
        ETEXT = 'BUY OR SELL CURRENCY MISSING'
    END ELSE
        CALL EXCHRATE(CCY.MKT,CCY1,Y1,CCY2,Y2,Y3,Y4,Y5,Y6,RET.CODE)
    END
    IF ETEXT > "" THEN
        E = ETEXT
    END
    IF RET.CODE<2> > "" THEN
        E ="SC.RTN.RATE.OUT.TOL.BY.6":FM:RET.CODE<2>
    END
    RETURN

*=======================================================================*
* SUBROUTINE - WRITE.EXCEPTION.LOG - SETS UP 'STANDARD' EXCEPTION
*                                    LOG FILE ARRAY AND WRITES RECORD
*=======================================================================*
*--------------------
WRITE.EXCEPTION.LOG:
*--------------------
    TYPE = 'S'
    APP = 'SC'
    ROUTINE = ''
    MODULE = 'SC.EOD.RERUN'
    CODE = '120'
    VALUE = ''
    CURR.NUMBER = V-7
    FNAME = 'F.REDEMPTION.DET'
    FKEY = ID.NEW
    DEPT = R.USER<EB.USE.DEPARTMENT.CODE>
    MESS = E
    CALL EXCEPTION.LOG(TYPE,APP,ROUTINE,MODULE,CODE,VALUE,FNAME,FKEY,CURR.NUMBER,MESS,DEPT)
    RETURN

********************
READ.SEC.POSITION:
********************

    REV1 = ''
    REV2 = ''
    REV3 = ''
    REV4 = ''
    READ.ERROR = ''
    SP.RECORD = ''
    SP.RECORD.ORG = ''

    CALL SC.READ.POSITION(SP.ID,LOCK.RECORD,PROCESS.MAIN.SP,REV1,REV2,SP.RECORD,SP.RECORD.ORG,READ.ERROR,REV3,REV4)
    RETURN
*------------
INITIALISE:
*------------
    EXT.DATE = ""   ;REM TEMPORARY FOR TESTING
    R.BAL = "F.REDEMPTION.CUS$NAU"
    REDEMPTION.REQ = "F.REDEMPTION.DET"
    ACC.NO = "" ; YCOUNT = 0
    CUR = "" ; ECUR = "" ; RATE = ""
    TRANS.REC = ""
    YFILENAME = "F.REDEMPTION.CUS$NAU"
    FN.SECURITY.POSITION = "F.SECURITY.POSITION"  ;* EN_10002479
    F.SECURITY.POSITION = ""
    CALL OPF(FN.SECURITY.POSITION,F.SECURITY.POSITION)      ;* EN_10002479
    F.REDEMPTION.REQ = ""
    CALL OPF(REDEMPTION.REQ,F.REDEMPTION.REQ)
    F.REDEMPTION.BAL = ""
    CALL OPF(R.BAL,F.REDEMPTION.BAL)
    F.SECURITY.MASTER = ''
    F.SUB.ASSET.TYPE = ''
    CALL OPF('F.SECURITY.MASTER',F.SECURITY.MASTER)
    CALL OPF('F.SUB.ASSET.TYPE',F.SUB.ASSET.TYPE)
    PT = "."
    CFILE = "F.POS.CON.SEC"
    CFILE3 = "F.TRN.CON.DATE"
    F.CONCAT4 = "" ; CALL OPF(CFILE3,F.CONCAT4)
    HIST.TRANS = "F.SECURITY.TRANS"
    F.SECURITY.TRANS = ""
    CALL OPF(HIST.TRANS,F.SECURITY.TRANS)
*
    FN.SC.PARAMETER = 'F.SC.PARAMETER'
    F.SC.PARAMETER = ''
    CALL OPF(FN.SC.PARAMETER,F.SC.PARAMETER)

    ER = ''
    CALL EB.READ.PARAMETER(FN.SC.PARAMETER,'N','',R.SC.PARAMETER,'',F.SC.PARAMETER,ER)    ;* EN_10002471
    IF ER NE '' THEN          ;* EN_10002471
        RETURN
    END
*
    FN.SC.STD.BOND.RED = 'F.SC.STD.BOND.RED'
    F.SC.STD.BOND.RED = ''
    CALL OPF(FN.SC.STD.BOND.RED,F.SC.STD.BOND.RED)


    CALL EB.READ.PARAMETER(FN.SC.STD.BOND.RED,'N','',R.SC.STD.BOND.RED,'',F.SC.STD.BOND.RED,'')     ;* EN_10002471
*
    CCY.MKT = R.SC.PARAMETER<SC.PARAM.DEFAULT.CCY.MARKET>

    ID.REQ = ID.NEW
    Y = INDEX(ID.REQ,".",1)
    SEC = ID.REQ[1,Y-1]
    RED.REQ = ID.REQ[Y+1,99]
    Y = INDEX(RED.REQ,".",1)
    DEP = RED.REQ[1,Y-1]
    RED.REQ = RED.REQ[Y+1,99]
    Y = INDEX(RED.REQ,".",1)
    RTYPE = RED.REQ[1,Y-1]
    EXT.DATE = RED.REQ[Y+1,99]
*
    READ R.SECURITY.MASTER FROM F.SECURITY.MASTER, SEC ELSE
        E ="SC.RTN.STOCK.DOES.NOT.EXIST.ON.SECURITY.MASTER.FILE":@FM:SEC
        GOSUB FATAL.ERR
    END
*
    RETURN

*-----------------------
FATAL.ERR:
*-----------------------
    TEXT = E
    IF RUNNING.UNDER.BATCH THEN
        BATCH.DETAILS<2> = '3'
        BATCH.DETAILS<3> = TEXT
    END
    CALL FATAL.ERROR('SC.EXT.BR.BAL')
END

