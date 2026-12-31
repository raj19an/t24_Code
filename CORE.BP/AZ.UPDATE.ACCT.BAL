*-----------------------------------------------------------------------------
* <Rating>-238</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AZ.UPDATE.ACCT.BAL(ACCT.ID,SUB.ACC,TR.AMOUNT,TR.DATE,UPDATE.FLAG,TYPE.OF.SCH)

* This is common routine to update the AZ. ACCT.BAL file.

**********************************************************************
* ACCT.ID - Az account master id or Normal account id
* SUB.ACC - This will have value only from AZ.SUB.CREATE routine
* UPDATE.FLAG - ADD OR REV OR HIST OR PURGE    ;*EN_10003299 - S/E
* TR.AMOUNT = PRINCIPAL:FM:INTEREST:FM:CHARGE:VM:CHG.LIQ.ACCT
*
* Note :
*          Third value of TR.AMOUNT is a multivalue. It holds the charge liqudation account
*
**********************************************************************
* Modification History *
*-----------------------
*
* 07/06/04 - EN_100002294
*            New routine created.
*
* 15/09/04 - BG_100007180 / BG_100007171
*            Assign the APP key in MYPRD variable for reading the record
*            throw EB.READ.PARAMETER
*
* 27/10/04 - CI_10024253
*            Add HIST process. Move the record to history file and delete from AZ.ACCT.BAL
*
* 04/11/04 - BG_10007571
*            AZ.ACCT.BAL not updated properly.
*
* 11/02/05 - BG_100008058
*            AZ.ACCT.BAL is not updated properly when made a Backdated rate change
*
* 18/02/05 - BG_100008118
*            Initialise the Y.CHARGE variable
*
* 28/03/05 - CI_10028585
*            Zero '0' value updated in field
*            If value found in variables then update the fields
*
* 02/05/05 - EN_10002493
*            Introducing two new associate sub value fields (CHARGE.AMOUNT and CHG.LIQ.ACCT)
*            in DATE multivaue set. The incoming argument of TR.AMOUNT having the charge
*            Liqudation account number with charge amount in the Third value(FM)
*
* 03/08/05 - CI_10032277
*            Bug fixes for deposit issues
*            Update the Principal and Interest amount for deposit contract (Both Master and Sub accounts)
*            Introduce the type of schedule 'B'. This has updated the TYPE.B and sub account no
*            field for MAIN ACCOUNT
*
**********************************************************************
* Note :- CI_10032277
*         Update the TYPE.B and sub account field only while create a sub AZ contract. AZ should not
*         update the CONSOL.BAL field while create a new AZ SUB ACCOUNT thru cob or online.
*         The consol bal updated only when made a Part redumption or Preclosure or on Maturity.
*         (sum of PRINCIPAL and INTEREST amounts)
*
* 08/08/05 - EN_10002616
*            Introduce TYPE.OF.SCH as 'INT.ADJ' to indicate that INT.ADJ.AMT field
*            of AZ.ACCT.BAL has to be updated. Incoming TR.AMOUNT contains the
*            adjustment amount & the marker separated by '*'.
*            If the Marker is 'S', then just update '*S' in INT.ADJ.AMT field.
*            If the Marker is 'A' , then reset the value of field INT.ADJ.AMT.
*            If Marker is not present, then update INT.ADJ.AMT field with the
*            incoming TR.AMOUNT.
*
* 15/04/06 - EN_10002905
*            Remove the SELECT on AZ.ACCT.BAL.HIST file, form the id of the AZ.ACCT.BAL.HIST record
*            by AZ.ACCT.BAL>CURR.HIST.NO.
*
* 10/10/06 - CI_10044703
*            When AZ OFS is run as a service then RUNNING.UNDER.BATCH is set to '1' in online.
*            So RUNNING.UNDER.BATCH is replaced with SPF operation mode.
*
* 23/04/07 - EN_10003299
*            New fields PEN.DATE, PEN.CHG.CODE and PEN.CHG.AMT are introduced to AZ.ACCT.BAL to hold
*            penalty related information for AZ deposits. Insertion and removal of penalty details to
*            these fields are done here. AZ.ACCT.BAL.HIST will be updated after charge entries are raised
*            and during closing of contracts.
*            SAR Ref: SAR-2005-02-10-0002
*
* 17/05/07 - Charge amounts are added up for a same charge code on a same date
*
* 13/06/07 - CI_10049734
*            When Principal field is inserted prior to charge details, CHG.AMT and CHG.LIQ.ACCT are not
*            inserted with null thus stored under wrong date.
*
* 14/06/09 - EN_10004148
*            Introducing new assoicate sub value field which hold the charge code with in charge amount and
*            charge liqudation account on a particular date.
*            Sar.Ref:SAR-2009-02-13-0001
*
* 01/07/09 - BG_100024343
*            Update the CHG.CODE in correct place in AZ.ACCT.BAL.
**********************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.AZ.ACCOUNT
    $INSERT I_AZ.ACCOUNT.COMMON
    $INSERT I_F.AZ.ACCT.BAL
    $INSERT I_F.AZ.ACCT.BAL.HIST
    $INSERT I_F.AZ.PRODUCT.PARAMETER
    $INSERT I_F.SPF ;* CI_10044703 -S/E

    GOSUB INITIALISE
    GOSUB OPEN.FILES
    GOSUB READ.PARA
    IF UPDATE.FLAG EQ 'HIST' OR UPDATE.FLAG EQ 'PURGE' THEN ;* CI_100024253 - S   ;*EN_10003299 - S
*AZ.ACCT.BAL.HIST would be updated during charging penalty also. So, when UPDATE.FLAG is HIST, the
*record is written to AZ.ACCT.BAL.HIST and charge entries are raised. If it is PURGE, then the record
*is deleted from live file after updating AZ.ACCT.BAL.HIST.
        GOSUB UPDATE.HIST.PROCESS
    END ELSE        ;* CI_100024253 - E
        GOSUB PROCESS.PARA
    END   ;* CI_100024253 - S/E
    RETURN

*
**********************************************************************
INITIALISE:
*----------
    R.AZ.ACCT.BAL = ''        ;*EN_10003299 - S/E
    TELLER.PRECLOSE.MAIN = 0
    DEL.SUB.ACC = UPDATE.FLAG<2>        ;* CI_10032277 - S
    UPDATE.FLAG = UPDATE.FLAG<1>        ;* CI_10032277 - E
    Y.PRINCIPAL = ''
    Y.INTEREST  = ''
    Y.PROP.AMT  = ''
    Y.TYPE.A = ''
    Y.TYPE.N = ''
    Y.CHARGE = ''   ;* BG_100008118 - S/E
    Y.CHG.LIQ.ACCT = ''       ;* EN_10002493 - S/E
    Y.CHG.CODE = '' ;*EN_10004148 S/E
    INT.ADJ.AMT =''; INT.ADJ.MKR = ''   ;* EN_10002616 S/E
    BEGIN CASE
    CASE TYPE.OF.SCH = 'CC' OR TYPE.OF.SCH = 'RP' OR TYPE.OF.SCH = 'NWRP'
        Y.PRINCIPAL = TR.AMOUNT
    CASE TYPE.OF.SCH = 'CI' OR TYPE.OF.SCH = 'NWCI'
        IF TR.AMOUNT > 0 THEN ;*COULD BE CATEG.ENTRY OR CAP.ENTRY WHICH CAN BE -VE
            Y.INTEREST = TR.AMOUNT
        END
    CASE TYPE.OF.SCH = 'NWSDCC'
        Y.PRINCIPAL = TR.AMOUNT
    CASE TYPE.OF.SCH = 'NWSDCI'
        IF TR.AMOUNT > 0 THEN ;*COULD BE CATEG.ENTRY OR CAP.ENTRY WHICH CAN BE -VE
            Y.INTEREST = TR.AMOUNT
        END
    CASE TYPE.OF.SCH = 'C'
        Y.CHARGE = TR.AMOUNT<1,1>       ;* EN_10002493 - S ;* Charge amount
        Y.CHG.LIQ.ACCT = TR.AMOUNT<1,2> ;* EN_10002493 - E ;* Charge liqudation account
        Y.CHG.CODE = TR.AMOUNT<1,3>     ;*EN_10004148  S/E ;* Charge code
    CASE TYPE.OF.SCH = 'A'
        Y.TYPE.A = TR.AMOUNT
    CASE TYPE.OF.SCH = 'N'
        Y.TYPE.N = TR.AMOUNT
    CASE TYPE.OF.SCH = 'B'    ;* CI_10032277 - S
        Y.PRINCIPAL = TR.AMOUNT         ;* CI_10032277 - E
* EN_10002616 S
    CASE TYPE.OF.SCH = 'INT.ADJ'
        INT.ADJ.AMT = FIELD(TR.AMOUNT,'*',1)
        INT.ADJ.MKR = FIELD(TR.AMOUNT,'*',2)
* EN_10002616 E

    CASE TYPE.OF.SCH = 'PENAL'          ;*EN_10003299 - S
*For updating Penal info, TR.AMOUNT<1> holds the Penalty amount and TR.AMOUNT<2> holds the Charge code.
        PEN.AMT = TR.AMOUNT<1>
        PEN.CHG.CODE = TR.AMOUNT<2>     ;*EN_10003299 - E

    CASE 1
        Y.PRINCIPAL = TR.AMOUNT<1>
        Y.INTEREST = TR.AMOUNT<2>
        Y.CHARGE = TR.AMOUNT<3,1>       ;* EN_10002493 - S ;* Charge amount
        Y.CHG.LIQ.ACCT = TR.AMOUNT<3,2> ;* EN_10002493 - E ;* Charge Liqudation account
        Y.CHG.CODE = TR.AMOUNT<3,3>     ;*EN_10004148  S/E ;* Charge code
    END CASE

    RETURN


OPEN.FILES:
*----------
    FN.AZ.ACCT.BAL = 'F.AZ.ACCT.BAL' ; FV.AZ.ACCT.BAL = ''
    CALL OPF(FN.AZ.ACCT.BAL,FV.AZ.ACCT.BAL)

    FN.AZ.ACCOUNT = 'F.AZ.ACCOUNT' ; FV.AZ.ACCOUNT = ''
    CALL OPF(FN.AZ.ACCOUNT,FV.AZ.ACCOUNT)

    FN.AZ.ACCT.NAU = 'F.AZ.ACCOUNT$NAU' ; FV.AZ.ACCT.NAU = ''
    CALL OPF(FN.AZ.ACCT.NAU,FV.AZ.ACCT.NAU)

    FN.ACCOUNT = 'F.ACCOUNT' ; FV.ACCOUNT = ''
    CALL OPF(FN.ACCOUNT,FV.ACCOUNT)

    FN.AZ.ACT.BAL.HIST = 'F.AZ.ACCT.BAL.HIST' ; FV.AZ.ACT.BAL.HIST = ''
    CALL OPF(FN.AZ.ACT.BAL.HIST,FV.AZ.ACT.BAL.HIST)

    FN.AZ.PRODUCT.PARAMETER = 'F.AZ.PRODUCT.PARAMETER';FV.AZ.PRODUCT.PARAMETER = ''
    CALL OPF(FN.AZ.PRODUCT.PARAMETER,FV.AZ.PRODUCT.PARAMETER)

    RETURN

READ.PARA:
*---------
    CALL F.READ(FN.ACCOUNT,ACCT.ID,R.ACCOUNT,FV.ACCOUNT,AC.ERR)
    CALL F.READ(FN.AZ.ACCOUNT,ACCT.ID,R.AZ.ACCOUNT,FV.AZ.ACCOUNT,AZ.ERR)

    MYPRD = R.AZ.ACCOUNT<AZ.ALL.IN.ONE.PRODUCT>   ;* BG_100007171 - S/E
    CALL EB.READ.PARAMETER(FN.AZ.PRODUCT.PARAMETER,'N','',APP.REC,MYPRD,FV.AZ.PRODUCT.PARAMETER,APP.ERR)

    CALL F.READ(FN.AZ.ACCT.NAU,ACCT.ID,R.AZ.ACCT.NAU,FV.AZ.ACCT.NAU,AZ.NAU.ERR)
    IF R.AZ.ACCT.NAU AND APPLICATION <> 'AZ.ACCOUNT' THEN
        TELLER.PRECLOSE.MAIN = 1
    END

    TR.CCY = R.AZ.ACCOUNT<AZ.CURRENCY>
    PRINCIPAL = R.AZ.ACCOUNT<AZ.PRINCIPAL>

    RETURN

PROCESS.PARA:
*------------
    GOSUB READ.AZ.ACCT.BAL

    IF TYPE.OF.SCH EQ 'PENAL' THEN      ;*EN_10003299 - S
*TYPE.OF.SCH would be PENAL when it this rtn called to add/remove Penalty related info in ACCT.BAL
        BEGIN CASE
        CASE UPDATE.FLAG EQ 'ADD'
            GOSUB AZ.PENAL.INSERT

        CASE UPDATE.FLAG EQ 'REV' AND R.AZ.ACCT.BAL NE ''
            GOSUB AZ.PENAL.REMOVE

        END CASE

        RETURN
    END   ;*EN_10003299 - E

    IF UPDATE.FLAG = 'ADD' THEN
        GOSUB UPDATE.VALUES
    END ELSE
        GOSUB REVERSE.VALUES
    END

    IF DEL.SUB.ACC AND ( Y.PRINCIPAL = PRINCIPAL ) THEN
        CALL F.WRITE(FN.AZ.ACT.BAL.HIST,SUB.ACC,R.SUB.AZ.ACCT.BAL.REC)          ;*BG_100007571 S/E
        IF APP.REC<AZ.APP.LOAN.DEPOSIT> NE 'LOAN' THEN
            IF TELLER.PRECLOSE.MAIN OR AZ$PRECLOSE.MAIN THEN
                CALL F.WRITE(FN.AZ.ACT.BAL.HIST,MAS.ACC,R.AZ.MAST.ACCT.BAL.REC)
                CALL F.DELETE(FN.AZ.ACCT.BAL,MAS.ACC)
            END
        END ELSE
            CALL F.WRITE(FN.AZ.ACT.BAL.HIST,MAS.ACC,R.AZ.MAST.ACCT.BAL.REC)
            CALL F.DELETE(FN.AZ.ACCT.BAL,MAS.ACC)
        END
    END
    RETURN

UPDATE.VALUES:
*-------------

    IF R.AZ.ACCT.BAL THEN
        ACCT.BAL.DATES = R.AZ.ACCT.BAL<AZ.ACCT.DATE>
        LOCATE TR.DATE IN ACCT.BAL.DATES<1,1> BY 'AR' SETTING DTE.POS THEN      ;* Add the Balance with previous balance on Transaction Date
            GOSUB ADD.NEW.DATE.ACCT.BAL
        END ELSE    ;* Introudce new multivalue set for Transaction date
            GOSUB ADD.NEW.MV.IN.ACCT.BAL
        END

        IF TYPE.OF.SCH NE 'B' THEN
            R.AZ.ACCT.BAL<AZ.ACCT.CONSOL.BAL> += Y.PRINCIPAL+Y.INTEREST+Y.CHARGE          ;*BG_100007571 S/E
        END ELSE
            R.AZ.ACCT.BAL<AZ.ACCT.CONSOL.BAL> += Y.INTEREST+Y.CHARGE
        END

    END ELSE
        R.AZ.ACCT.BAL<AZ.ACCT.CURRENCY> = TR.CCY
        R.AZ.ACCT.BAL<AZ.ACCT.DATE> = TR.DATE
        IF TYPE.OF.SCH NE 'B' THEN      ;* CI_10032277 - S/E
            R.AZ.ACCT.BAL<AZ.ACCT.CURRENCY> = TR.CCY
            R.AZ.ACCT.BAL<AZ.ACCT.PRINCIPAL> = Y.PRINCIPAL
            R.AZ.ACCT.BAL<AZ.ACCT.INTEREST> = Y.INTEREST
            R.AZ.ACCT.BAL<AZ.ACCT.CHARGES> = Y.CHARGE
            R.AZ.ACCT.BAL<AZ.ACCT.TYPE.A> = Y.TYPE.A
            R.AZ.ACCT.BAL<AZ.ACCT.TYPE.N> = Y.TYPE.N
            IF INT.ADJ.MKR ='S' THEN
                R.AZ.ACCT.BAL<AZ.ACCT.INT.ADJ.AMT> = INT.ADJ.AMT:'*S'
            END ELSE
                R.AZ.ACCT.BAL<AZ.ACCT.INT.ADJ.AMT> = INT.ADJ.AMT
            END
        END ELSE    ;* CI_10032277 - S/E
            IF SUB.ACC THEN
                R.AZ.ACCT.BAL<AZ.ACCT.TYPE.B> = TR.AMOUNT
                R.AZ.ACCT.BAL<AZ.ACCT.SUB.ACCT> = SUB.ACC
            END
        END         ;* CI_10032277 - S/E
        IF Y.CHARGE AND Y.CHG.LIQ.ACCT THEN       ;* EN_10002493 - S
            R.AZ.ACCT.BAL<AZ.ACCT.CHG.AMOUNT> = Y.CHARGE
            R.AZ.ACCT.BAL<AZ.ACCT.CHG.LIQ.ACCT> = Y.CHG.LIQ.ACCT
            R.AZ.ACCT.BAL<AZ.ACCT.CHG.CODE> = Y.CHG.CODE    ;*EN_10004148 S/E
        END         ;* EN_10002493 - E
        IF TYPE.OF.SCH NE 'B' THEN      ;* CI_10032277 - S
            R.AZ.ACCT.BAL<AZ.ACCT.CONSOL.BAL> = Y.PRINCIPAL+Y.INTEREST+Y.CHARGE
        END ELSE
            R.AZ.ACCT.BAL<AZ.ACCT.CONSOL.BAL> = Y.INTEREST+Y.CHARGE
        END         ;* CI_10032277 - E
    END
    GOSUB WRITE.AZ.ACCT.BAL

    RETURN

ADD.NEW.DATE.ACCT.BAL:
    R.AZ.ACCT.BAL<AZ.ACCT.DATE,DTE.POS> = TR.DATE
    IF TYPE.OF.SCH NE 'B' THEN          ;* CI_10032277 - S/E
        IF Y.PRINCIPAL THEN   ;* CI_10028585 - S
            R.AZ.ACCT.BAL<AZ.ACCT.PRINCIPAL,DTE.POS> += Y.PRINCIPAL
        END
        IF Y.INTEREST THEN
            R.AZ.ACCT.BAL<AZ.ACCT.INTEREST,DTE.POS> += Y.INTEREST
        END
        IF Y.CHARGE THEN
            R.AZ.ACCT.BAL<AZ.ACCT.CHARGES,DTE.POS> += Y.CHARGE
        END
        IF Y.TYPE.A THEN
            R.AZ.ACCT.BAL<AZ.ACCT.TYPE.A,DTE.POS> += Y.TYPE.A
        END
        IF Y.TYPE.N THEN
            R.AZ.ACCT.BAL<AZ.ACCT.TYPE.N,DTE.POS> += Y.TYPE.N
        END         ;* CI_10028585 - E
* EN_10002616 S
        IF INT.ADJ.AMT THEN
            BEGIN CASE
            CASE INT.ADJ.MKR ='S'
                R.AZ.ACCT.BAL<AZ.ACCT.INT.ADJ.AMT,DTE.POS> := '*S'
            CASE INT.ADJ.MKR ='A'
                ADJ.AMT = FIELD(R.AZ.ACCT.BAL<AZ.ACCT.INT.ADJ.AMT,DTE.POS>,'*',1)
                R.AZ.ACCT.BAL<AZ.ACCT.INT.ADJ.AMT,DTE.POS> = ADJ.AMT + INT.ADJ.AMT
            CASE 1
                R.AZ.ACCT.BAL<AZ.ACCT.INT.ADJ.AMT,DTE.POS> += INT.ADJ.AMT
            END CASE
        END
* EN_10002616 E
    END ELSE        ;* CI_10032277 - S/E
        IF SUB.ACC THEN
            R.AZ.ACCT.BAL<AZ.ACCT.TYPE.B,DTE.POS, -1> = Y.PRINCIPAL
            R.AZ.ACCT.BAL<AZ.ACCT.SUB.ACCT,DTE.POS, -1> = SUB.ACC
        END
    END   ;* CI_10032277 - S/E
    IF Y.CHARGE AND Y.CHG.LIQ.ACCT THEN ;* EN_10002493 - S
* If charge liqudation and amount is found then update the values into the record
*EN_10004148 - S
        CHG.ACCT.CODE.FOUND = 1
        CH.POS = ''
*If new charge code & charge liquidation account are same as of exisitng ones in AZ.ACCT.BAL
*then add charge amount to existing charge amount if not amend all the details.
        FOR I = 1 TO DCOUNT(R.AZ.ACCT.BAL<AZ.ACCT.CHG.CODE,DTE.POS>,@SM)
            IF Y.CHG.CODE EQ R.AZ.ACCT.BAL<AZ.ACCT.CHG.CODE,DTE.POS,I> AND Y.CHG.LIQ.ACCT EQ R.AZ.ACCT.BAL<AZ.ACCT.CHG.LIQ.ACCT,DTE.POS,I> THEN
                R.AZ.ACCT.BAL<AZ.ACCT.CHG.AMOUNT,DTE.POS,I> += Y.CHARGE
                CHG.ACCT.CODE.FOUND = 0
                BREAK
            END
        NEXT I

        IF CHG.ACCT.CODE.FOUND THEN
            CH.POS = DCOUNT(R.AZ.ACCT.BAL<AZ.ACCT.CHG.AMOUNT,DTE.POS>,@SM) + 1
            R.AZ.ACCT.BAL<AZ.ACCT.CHG.AMOUNT,DTE.POS,CH.POS> = Y.CHARGE
            R.AZ.ACCT.BAL<AZ.ACCT.CHG.LIQ.ACCT,DTE.POS,CH.POS> = Y.CHG.LIQ.ACCT
            R.AZ.ACCT.BAL<AZ.ACCT.CHG.CODE,DTE.POS,CH.POS> = Y.CHG.CODE
        END
*EN_10004148 - E
    END   ;* EN_10002493 - E
    RETURN

ADD.NEW.MV.IN.ACCT.BAL:

    FOR FLD.CNT = AZ.ACCT.DATE TO AZ.ACCT.RESERVED1
        INS '' BEFORE R.AZ.ACCT.BAL<FLD.CNT,DTE.POS>
    NEXT FLD.CNT

    R.AZ.ACCT.BAL<AZ.ACCT.DATE,DTE.POS> = TR.DATE
    IF TYPE.OF.SCH NE 'B' THEN          ;* CI_10032277 - S/E
        R.AZ.ACCT.BAL<AZ.ACCT.PRINCIPAL,DTE.POS> = Y.PRINCIPAL
        R.AZ.ACCT.BAL<AZ.ACCT.INTEREST,DTE.POS> = Y.INTEREST
        R.AZ.ACCT.BAL<AZ.ACCT.CHARGES,DTE.POS> = Y.CHARGE
        R.AZ.ACCT.BAL<AZ.ACCT.TYPE.A,DTE.POS> = Y.TYPE.A
        R.AZ.ACCT.BAL<AZ.ACCT.TYPE.N,DTE.POS> = Y.TYPE.N
* EN_10002616 S
        IF INT.ADJ.MKR ='S' THEN
            R.AZ.ACCT.BAL<AZ.ACCT.INT.ADJ.AMT,DTE.POS> = INT.ADJ.AMT:'*S'
        END ELSE
            R.AZ.ACCT.BAL<AZ.ACCT.INT.ADJ.AMT,DTE.POS> = INT.ADJ.AMT
        END
* EN_10002616 E

    END ELSE        ;* CI_10032277 - S/E
        IF SUB.ACC THEN
            R.AZ.ACCT.BAL<AZ.ACCT.TYPE.B,DTE.POS> = Y.PRINCIPAL
            R.AZ.ACCT.BAL<AZ.ACCT.SUB.ACCT,DTE.POS> = SUB.ACC
        END
    END   ;* CI_10032277 - S/E
    IF Y.CHARGE AND Y.CHG.LIQ.ACCT THEN ;* EN_10002493 - S
* If charge liqudation and amount is found then update the values into the record
        R.AZ.ACCT.BAL<AZ.ACCT.CHG.AMOUNT,DTE.POS> = Y.CHARGE
        R.AZ.ACCT.BAL<AZ.ACCT.CHG.LIQ.ACCT,DTE.POS> = Y.CHG.LIQ.ACCT
        R.AZ.ACCT.BAL<AZ.ACCT.CHG.CODE,DTE.POS> = Y.CHG.CODE          ;*EN_10004148 S/E
    END   ;* EN_10002493 - E


    RETURN


REVERSE.VALUES:
*-------------
    GOSUB READ.AZ.ACCT.BAL
    LOCATE TR.DATE IN R.SUB.AZ.ACCT.BAL<AZ.ACCT.DATE,1> SETTING SCH.MV ELSE
        NULL
    END
    SUB.ACCS = RAISE(R.SUB.AZ.ACCT.BAL<AZ.ACCT.SUB.ACCT,SCH.MV>)
    B.AMTS = RAISE(R.SUB.AZ.ACCT.BAL<AZ.ACCT.TYPE.B,SCH.MV>)
    LOCATE ID.NEW IN SUB.ACCS<1> SETTING SCH.POS ELSE
        NULL
    END
    DEL SUB.ACCS<SCH.POS>
    DEL B.AMTS<SCH.POS>
    IF NOT(SUB.ACCS) THEN
        DEL R.SUB.AZ.ACCT.BAL<AZ.ACCT.TYPE.B,SCH.MV>
        DEL R.SUB.AZ.ACCT.BAL<AZ.ACCT.SUB.ACCT,SCH.MV>
    END ELSE
        R.SUB.AZ.ACCT.BAL<AZ.ACCT.SUB.ACCT,SCH.MV> = LOWER(SUB.ACCS)
        R.SUB.AZ.ACCT.BAL<AZ.ACCT.TYPE.B,SCH.MV> = LOWER(B.AMTS)
    END
    R.SUB.AZ.ACCT.BAL<AZ.ACCT.CONSOL.BAL> -= R.NEW(AZ.PRINCIPAL)

    GOSUB WRITE.AZ.ACCT.BAL

    RETURN

READ.AZ.ACCT.BAL:
*----------------

    CALL F.READ(FN.AZ.ACCT.BAL,ACCT.ID,R.AZ.ACCT.BAL,FV.AZ.ACCT.BAL,ACCT.ERR)

    RETURN

WRITE.AZ.ACCT.BAL:
*----------------
    IF NOT(R.AZ.ACCT.BAL<AZ.ACCT.CURR.HIST.NO>) THEN        ;*EN_10002905 S
        YCURR.HIST.NO = 0
        R.AZ.ACCT.BAL<AZ.ACCT.CURR.HIST.NO> = TODAY:'-':YCURR.HIST.NO ;*Update CURR.HIST.NO in AZ.ACCT.BAL...
    END   ;*EN_10002905 E
    CALL F.WRITE(FN.AZ.ACCT.BAL,ACCT.ID,R.AZ.ACCT.BAL)

    RETURN


* CI_100024253 - S
UPDATE.HIST.PROCESS:
*------------------
    GOSUB READ.AZ.ACCT.BAL
    IF NOT(R.AZ.ACCT.BAL) THEN
        RETURN      ;* EN_10002493 - S/E ;If record is not found
    END
    HIST.REC = R.AZ.ACCT.BAL
    HIST.ID.ALL = ''
    HIS.ERR = ''
    NO.HIS = ''
*EN_10003299 - S

    BEGIN CASE
    CASE R.SPF.SYSTEM<SPF.OP.MODE> EQ "O" AND R.NEW(AZ.RECORD.STATUS)[1,1] = 'R'
        HIST.REC<AZ.ACCT.HIST.NOTES> = 'CONTRACT REVERSED'

    CASE UPDATE.FLAG EQ 'PURGE'
*After updating AZ.ACCT.BAL.HIST, the live file is deleted.
        HIST.REC<AZ.ACCT.HIST.NOTES> = 'CONTRACT CLOSED'

    CASE UPDATE.FLAG EQ 'HIST'
*AZ.ACCT.BAL.HIST is updated and the record in the live file is updated with the CURR.HIST.NO
        HIST.REC<AZ.ACCT.HIST.NOTES> = 'CONTRACT CHARGED'

    END CASE

    CALL AZ.UPDATE.HIST.FILE(FN.AZ.ACT.BAL.HIST,ACCT.ID,HIST.REC,'AZ.ACCT.BAL',HIST.NO)   ;*EN_10002905 E

    BEGIN CASE
    CASE UPDATE.FLAG EQ 'PURGE'
        CALL F.DELETE(FN.AZ.ACCT.BAL,ACCT.ID)

    CASE UPDATE.FLAG EQ 'HIST'
        R.AZ.ACCT.BAL<AZ.ACCT.CURR.HIST.NO> = HIST.NO
        CALL F.WRITE(FN.AZ.ACCT.BAL,ACCT.ID,R.AZ.ACCT.BAL)

    END CASE
*EN_10003299 - E

    RETURN
* CI_100024253 - E

AZ.PENAL.INSERT:    *EN_10003299 - S
*--------------
*Penalty related information are added to the AZ.ACCT.BAL record.
    PEN.AMT = LOWER(PEN.AMT)
    PEN.CHG.CODE = LOWER(PEN.CHG.CODE)

*Penalty information are updated by PEN.DATE wise. If there are penalty info for an incoming date then
*append the new information. Otherwise, insert PEN.DATE, charge code and amount at appropriate place.
    IF R.AZ.ACCT.BAL THEN
        LOCATE TR.DATE IN R.AZ.ACCT.BAL<AZ.ACCT.PEN.DATE,1> BY 'AR' SETTING DT.POS THEN
            GOSUB ADD.PENAL.DETAILS
        END ELSE
            INS TR.DATE BEFORE R.AZ.ACCT.BAL<AZ.ACCT.PEN.DATE,DT.POS>
            INS PEN.CHG.CODE BEFORE R.AZ.ACCT.BAL<AZ.ACCT.PEN.CHG.CODE,DT.POS>
            INS PEN.AMT BEFORE R.AZ.ACCT.BAL<AZ.ACCT.PEN.CHG.AMT,DT.POS>
        END
    END ELSE
*If there is no ACCT.BAL record exists for this account, update the field CURRENCY also along with
*Penalty information.
        R.AZ.ACCT.BAL<AZ.ACCT.CURRENCY> = TR.CCY
        R.AZ.ACCT.BAL<AZ.ACCT.PEN.DATE,1> = TR.DATE
        R.AZ.ACCT.BAL<AZ.ACCT.PEN.CHG.CODE,1,1> = PEN.CHG.CODE
        R.AZ.ACCT.BAL<AZ.ACCT.PEN.CHG.AMT,1,1> = PEN.AMT
    END

    CALL F.WRITE(FN.AZ.ACCT.BAL,ACCT.ID,R.AZ.ACCT.BAL)

    RETURN

ADD.PENAL.DETAILS:
*----------------
*When a charge code is about to be inserted, it is checked for it's existence on the same date. If it is found,
*then it is not inserted but the charge amount is added up. It is inserted if it is not located.
    CHG.TOT = DCOUNT(PEN.CHG.CODE,SM)
    FOR CHG.CNT = 1 TO CHG.TOT
        CHG.CODE = PEN.CHG.CODE<1,1,CHG.CNT>
        CHG.AMT = PEN.AMT<1,1,CHG.CNT>
        LOCATE CHG.CODE IN R.AZ.ACCT.BAL<AZ.ACCT.PEN.CHG.CODE,DT.POS,1> SETTING CHG.POS THEN
            R.AZ.ACCT.BAL<AZ.ACCT.PEN.CHG.AMT,DT.POS,CHG.POS> += CHG.AMT
        END ELSE
            CHG.POS = DCOUNT(R.AZ.ACCT.BAL<AZ.ACCT.PEN.CHG.CODE,DT.POS>,SM) + 1
            R.AZ.ACCT.BAL<AZ.ACCT.PEN.CHG.CODE,DT.POS,CHG.POS> = CHG.CODE
            R.AZ.ACCT.BAL<AZ.ACCT.PEN.CHG.AMT,DT.POS,CHG.POS> = CHG.AMT
        END
    NEXT CHG.CNT

    RETURN

AZ.PENAL.REMOVE:
*--------------
*Penlaty information are removed once the corresponding entries are raised.
    BEGIN CASE
    CASE TR.DATE EQ 'ALL'
*During preclosure or Maturity of the deposit, penalty entries for all the dates are raised and
*all penalty information for this account are removed from AZ.ACCT.BAL record.

        R.AZ.ACCT.BAL<AZ.ACCT.PEN.DATE> = ''
        R.AZ.ACCT.BAL<AZ.ACCT.PEN.CHG.CODE> = ''
        R.AZ.ACCT.BAL<AZ.ACCT.PEN.CHG.AMT> = ''

    CASE OTHERWISE
*After penal entries raised for a date, the information pertaining to that date are removed.
        LOCATE TR.DATE IN R.AZ.ACCT.BAL<AZ.ACCT.PEN.DATE,1> SETTING DT.POS THEN
            DEL R.AZ.ACCT.BAL<AZ.ACCT.PEN.DATE,DT.POS>
            DEL R.AZ.ACCT.BAL<AZ.ACCT.PEN.CHG.CODE,DT.POS>
            DEL R.AZ.ACCT.BAL<AZ.ACCT.PEN.CHG.AMT,DT.POS>
        END

    END CASE

    BEGIN CASE
    CASE NOT(R.AZ.ACCT.BAL<AZ.ACCT.DATE>) AND NOT(R.AZ.ACCT.BAL<AZ.ACCT.PEN.DATE>)
*If all the penalty info are removed and there is no other details in the record, the record itself is deleted as well.
        CALL F.DELETE(FN.AZ.ACCT.BAL,ACCT.ID)

    CASE OTHERWISE
*After removing the penalty info for a date, the record is written back to file.
        CALL F.WRITE(FN.AZ.ACCT.BAL,ACCT.ID,R.AZ.ACCT.BAL)

    END CASE

    RETURN          ;*EN_10003299 - E

END
