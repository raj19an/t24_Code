* Version 1 31/05/01  GLOBUS Release No. G14.0.00 03/07/03
*-----------------------------------------------------------------------------
* <Rating>-10</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AZ.B.SCH.ENT.BUILD(MYAMT,CR.ACC,DR.ACC,TXN.DATE,AIO.ACCOUNT,STAGE,FUNC.TO.DO,PASS.ENTRIES,Y.CHARGED,RES.2,RES.1)

********************
* Modifications
* 13/09/01           - EN_10000036
* Addition of 2 parameters STAGE & ACCOUNT NUMBER.
* If called at unauthorised stage with STAGE = 'UNAU'.
* If called at authorisation stage , STAGE = 'AUT'.
* If called at eod , STAGE = ''

* 05/11/2001        - BG_100000199
* Fix bug while raising forward accounting.

* 01/03/2002        - BG_100000567
* Remove all Narratives.
* Change the reference to AZ.ACCOUNT.

* 03/09/03 - EN_10001970
*            Modification done for multi fixed deposit enhancement.
*
* 17/12/03 - EN_10002102
*            Modification done for future dated AZ ACC.
*
* 09/01/04 - CI_10016463
*            No Entries for Charge amount while inputting a deposit
*
* 30/01/04 - EN_10002139
*            Company level parameters in a MB environment.
*            Used EB.READ.PARAMETER routine to read the AZ.PRODUCT.PARAMETER file
*
* 16/03/04 - EN_10002196
*            Assigned Exposure date value in Credit Side
*
* 18/05/04 - EN_10002266
*            When this routine is called from AZ.ROLLOVER.LOANS for raising
*            rollover accounting entries EB.ACCOUNTING should be called with
*            'Update Activity' flag. Hence the same is achieved using AZ$ROLLOVER.FLAG
*
* 31/08/04 - BG_100007155
*            Bug fixing on BC for deposit
*
* 11/03/05 - CI_10027996
*            Populate the category and currency for the internal account from ithe account.id
*
* 12/04/05 - BG_100008570
*            Commented $INSERT file for TRANSACTION
*
* 02/05/05 - EN_10002493
*            Now ADDL.TRANS.REF field is a multivalue field
*            AZ.ENTRY.PROCESS routine pouplate the ADDL.TRANS.REF<1> field in all AZ statement.
*            But creation of new AZ contract is not a AZ account( This account number has
*            not found in AZ.ACCOUNT file during creation of new AZ contract).
*            So populate the ADDL.TRANS.REF value here while create a contract using AZ.ACCOUNT
*
* 01/07/05 - CI_10031821
*            PRODUCT.CATEGORY in STMT.ENTRY is not updated correctly for the internal account.
*
* 04/10/06 - CI_10044560
*            When AZ deposit is rolled over then STMT.NO is not getting updated in AZ.ACCOUNT.
*
* 10/10/06 - CI_10044703
*            When AZ OFS is run as a service then RUNNING.UNDER.BATCH is set to '1' in online.
*            So RUNNING.UNDER.BATCH is replaced with SPF operation mode.
*
* 06/07/07 - EN_10003402
*            New arguments are added. One argument is used to pass entries back to the calling program.
*            Entries will be returned if this variable is received as 'Y'
*
* 28/08/07 - CI_10051056
*            During multiple B schedules for a backdated savings booking are executed, charge entries
*            have to be raised only once.
*
*************************************************************************
* THIS ROUTINE WILL BE CALLED FROM OTHER ROUTINES TO BUILD ACCOUNTING   *
* ENTRIES FOR B-SCHEDULES AND OTHER RELATED SIMILAR REQUIREMENTS.       *
* THE PARAMETERS PASSED ARE                                             *
* MYAMT - THE AMOUNT OF THE ENTRY                                       *
* CR.ACC - THE ACCOUNT THAT HAS TO BE CREDITED                          *
* DR.ACC - THE ACCOUNT THAT HAS TO BE DEBITED                           *
* TXN.DATE - THE TRANSACTION DATE                                       *
* FUNC.TO.DO - This is used to get relevant TXN code from APP.          *
*************************************************************************
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.DATES
    $INSERT I_F.ACCOUNT
    $INSERT I_F.CUSTOMER
    $INSERT I_F.CURRENCY
    $INSERT I_F.AZ.ACCOUNT
*    $INSERT I_F.TRANSACTION  ;*BG_100008570 S/E
    $INSERT I_F.STMT.ENTRY
    $INSERT I_F.COMPANY
    $INSERT I_F.AZ.PRODUCT.PARAMETER    ;* GLOBUS_EN_10000036 S
    $INSERT I_AZ.ACCOUNT.COMMON         ;* EN_10001970 - S/E
    $INSERT I_F.SPF ;* CI_10044703 -S/E

    GOSUB INITIALISE

    IF CR.AC.CURR NE LCCY THEN
        C.MYAMT = ''
        YDIF.AMT = ''
        YDIF.RTE = ''
        RATE1 = ''
        MARKET = 1
        IF MYAMT NE '' THEN
            CALL MIDDLE.RATE.CONV.CHECK(MYAMT,CR.AC.CURR,RATE1,MARKET,C.MYAMT,YDIF.AMT,YDIF.RTE)
        END
    END ELSE
        C.MYAMT = MYAMT
    END

    IF DR.ACC THEN
        GOSUB DEBIT.ACCT.CHG
    END
    GOSUB CREDIT.ACCT.CHG
    IF R.SPF.SYSTEM<SPF.OP.MODE> EQ "O" AND STAGE[1,1] = 'U' AND Y.CHARGED NE 'Y' THEN
        GOSUB RAISE.CHG.ENTRIES         ;* CI_10044703 -S/E     ;*CI_10016463 - S/E
    END
    V = AZ.AUDIT.DATE.TIME
* BG_100000199 S
* Introduce FWD.IND parameter
* BG_100000199 E

    BEGIN CASE
*EN_10002102 -S    CASE STAGE[1,1] = 'A' AND TXN.DATE LE TODAY
    CASE STAGE[1,1] = 'A'     ;*EN_10002102 -E
        CALL.TYPE = 'AUT'
        FWD.IND = ''
*EN_10002102 -S    CASE STAGE[1,1] = 'U' AND TXN.DATE LE TODAY
    CASE STAGE[1,1] = 'U'     ;*EN_10002102 -E
        CALL.TYPE = 'VAL'
        FWD.IND = ''
*EN_10002102 -S
*    CASE STAGE[1,1] = 'U' AND TXN.DATE GT TODAY
*        CALL.TYPE = 'ADD'
*        FWD.IND = '1'
*
*    CASE STAGE[1,1] = 'A' AND TXN.DATE GT TODAY
*        CALL.TYPE = 'ADD.AUT'
*        FWD.IND = '1'
*EN_10002102 -E
    CASE 1
        CALL.TYPE = 'SAO'
        FWD.IND = ''
* AZ$ROLLOVER.FLAG will be set to 1 in AZ.ROLLOVER.LOANS routine.
        IF AZ$ROLLOVER.FLAG THEN        ;** EN_10002266 - S **
            CALL.TYPE = 'SAO':FM:'':FM:'UPDATE.ACTIVITY'
        END         ;** EN_10002266 - E **
    END CASE
    IF CALL.TYPE[1,1] EQ 'A' THEN ENTRIES = ''    ;* EN_10001970 - S/E
    IF ACCT.FLAG EQ 'Y' THEN  ;* CI_10044560 -S
        PASS.ENTRIES = ENTRIES
    END ELSE
        CALL EB.ACCOUNTING('AC',CALL.TYPE,ENTRIES,FWD.IND)
    END   ;* CI_10044560 -E
    RETURN

**************
INITIALISE:
**************

* Open files, etc
*
    FN.ACCOUNT = 'F.ACCOUNT'
    FV.ACCOUNT = ''
    CALL OPF(FN.ACCOUNT,FV.ACCOUNT)

    CALL F.READ(FN.ACCOUNT,CR.ACC,ACC.REC,FV.ACCOUNT,YRERR)
    FN.STMT.ENTRY = 'F.STMT.ENTRY' ; FV.STMT.ENTRY = ''
    CALL OPF(FN.STMT.ENTRY,FV.STMT.ENTRY)

    CR.AC.CURR = ACC.REC<AC.CURRENCY>
* GLOBUS_EN_10000036  S
    ACCT.FLAG = ''
* Entries will be sent to the calling program if PASS.ENTRIES is received as 'Y'
    ACCT.FLAG = PASS.ENTRIES
    PASS.ENTRIES = ''

    IF R.SPF.SYSTEM<SPF.OP.MODE> EQ "O" THEN      ;* CI_10044703 -S/E
        AIO.PRODUCT = R.NEW(AZ.ALL.IN.ONE.PRODUCT)
    END ELSE
        CALL DBR('ACCOUNT':FM:AC.ALL.IN.ONE.PRODUCT,AIO.ACCOUNT,AIO.PRODUCT)
    END
* EN_10001970 - S
* Read the APP record into common variable AZ$PARAMETER.
    FN.APP = "F.AZ.PRODUCT.PARAMETER" ; FV.APP = ''
    CALL OPF(FN.APP,FV.APP)
* EN_10002139 - S
*    CALL F.MATREAD(FN.APP,AIO.PRODUCT,MAT AZ$PARAMETER,AZ$PARAMETER.AUDIT.DATE.TIME,FV.APP,AZ$PARAMETER.ERR)
    IF AIO.PRODUCT THEN
        CALL EB.READ.PARAMETER(FN.APP,'N',MAT AZ$PARAMETER,'',AIO.PRODUCT,FV.APP,AZ$PARAMETER.ERR)  ;* record stored dimension array
    END
* EN_10002139 - E
*
    CALL AZ.GET.TXN.CODE(FUNC.TO.DO,DR.TXN.CODE,CR.TXN.CODE)
* EN_10001970 - E

* GLOBUS_EN_10000036 E
    MARKET = 1
    ST.ENTRY = ''
    ENTRIES = ''
    RETURN

*******************
DEBIT.ACCT.CHG:
********************

** Base entry items
* Debiting Loan Account
*
    CALL F.READ(FN.ACCOUNT,DR.ACC,DR.ACC.REC,FV.ACCOUNT,YRERR)
    ST.ENTRY = ''
    CALL INT.ACC(DR.ACC,YINT) ;*Check if it is an internal account....
    ST.ENTRY<AC.STE.ACCOUNT.NUMBER> = DR.ACC
    ST.ENTRY<AC.STE.COMPANY.CODE> = ID.COMPANY
    ST.ENTRY<AC.STE.AMOUNT.LCY> = C.MYAMT * -1
    ST.ENTRY<AC.STE.CURRENCY.MARKET> = MARKET
    ST.ENTRY<AC.STE.ACCOUNT.OFFICER> = DR.ACC.REC<AC.ACCOUNT.OFFICER>
    IF YINT THEN    ;*If it is an internal and the account record is not found, assingn the category from the id of the acct...  ;*CI_10027996 S
        ST.ENTRY<AC.STE.PRODUCT.CATEGORY> = DR.ACC[4,5]     ;*CI_10031821 S/E
    END ELSE        ;*CI_10027996 E
        ST.ENTRY<AC.STE.PRODUCT.CATEGORY> = DR.ACC.REC<AC.CATEGORY>
    END   ;*CI_10027996 S/E
    ST.ENTRY<AC.STE.SYSTEM.ID> = 'AC'
    ST.ENTRY<AC.STE.TRANSACTION.CODE> = DR.TXN.CODE
    IF YINT THEN    ;*CI_10027996 S
        ST.ENTRY<AC.STE.CURRENCY> = DR.ACC[1,3]
    END ELSE        ;*CI_10027996 E
        ST.ENTRY<AC.STE.CURRENCY> = DR.ACC.REC<AC.CURRENCY>
    END   ;*CI_10027996 S/E
*ST.ENTRY<AC.STE.POSITION.TYPE> = 'TR'
    ST.ENTRY<AC.STE.TRANS.REFERENCE> = "AZ-" :AIO.ACCOUNT
    ST.ENTRY<AC.STE.OUR.REFERENCE> = "AZ-" :AIO.ACCOUNT
    ST.ENTRY<AC.STE.BOOKING.DATE> = TODAY
    ST.ENTRY<AC.STE.VALUE.DATE> = TXN.DATE
    ST.ENTRY<AC.STE.REVERSAL.MARKER> = ''
    IF LCCY NE CR.AC.CURR THEN
        ST.ENTRY<AC.STE.AMOUNT.FCY> = MYAMT * -1
        ST.ENTRY<AC.STE.EXCHANGE.RATE> = RATE1
    END
    ENTRIES<-1> = LOWER(ST.ENTRY)
    RETURN
*------------------------------------------------------------------

*******************
CREDIT.ACCT.CHG:
*******************

    CALL INT.ACC(CR.ACC,YINT) ;*Check if it is an internal account....
    ST.ENTRY = ''
    ST.ENTRY<AC.STE.ACCOUNT.NUMBER> = CR.ACC
    IF FUNC.TO.DO EQ 'DEPOSIT.CR' THEN  ;* EN_10002493 - S // ADDL.TRANS.REF field pouplate while raise the Deposit credit entry (Using DEPOSIT.CR txn)
        ST.ENTRY<AC.STE.ADDL.TRANS.REF,1> = 'AZ-':CR.ACC
    END   ;* EN_10002493 - E
    ST.ENTRY<AC.STE.COMPANY.CODE> = ID.COMPANY
    ST.ENTRY<AC.STE.AMOUNT.LCY> = C.MYAMT
    ST.ENTRY<AC.STE.CURRENCY.MARKET> = MARKET
    ST.ENTRY<AC.STE.ACCOUNT.OFFICER> = ACC.REC<AC.ACCOUNT.OFFICER>
    IF YINT THEN    ;*If it is an internal and the account record is not found, assingn the category from the id of the acct...  ;*CI_10027996 S
        ST.ENTRY<AC.STE.PRODUCT.CATEGORY> = CR.ACC[4,5]     ;*CI_10031821 S/E
    END ELSE        ;*CI_10027996 E
        ST.ENTRY<AC.STE.PRODUCT.CATEGORY> = ACC.REC<AC.CATEGORY>
    END   ;*CI_10027996 S/E
    ST.ENTRY<AC.STE.SYSTEM.ID> = 'AC'

*EN_10002102 -S    ST.ENTRY<AC.STE.TRANSACTION.CODE> = CR.TXN.CODE
    ST.ENTRY<AC.STE.TRANSACTION.CODE> = CR.TXN.CODE<1,1>    ;*EN_10002102 -E
    IF YINT THEN    ;*CI_10027996 S
        ST.ENTRY<AC.STE.CURRENCY> = CR.ACC[1,3]
    END ELSE        ;*CI_10027996 E
        ST.ENTRY<AC.STE.CURRENCY> = ACC.REC<AC.CURRENCY>
    END   ;*CI_10027996 S/E
*ST.ENTRY<AC.STE.POSITION.TYPE> = 'TR'
    ST.ENTRY<AC.STE.TRANS.REFERENCE> = "AZ-" :AIO.ACCOUNT
    ST.ENTRY<AC.STE.OUR.REFERENCE> = "AZ-" :AIO.ACCOUNT
* BG_100000567 S
    ST.ENTRY<AC.STE.BOOKING.DATE> = TODAY
    ST.ENTRY<AC.STE.VALUE.DATE> = TXN.DATE
    ST.ENTRY<AC.STE.EXPOSURE.DATE> = TXN.DATE     ;* EN_10002196 - S/E
    ST.ENTRY<AC.STE.REVERSAL.MARKER> = ''
    IF LCCY NE CR.AC.CURR THEN
        ST.ENTRY<AC.STE.AMOUNT.FCY> = MYAMT
        ST.ENTRY<AC.STE.EXCHANGE.RATE> = RATE1
    END
    ENTRIES<-1> = LOWER(ST.ENTRY)
    RETURN

*****************
RAISE.CHG.ENTRIES:
******************
    LOCATE 'YES' IN R.NEW(AZ.CHARGE.IMMED)<1,1> SETTING Y.POS THEN    ;*CI_10016463 -S
        AZ.ID = ID.NEW
        AZ.ENTRIES = ''
        CALL AZ.ONLINE.CHARGE.ACCOUNTING(AZ.ID, 'VAL', AZ.ENTRIES)
        IF AZ.ENTRIES THEN
            ENTRIES<-1> = AZ.ENTRIES
        END
    END
    GOSUB BC.CHARGE.PARA      ;* BG_100007155 - S/E
    RETURN          ;*CI_10016463 -E

* BG_100007155 -S
BC.CHARGE.PARA:
*--------------
* Raise the charge entries

    LOCATE 'BC' IN R.NEW(AZ.TYPE.OF.SCHDLE)<1,1> SETTING SCH.POS THEN ;* Locate BC possition in AZ.ACCOUNT
        CHG.ENTRIES = ''      ;* Initialise
        CHARGE.AMOUNT = ''
        IF R.NEW(AZ.FREQUENCY)<1,SCH.POS>[1,8] EQ TODAY THEN          ;* Check the schedule date equal to frequency of BC
* Charge code and other details are read from AZ.ACCOUNT because BC schedule charge details not update in AZ.SCHEDULES
            CHG.CODE = R.NEW(AZ.SL.CHARGE.CODE)<1,SCH.POS>
            CHG.LIQ.ACC = R.NEW(AZ.SL.CHG.LIQ.ACCT)<1,SCH.POS>
            AC.CCY = R.NEW(AZ.CURRENCY)
            PROC.DATE = TODAY
            CHARGE.AMOUNT<3> = R.NEW(AZ.PRINCIPAL)
            TYPE.CHG.CALC.BASE = R.NEW(AZ.SL.CHG.BASE.AMT)<1,SCH.POS>
            IF TYPE.CHG.CALC.BASE EQ 'INSTALLMENT' THEN
                CHARGE.AMOUNT<3> = R.NEW(AZ.AMOUNT)<1,SCH.POS>
            END
            CALL AZ.CHARGE.ACCOUNTING(CHG.LIQ.ACC,AC.CCY,CHRG.CATEG,CHG.CODE,CHARGE.AMOUNT,PROC.DATE,CHG.ENTRIES)

            IF CHG.ENTRIES THEN         ;* Append the charge entries into ENTRIES
                ENTRIES<-1> = CHG.ENTRIES
            END
        END

    END
    RETURN

* BG_100007155 -E

END
